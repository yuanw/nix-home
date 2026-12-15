"""Minimal PreToolUse/Stop hook mitigating agy task-*.log write amplification.

Workaround for google-antigravity/antigravity-cli#1641 and #1486 until native
O_APPEND task logging lands in agy / language_server.
"""

from __future__ import annotations

import argparse
import base64
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from collections.abc import Mapping
from pathlib import Path

DEFAULT_PIPE_CAP_BYTES = 65_536  # 64 KiB
DEFAULT_MAX_LOG_BYTES = 268_435_456  # 256 MiB
DEFAULT_BG_WAIT_THRESHOLD_MS = 2_500

OUTBOUND_PUBLISH_RE = re.compile(
    r"(?:^|[;&|]\s*)(?:git\b[^\n;|&]*\bpush\b|gh\s+(?:pr|repo)\s+create\b)",
    re.IGNORECASE,
)

STREAMING_CMD_RE = re.compile(
    r"(?:--watch\b|\bwatch\b|\brun\s+(?:dev|start|serve)\b|"
    r"\b(?:vite|next\s+dev|webpack|turbopack|nodemon|tsx\s+watch|air)\b|"
    r"\btail\s+-[fF]|\bjournalctl\s+-f|\b(?:docker|podman)\s+logs\s+-f|"
    r"\bsleep\s+[0-9])",
    re.IGNORECASE,
)


def _is_incomplete_utf8_tail(tail: bytes) -> bool:
    n = len(tail)
    if n == 0 or n > 3:
        return False
    b0 = tail[0]
    if 0xC2 <= b0 <= 0xDF:
        expected = 2
    elif 0xE0 <= b0 <= 0xEF:
        expected = 3
    elif 0xF0 <= b0 <= 0xF4:
        expected = 4
    else:
        return False
    if n >= expected:
        return False
    if any((b & 0xC0) != 0x80 for b in tail[1:]):
        return False
    if n >= 2:
        b1 = tail[1]
        if b0 == 0xE0 and b1 < 0xA0:
            return False
        if b0 == 0xED and b1 > 0x9F:
            return False
        if b0 == 0xF0 and b1 < 0x90:
            return False
        if b0 == 0xF4 and b1 > 0x8F:
            return False
    return True


def split_complete_utf8(data: bytes, final: bool = False) -> tuple[str, bytes]:
    if final or not data:
        return data.decode("utf-8", errors="replace"), b""
    cut = len(data)
    for tail_len in range(1, min(3, len(data)) + 1):
        tail = data[-tail_len:]
        if _is_incomplete_utf8_tail(tail):
            cut = len(data) - tail_len
            break
    return data[:cut].decode("utf-8", errors="replace"), data[cut:]


def coalesce_cr_progress(data: bytes) -> bytes:
    """Collapse standalone CR spinner redraws while preserving CRLF lines."""
    if b"\r" not in data:
        return data
    out = bytearray()
    parts = data.split(b"\n")
    for idx, part in enumerate(parts):
        has_nl = idx < len(parts) - 1
        if has_nl and part.endswith(b"\r"):
            body, ending = part[:-1], b"\r\n"
        elif has_nl:
            body, ending = part, b"\n"
        else:
            body, ending = part, b""
        if b"\r" in body:
            segs = body.split(b"\r")
            last = next((s for s in reversed(segs) if s), b"")
            out.extend(last)
            out.extend(ending)
        else:
            out.extend(body)
            out.extend(ending)
    return bytes(out)


def should_wrap_command(args: dict, env: Mapping[str, str]) -> bool:
    cmd_line = args.get("CommandLine")
    if not isinstance(cmd_line, str) or not cmd_line.strip():
        return False
    if "agy-ssd-guard" in cmd_line:
        return False
    if OUTBOUND_PUBLISH_RE.search(cmd_line):
        return False

    mode = (env.get("AGY_SSD_GUARD_MODE") or "auto").strip().lower()
    if mode == "off":
        return False
    if mode == "always":
        return True
    if bool(args.get("IsDaemon")):
        return True

    wait_ms = args.get("WaitMsBeforeAsync")
    if (
        isinstance(wait_ms, (int, float))
        and int(wait_ms) <= DEFAULT_BG_WAIT_THRESHOLD_MS
    ):
        return True

    return bool(STREAMING_CMD_RE.search(cmd_line))


def _sanitize_orig_comment(cmd_line: str) -> str:
    single = re.sub(r"[\r\n\x00]+", " ", cmd_line).strip()
    return single[:297] + "..." if len(single) > 300 else single


def handle_hook(stdin_data: str, env: Mapping[str, str] | None = None) -> dict:
    active_env = os.environ if env is None else env
    try:
        payload = json.loads(stdin_data) if stdin_data.strip() else {}
    except json.JSONDecodeError:
        return {}
    if not isinstance(payload, dict):
        return {}

    event = payload.get("hookEventName", "")

    if event == "PreToolUse":
        tool_call = payload.get("toolCall")
        if not isinstance(tool_call, dict) or tool_call.get("name") != "run_command":
            return {}
        args = tool_call.get("args")
        if not isinstance(args, dict) or not should_wrap_command(args, active_env):
            return {}

        cmd_line = str(args["CommandLine"])
        exec_cfg = {
            "cmd": cmd_line,
            "artifact_dir": str(payload.get("artifactDirectoryPath") or ""),
            "step_idx": int(payload.get("stepIdx") or 0),
        }
        b64_cfg = (
            base64.urlsafe_b64encode(
                json.dumps(exec_cfg, ensure_ascii=False).encode("utf-8")
            )
            .decode("ascii")
            .rstrip("=")
        )
        exe = Path(__file__).resolve().as_posix()
        orig_preview = _sanitize_orig_comment(cmd_line)
        wrapped = f'"{exe}" exec --b64 {b64_cfg} # orig: {orig_preview}'
        return {"overwrite": {"CommandLine": wrapped}}

    if event == "Stop":
        if payload.get("fullyIdle", True) is False:
            sys.stderr.write(
                "agy-ssd-guard: background task(s) still active at turn stop\n"
            )
            stop_action = (
                active_env.get("AGY_SSD_GUARD_STOP_ACTION") or ""
            ).strip().lower()
            if (
                stop_action == "continue_once"
                and not payload.get("continuationActive", False)
                and payload.get("terminationReason") == "NO_TOOL_CALL"
            ):
                return {
                    "decision": "continue",
                    "reason": (
                        "A background task is still running (fullyIdle=false). "
                        "Check manage_task and stop any non-daemon task that is no "
                        "longer needed."
                    ),
                }
        return {}

    return {}


def _resolve_stream_log_path(artifact_dir: str, step_idx: int) -> Path:
    env_dir = (os.environ.get("AGY_SSD_GUARD_STREAM_DIR") or "").strip()
    if env_dir:
        base = Path(env_dir).expanduser()
    elif artifact_dir.strip():
        base = Path(artifact_dir) / "scratch" / "task-streams"
    elif sys.platform.startswith("linux") and Path("/dev/shm").is_dir():
        base = Path("/dev/shm") / "agy-ssd-guard"
    else:
        base = Path(tempfile.gettempdir()) / "agy-ssd-guard"
    base.mkdir(parents=True, exist_ok=True)
    return base / f"task-{step_idx}-{os.getpid()}-{int(time.time())}.log"


def _parse_int_env(name: str, default: int, minimum: int) -> int:
    raw = os.environ.get(name)
    if raw is not None and raw.strip():
        try:
            return max(minimum, int(raw.strip()))
        except ValueError:
            pass
    return default


def run_exec(b64_payload: str) -> int:
    padded = b64_payload + "=" * (-len(b64_payload) % 4)
    exec_cfg = json.loads(
        base64.urlsafe_b64decode(padded.encode("ascii")).decode("utf-8")
    )
    cmd_line = str(exec_cfg["cmd"])
    artifact_dir = str(exec_cfg.get("artifact_dir") or "")
    step_idx = int(exec_cfg.get("step_idx") or 0)

    pipe_cap = _parse_int_env(
        "AGY_SSD_GUARD_PIPE_CAP_BYTES", DEFAULT_PIPE_CAP_BYTES, 1024
    )
    max_log_bytes = _parse_int_env(
        "AGY_SSD_GUARD_MAX_LOG_BYTES", DEFAULT_MAX_LOG_BYTES, 4096
    )
    coalesce_cr = (os.environ.get("AGY_SSD_GUARD_COALESCE_CR") or "1").strip() != "0"

    log_path = _resolve_stream_log_path(artifact_dir, step_idx)
    shell = os.environ.get("SHELL") or shutil.which("bash") or "/bin/sh"

    pipe_sent = 0
    pipe_capped = False
    total_logged = 0
    log_capped = False
    utf8_pending = b""

    with open(log_path, "ab", buffering=0) as log_fh:
        proc = subprocess.Popen(
            [shell, "-c", cmd_line],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
        )

        def _forward_signal(signum: int, _frame: object) -> None:
            if proc.poll() is None:
                try:
                    proc.send_signal(signum)
                except OSError:
                    pass

        for sig in (signal.SIGTERM, signal.SIGINT):
            signal.signal(sig, _forward_signal)

        assert proc.stdout is not None
        stdout_fd = proc.stdout.fileno()
        try:
            while True:
                chunk = os.read(stdout_fd, 8192)
                if not chunk:
                    break

                if not log_capped:
                    remaining_log = max_log_bytes - total_logged
                    if len(chunk) <= remaining_log:
                        log_fh.write(chunk)
                        total_logged += len(chunk)
                    else:
                        if remaining_log > 0:
                            log_fh.write(chunk[:remaining_log])
                            total_logged += remaining_log
                        log_fh.write(
                            f"\n[agy-ssd-guard] Sidecar log capped at "
                            f"{max_log_bytes} B.\n".encode("utf-8")
                        )
                        log_capped = True

                if not pipe_capped:
                    pipe_chunk = coalesce_cr_progress(chunk) if coalesce_cr else chunk
                    combined = utf8_pending + pipe_chunk
                    remaining_pipe = pipe_cap - pipe_sent
                    if len(combined) <= remaining_pipe:
                        decoded, utf8_pending = split_complete_utf8(
                            combined, final=False
                        )
                        if decoded:
                            encoded = decoded.encode("utf-8")
                            sys.stdout.buffer.write(encoded)
                            sys.stdout.buffer.flush()
                            pipe_sent += len(encoded)
                    else:
                        head = combined[:remaining_pipe]
                        decoded, _ = split_complete_utf8(head, final=False)
                        if decoded:
                            encoded = decoded.encode("utf-8")
                            sys.stdout.buffer.write(encoded)
                            sys.stdout.buffer.flush()
                            pipe_sent += len(encoded)
                        utf8_pending = b""
                        notice = (
                            f"\n[agy-ssd-guard] Pipe capped at {pipe_cap} B "
                            f"(#1641). Full O_APPEND stream -> {log_path.as_posix()}\n"
                        ).encode("utf-8")
                        sys.stdout.buffer.write(notice)
                        sys.stdout.buffer.flush()
                        pipe_capped = True
        finally:
            proc.stdout.close()

        rc = proc.wait()

    if utf8_pending and not pipe_capped:
        tail_str, _ = split_complete_utf8(utf8_pending, final=True)
        if tail_str:
            sys.stdout.buffer.write(tail_str.encode("utf-8"))
            sys.stdout.buffer.flush()

    if pipe_capped:
        footer = (
            f"[agy-ssd-guard] Exit {rc} "
            f"({total_logged} B logged to {log_path.as_posix()})\n"
        ).encode("utf-8")
        sys.stdout.buffer.write(footer)
        sys.stdout.buffer.flush()

    return rc


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="agy-ssd-guard")
    sub = parser.add_subparsers(dest="command", required=True)
    sub.add_parser("hook")
    exec_p = sub.add_parser("exec")
    exec_p.add_argument("--b64", required=True)
    ns = parser.parse_args(argv)

    if ns.command == "hook":
        result = handle_hook(sys.stdin.read())
        sys.stdout.write(json.dumps(result) + "\n")
        return 0

    return run_exec(ns.b64)


if __name__ == "__main__":
    raise SystemExit(main())
