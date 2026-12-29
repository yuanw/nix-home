"""agent-cat-acp — ACP host bridge for agent-cat 0.2 engines (agent-cat, pstack-wf).

Spawns an agent-cat 0.2 JSON-lines workflow engine on one side and an Agent
Client Protocol (ACP) stdio server (default: `agy acp --stdio`) on the other,
serving model/tool steps over ACP sessions, command steps as direct subprocesses,
and person steps on the operator's terminal.
"""

from __future__ import annotations

import argparse
import asyncio
import json
import os
import shlex
import sys
from pathlib import Path
from typing import Any


def log(msg: str, *, verbose: bool = True) -> None:
    if verbose:
        sys.stderr.write(f"[agent-cat-acp] {msg}\n")
        sys.stderr.flush()


def load_model_map(path: str | None) -> dict[str, str]:
    candidates: list[Path] = []
    if path:
        candidates.append(Path(path).expanduser())
    else:
        candidates.append(Path.home() / ".config" / "agent-cat" / "acp-models.json")
    for p in candidates:
        if p.is_file():
            try:
                data = json.loads(p.read_text(encoding="utf-8"))
                if isinstance(data, dict):
                    models = data.get("models", data)
                    if isinstance(models, dict):
                        return {str(k): str(v) for k, v in models.items()}
            except Exception as exc:
                log(f"warning: failed to read model map {p}: {exc}")
    return {}


class AcpClient:
    """Async JSON-RPC 2.0 client over stdio for an ACP server (e.g. `agy acp`)."""

    def __init__(
        self,
        adapter_argv: list[str],
        cwd: str,
        *,
        auto_approve_tools: bool = True,
        verbose: bool = False,
    ) -> None:
        self.adapter_argv = adapter_argv
        self.cwd = cwd
        self.auto_approve_tools = auto_approve_tools
        self.verbose = verbose
        self.proc: asyncio.subprocess.Process | None = None
        self._next_id = 1
        self._pending: dict[int, asyncio.Future[dict[str, Any]]] = {}
        self._sessions: dict[str, dict[str, Any]] = {}
        self._reader_task: asyncio.Task[None] | None = None
        self._stderr_task: asyncio.Task[None] | None = None
        self._write_lock = asyncio.Lock()
        self.available_models: list[str] = []
        self.available_config_models: list[str] = []
        self.available_thinking: list[str] = []
        self.available_modes: list[str] = []

    async def start(self) -> None:
        self.proc = await asyncio.create_subprocess_exec(
            *self.adapter_argv,
            cwd=self.cwd,
            stdin=asyncio.subprocess.PIPE,
            stdout=asyncio.subprocess.PIPE,
            stderr=asyncio.subprocess.PIPE,
            limit=16 * 1024 * 1024,
        )
        self._reader_task = asyncio.create_task(self._read_loop())
        self._stderr_task = asyncio.create_task(self._stderr_loop())

        init = await self.request(
            "initialize",
            {
                "protocolVersion": 1,
                "clientCapabilities": {},
                "clientInfo": {"name": "agent-cat-acp", "version": "0.1.0"},
            },
        )
        info = init.get("agentInfo") or {}
        log(
            f"connected to ACP server: {info.get('name', 'unknown')} {info.get('version', '')}".strip(),
            verbose=self.verbose,
        )

    async def close(self) -> None:
        if self.proc is not None:
            if self.proc.stdin is not None:
                try:
                    self.proc.stdin.close()
                except Exception:
                    pass
            if self.proc.returncode is None:
                self.proc.terminate()
                try:
                    await asyncio.wait_for(self.proc.wait(), timeout=3.0)
                except asyncio.TimeoutError:
                    self.proc.kill()
        for task in (self._reader_task, self._stderr_task):
            if task is not None and not task.done():
                task.cancel()

    async def _send(self, payload: dict[str, Any]) -> None:
        assert self.proc is not None and self.proc.stdin is not None
        line = (json.dumps(payload) + "\n").encode("utf-8")
        async with self._write_lock:
            self.proc.stdin.write(line)
            await self.proc.stdin.drain()

    async def request(self, method: str, params: dict[str, Any]) -> dict[str, Any]:
        req_id = self._next_id
        self._next_id += 1
        fut: asyncio.Future[dict[str, Any]] = asyncio.get_running_loop().create_future()
        self._pending[req_id] = fut
        await self._send({"jsonrpc": "2.0", "id": req_id, "method": method, "params": params})
        res = await fut
        if "error" in res:
            err = res["error"]
            msg = err.get("message", str(err)) if isinstance(err, dict) else str(err)
            raise RuntimeError(f"ACP {method} failed: {msg}")
        return res.get("result") or {}

    async def _stderr_loop(self) -> None:
        assert self.proc is not None and self.proc.stderr is not None
        while True:
            line = await self.proc.stderr.readline()
            if not line:
                break
            text = line.decode("utf-8", errors="replace").rstrip()
            if text and self.verbose:
                log(f"acp stderr: {text}", verbose=True)

    async def _read_loop(self) -> None:
        assert self.proc is not None and self.proc.stdout is not None
        try:
            while True:
                raw = await self.proc.stdout.readline()
                if not raw:
                    break
                try:
                    msg = json.loads(raw.decode("utf-8", errors="replace"))
                except json.JSONDecodeError:
                    continue

                if "id" in msg and ("result" in msg or "error" in msg):
                    fut = self._pending.pop(msg["id"], None)
                    if fut is not None and not fut.done():
                        fut.set_result(msg)
                elif "method" in msg and "id" in msg:
                    asyncio.create_task(self._handle_server_request(msg))
                elif msg.get("method") == "session/update":
                    self._handle_update(msg.get("params") or {})
        finally:
            for fut in self._pending.values():
                if not fut.done():
                    fut.set_exception(RuntimeError("ACP server closed unexpectedly"))
            self._pending.clear()

    async def _handle_server_request(self, msg: dict[str, Any]) -> None:
        req_id = msg["id"]
        method = msg.get("method")
        params = msg.get("params") or {}
        if method == "session/request_permission":
            sid = params.get("sessionId", "")
            session = self._sessions.get(sid, {})
            kind = session.get("kind", "model")
            options = params.get("options") or []
            chosen = self._pick_permission_option(options, allow=(kind == "tool" and self.auto_approve_tools))
            outcome = {"outcome": "selected", "optionId": chosen} if chosen else {"outcome": "cancelled"}
            await self._send({"jsonrpc": "2.0", "id": req_id, "result": {"outcome": outcome}})
            return
        await self._send(
            {
                "jsonrpc": "2.0",
                "id": req_id,
                "error": {"code": -32601, "message": f"unsupported client method: {method}"},
            }
        )

    @staticmethod
    def _pick_permission_option(options: list[dict[str, Any]], *, allow: bool) -> str | None:
        preferred = ("allow_once", "allow_always") if allow else ("reject_once", "reject_always")
        for kind in preferred:
            for opt in options:
                if opt.get("kind") == kind and "optionId" in opt:
                    return str(opt["optionId"])
        if options and "optionId" in options[0]:
            return str(options[0]["optionId"])
        return None

    def _handle_update(self, params: dict[str, Any]) -> None:
        sid = params.get("sessionId")
        if not sid or sid not in self._sessions:
            return
        state = self._sessions[sid]
        update = params.get("update") or {}
        kind = update.get("sessionUpdate")
        if kind == "agent_message_chunk":
            content = update.get("content") or {}
            if content.get("type") == "text":
                state["chunks"].append(content.get("text", ""))
        elif kind == "tool_call":
            # Text emitted before a tool call is progress; keep only the final message.
            state["chunks"].clear()
            title = update.get("title") or update.get("toolCallId") or "tool"
            log(f"step {state['step_id']} tool_call: {title}", verbose=self.verbose)

    def _record_capabilities(self, sess: dict[str, Any]) -> None:
        models = (sess.get("models") or {}).get("availableModels") or []
        self.available_models = [str(m["modelId"]) for m in models if isinstance(m, dict) and "modelId" in m]
        modes = (sess.get("modes") or {}).get("availableModes") or []
        self.available_modes = [str(m["id"]) for m in modes if isinstance(m, dict) and "id" in m]
        for opt in sess.get("configOptions") or []:
            if not isinstance(opt, dict):
                continue
            oid = opt.get("id")
            vals = [str(o["value"]) for o in (opt.get("options") or []) if isinstance(o, dict) and "value" in o]
            if oid == "model":
                self.available_config_models = vals
            elif oid == "thought_level":
                self.available_thinking = vals

    def resolve_model(self, requested: str | None, default_model: str | None, model_map: dict[str, str]) -> str | None:
        cand = model_map.get(requested, requested) if requested else None
        if not cand:
            cand = default_model
        if not cand:
            return None
        if cand in self.available_config_models or cand in self.available_models:
            return cand
        # Match against config model prefix (e.g. `gemini-4-neon-high` -> `gemini-4-neon`).
        for m in self.available_config_models:
            if cand.startswith(m):
                return m
        # Fall back to default_model if the symbolic workflow name is unknown to this ACP server.
        if default_model and (default_model in self.available_config_models or default_model in self.available_models):
            return default_model
        return None

    async def probe(self) -> dict[str, Any]:
        sess = await self.request("session/new", {"cwd": self.cwd, "mcpServers": []})
        self._record_capabilities(sess)
        sid = sess.get("sessionId")
        if sid:
            try:
                await self.request("session/close", {"sessionId": sid})
            except Exception:
                pass
        return sess

    async def ask(
        self,
        *,
        step_id: int,
        kind: str,
        prompt_text: str,
        model: str | None,
        thinking: str | None,
        default_model: str | None,
        default_thinking: str | None,
        model_map: dict[str, str],
    ) -> str:
        sess = await self.request("session/new", {"cwd": self.cwd, "mcpServers": []})
        self._record_capabilities(sess)
        sid = str(sess["sessionId"])
        self._sessions[sid] = {"step_id": step_id, "kind": kind, "chunks": []}

        try:
            chosen_model = self.resolve_model(model, default_model, model_map)
            if chosen_model:
                if chosen_model in self.available_config_models:
                    await self.request(
                        "session/set_config_option",
                        {"sessionId": sid, "configId": "model", "value": chosen_model},
                    )
                elif chosen_model in self.available_models:
                    await self.request("session/set_model", {"sessionId": sid, "modelId": chosen_model})

            chosen_thinking = thinking or default_thinking
            if chosen_thinking and chosen_thinking in self.available_thinking:
                await self.request(
                    "session/set_config_option",
                    {"sessionId": sid, "configId": "thought_level", "value": chosen_thinking},
                )

            if kind == "tool" and self.auto_approve_tools and "accept-edits" in self.available_modes:
                await self.request("session/set_mode", {"sessionId": sid, "modeId": "accept-edits"})

            log(
                f"step {step_id} ({kind}, model={chosen_model or 'default'}): sending prompt",
                verbose=self.verbose,
            )
            await self.request(
                "session/prompt",
                {"sessionId": sid, "prompt": [{"type": "text", "text": prompt_text}]},
            )
            return "".join(self._sessions[sid]["chunks"]).strip()
        finally:
            self._sessions.pop(sid, None)
            try:
                await self.request("session/close", {"sessionId": sid})
            except Exception:
                pass


async def run_command_step(argv: list[str], prompt_text: str, cwd: str) -> dict[str, Any]:
    if not argv:
        return {"error": "the command is empty"}
    try:
        proc = await asyncio.create_subprocess_exec(
            *argv,
            cwd=cwd,
            stdin=asyncio.subprocess.PIPE,
            stdout=asyncio.subprocess.PIPE,
            stderr=asyncio.subprocess.PIPE,
        )
    except OSError as exc:
        return {"error": f"{argv[0]}: {exc}"}
    stdout_b, stderr_b = await proc.communicate(prompt_text.encode("utf-8"))
    out = stdout_b.decode("utf-8", errors="replace")
    err = stderr_b.decode("utf-8", errors="replace")
    code = proc.returncode if proc.returncode is not None else 1
    return {"text": out if code == 0 else f"{err}{out}", "exit": code}


async def run_person_step(step: dict[str, Any]) -> dict[str, Any]:
    prompt_text = str(step.get("prompt", ""))
    code = str(step.get("code", "text"))

    def _prompt() -> str:
        sys.stderr.write(f"\n--- operator input ({code}) ---\n{prompt_text}\n")
        if code == "flag":
            sys.stderr.write("Answer [yes/no]: ")
        elif code == "verdict":
            sys.stderr.write("Answer [APPROVE or OBJECTION: ...]: ")
        elif code == "receipt":
            sys.stderr.write("Press Enter when done: ")
        else:
            sys.stderr.write("Answer: ")
        sys.stderr.flush()
        with open("/dev/tty", "r", encoding="utf-8") as tty:
            line = tty.readline().strip()
        if code == "receipt" and not line:
            return "DONE"
        return line

    try:
        answer = await asyncio.to_thread(_prompt)
        return {"text": answer}
    except OSError as exc:
        return {"error": f"cannot prompt operator on /dev/tty: {exc}"}


async def cmd_list(args: argparse.Namespace) -> int:
    proc = await asyncio.create_subprocess_exec(
        args.engine,
        "list",
        stdout=asyncio.subprocess.PIPE,
        stderr=asyncio.subprocess.PIPE,
    )
    out, err = await proc.communicate()
    if proc.returncode != 0:
        sys.stderr.write(err.decode("utf-8", errors="replace"))
        return proc.returncode or 1
    entries = json.loads(out.decode("utf-8"))
    if args.json:
        print(json.dumps(entries, indent=2))
    else:
        for e in entries:
            arg = f" {e['argument']}" if e.get("argument") else ""
            print(f"{e['name']}{arg}\n  {e['summary']}")
    return 0


async def cmd_models(args: argparse.Namespace) -> int:
    acp = AcpClient(shlex.split(args.adapter), args.cwd, verbose=args.verbose)
    await acp.start()
    try:
        sess = await acp.probe()
        if args.json:
            print(
                json.dumps(
                    {
                        "models": acp.available_config_models or acp.available_models,
                        "thinking": acp.available_thinking,
                        "modes": acp.available_modes,
                        "rawModels": sess.get("models"),
                    },
                    indent=2,
                )
            )
        else:
            print("Models:")
            for m in acp.available_config_models or acp.available_models:
                print(f"  {m}")
            if acp.available_thinking:
                print("Thinking levels:", ", ".join(acp.available_thinking))
            if acp.available_modes:
                print("Modes:", ", ".join(acp.available_modes))
    finally:
        await acp.close()
    return 0


async def cmd_run(args: argparse.Namespace) -> int:
    model_map = load_model_map(args.model_map)
    engine_argv = [args.engine, "run", args.workflow]
    if args.argument:
        engine_argv.append(" ".join(args.argument))

    acp = AcpClient(
        shlex.split(args.adapter),
        args.cwd,
        auto_approve_tools=not args.no_auto_approve,
        verbose=args.verbose,
    )
    await acp.start()

    engine = await asyncio.create_subprocess_exec(
        *engine_argv,
        cwd=args.cwd,
        stdin=asyncio.subprocess.PIPE,
        stdout=asyncio.subprocess.PIPE,
        stderr=asyncio.subprocess.PIPE,
        limit=16 * 1024 * 1024,
    )
    assert engine.stdin is not None and engine.stdout is not None and engine.stderr is not None

    engine_write_lock = asyncio.Lock()

    async def send_engine(payload: dict[str, Any]) -> None:
        line = (json.dumps(payload) + "\n").encode("utf-8")
        async with engine_write_lock:
            if not engine.stdin.is_closing():
                engine.stdin.write(line)
                await engine.stdin.drain()

    async def serve_ask(event: dict[str, Any]) -> None:
        step_id = event["id"]
        party = event.get("party") or {}
        kind = party.get("kind")
        name = party.get("name", kind)
        try:
            if kind == "command":
                log(f"step {step_id} command {name}: {party.get('argv')}", verbose=args.verbose)
                reply = await run_command_step(party.get("argv") or [], str(event.get("prompt", "")), args.cwd)
            elif kind == "person":
                reply = await run_person_step(event)
            else:
                text = await acp.ask(
                    step_id=step_id,
                    kind=str(kind or "model"),
                    prompt_text=str(event.get("send") or event.get("prompt") or ""),
                    model=event.get("model"),
                    thinking=event.get("mode"),
                    default_model=args.model,
                    default_thinking=args.thinking,
                    model_map=model_map,
                )
                reply = {"text": text}
        except Exception as exc:
            reply = {"error": str(exc)}
        await send_engine({"id": step_id, **reply})

    tasks: set[asyncio.Task[None]] = set()
    exit_code = 0

    try:
        while True:
            raw = await engine.stdout.readline()
            if not raw:
                break
            try:
                event = json.loads(raw.decode("utf-8", errors="replace"))
            except json.JSONDecodeError:
                continue

            ev = event.get("event")
            if ev == "ask":
                task = asyncio.create_task(serve_ask(event))
                tasks.add(task)
                task.add_done_callback(tasks.discard)
            elif ev == "routing":
                await send_engine({"error": "agent-cat-acp does not provide a Pi smart-router tier snapshot."})
            elif ev == "note":
                log(f"note: {event.get('text', '')}", verbose=args.verbose)
            elif ev == "answer":
                log(f"step {event.get('id')} answered", verbose=args.verbose)
            elif ev == "unreadable":
                log(f"step {event.get('id')} unreadable reply; engine retrying", verbose=args.verbose)
            elif ev == "done":
                print(event.get("result", ""))
            elif ev == "failed":
                sys.stderr.write(f"error: {event.get('error', 'workflow failed')}\n")
                exit_code = 1

        if tasks:
            await asyncio.gather(*tasks, return_exceptions=True)

        stderr_bytes = await engine.stderr.read()
        rc = await engine.wait()
        if rc != 0:
            err_text = stderr_bytes.decode("utf-8", errors="replace").strip()
            if err_text:
                sys.stderr.write(err_text + "\n")
            exit_code = rc
    finally:
        await acp.close()

    return exit_code


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="agent-cat-acp",
        description="Run agent-cat 0.2 workflows (agent-cat, pstack-wf) against an ACP server (default: agy acp).",
    )
    parser.add_argument(
        "--engine",
        default=os.environ.get("AGENT_CAT", "agent-cat"),
        help="Path or name of the agent-cat 0.2 engine binary (default: $AGENT_CAT or 'agent-cat').",
    )
    parser.add_argument(
        "--adapter",
        default=os.environ.get("AGENT_CAT_ACP_ADAPTER", "agy acp --stdio"),
        help="ACP server command (default: $AGENT_CAT_ACP_ADAPTER or 'agy acp --stdio').",
    )
    parser.add_argument("--cwd", default=os.getcwd(), help="Working directory for the workflow and ACP sessions.")
    parser.add_argument("-v", "--verbose", action="store_true", help="Log step progress and ACP activity to stderr.")

    sub = parser.add_subparsers(dest="command", required=True)

    p_list = sub.add_parser("list", help="List workflows exposed by the engine.")
    p_list.add_argument("--json", action="store_true", help="Print raw JSON catalogue.")

    p_models = sub.add_parser("models", help="Probe models, thinking levels, and modes from the ACP server.")
    p_models.add_argument("--json", action="store_true", help="Print JSON.")

    p_run = sub.add_parser("run", help="Run a workflow.")
    p_run.add_argument("workflow", help="Workflow name from `list`.")
    p_run.add_argument("argument", nargs="*", help="Optional workflow argument.")
    p_run.add_argument("--model", default=None, help="Default ACP model ID (e.g. gemini-4-neon, claude-opus-5-5).")
    p_run.add_argument("--thinking", default=None, help="Default thinking level (e.g. low, medium, high).")
    p_run.add_argument(
        "--model-map",
        default=None,
        help="JSON file mapping workflow model names to ACP model IDs (default: ~/.config/agent-cat/acp-models.json).",
    )
    p_run.add_argument(
        "--no-auto-approve",
        action="store_true",
        help="Do not auto-approve ACP tool permission requests on tool steps.",
    )

    return parser


def main() -> int:
    parser = build_parser()
    args = parser.parse_args()
    if args.command == "list":
        return asyncio.run(cmd_list(args))
    if args.command == "models":
        return asyncio.run(cmd_models(args))
    if args.command == "run":
        return asyncio.run(cmd_run(args))
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
