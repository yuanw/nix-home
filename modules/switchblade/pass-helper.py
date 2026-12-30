#!/usr/bin/env python3
"""Local loopback HTTP helper for the Switchblade pass-copy WebAssembly plugin.

Binds strictly to 127.0.0.1 and exposes two endpoints:
  GET  /entries  -> newline-separated GNU pass entry names (no secrets)
  POST /copy     -> runs `pass -c <entry>` locally (no secret bytes returned)

Requires the custom `X-Switchblade-Pass: 1` header on every request and sends no
CORS headers, blocking cross-origin browser requests.
"""

import http.server
import os
import subprocess
import sys
from pathlib import Path

REQUIRED_HEADER = "X-Switchblade-Pass"
REQUIRED_VALUE = "1"


def expand_home(path_str: str) -> Path:
    if path_str == "~":
        return Path.home()
    if path_str.startswith("~/"):
        return Path.home() / path_str[2:]
    return Path(path_str)


def resolve_store_dir(configured: str) -> Path:
    if configured.strip():
        return expand_home(configured.strip())
    env_dir = os.environ.get("PASSWORD_STORE_DIR", "").strip()
    if env_dir:
        return expand_home(env_dir)
    return Path.home() / ".password-store"


def list_pass_entries(store_dir: Path) -> list[str]:
    entries: list[str] = []
    visited: set[str] = set()

    def walk(directory: Path, prefix: str) -> None:
        try:
            real = os.path.realpath(directory)
        except OSError:
            return
        if real in visited:
            return
        visited.add(real)

        try:
            items = list(directory.iterdir())
        except OSError:
            return

        for item in items:
            if item.name.startswith("."):
                continue
            try:
                is_dir = item.is_dir()
                is_file = item.is_file()
            except OSError:
                continue

            if is_dir:
                next_prefix = f"{prefix}/{item.name}" if prefix else item.name
                walk(item, next_prefix)
            elif is_file and item.name.endswith(".gpg"):
                stem = item.name[:-4]
                entries.append(f"{prefix}/{stem}" if prefix else stem)

    if store_dir.exists():
        walk(store_dir, "")
    return sorted(entries, key=str.casefold)


def run_pass_copy(pass_bin: str, store_dir: Path, entry: str) -> tuple[int, str]:
    env = os.environ.copy()
    env["PASSWORD_STORE_DIR"] = str(store_dir)
    current_path = env.get("PATH", "")
    parts = [p for p in current_path.split(":") if p]
    for sys_dir in ("/usr/bin", "/bin", "/usr/sbin", "/sbin"):
        if sys_dir not in parts:
            parts.append(sys_dir)
    env["PATH"] = ":".join(parts)

    try:
        proc = subprocess.run(
            [pass_bin, "-c", entry],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    except subprocess.TimeoutExpired:
        return 504, "pass -c timed out"
    except OSError as exc:
        return 500, str(exc)

    if proc.returncode != 0:
        detail = proc.stderr.strip() or proc.stdout.strip() or f"pass exited with {proc.returncode}"
        return 500, detail
    msg = proc.stdout.strip() or f"Copied {entry} to clipboard"
    return 200, msg


def make_handler(pass_bin: str, configured_store: str):
    class Handler(http.server.BaseHTTPRequestHandler):
        def log_message(self, format: str, *args) -> None:
            # Avoid logging entry names to stdout/stderr.
            return

        def _send_text(self, status: int, body: str) -> None:
            data = body.encode("utf-8")
            self.send_response(status)
            self.send_header("Content-Type", "text/plain; charset=utf-8")
            self.send_header("Content-Length", str(len(data)))
            self.send_header("Cache-Control", "no-store")
            self.end_headers()
            self.wfile.write(data)

        def _check_header(self) -> bool:
            if self.headers.get(REQUIRED_HEADER) != REQUIRED_VALUE:
                self._send_text(403, "Forbidden")
                return False
            return True

        def do_GET(self) -> None:
            if not self._check_header():
                return
            if self.path != "/entries":
                self._send_text(404, "Not found")
                return
            store_dir = resolve_store_dir(configured_store)
            if not store_dir.exists():
                self._send_text(404, f"Password store not found at {store_dir}")
                return
            entries = list_pass_entries(store_dir)
            self._send_text(200, "\n".join(entries))

        def do_POST(self) -> None:
            if not self._check_header():
                return
            if self.path != "/copy":
                self._send_text(404, "Not found")
                return
            try:
                length = int(self.headers.get("Content-Length", "0"))
            except ValueError:
                self._send_text(400, "Invalid Content-Length")
                return
            if length <= 0 or length > 4096:
                self._send_text(400, "Invalid entry")
                return
            entry = self.rfile.read(length).decode("utf-8", errors="strict").strip()
            store_dir = resolve_store_dir(configured_store)
            valid_entries = set(list_pass_entries(store_dir))
            if entry not in valid_entries:
                self._send_text(404, f"Unknown pass entry: {entry}")
                return
            status, message = run_pass_copy(pass_bin, store_dir, entry)
            self._send_text(status, message)

    return Handler


def main() -> int:
    if len(sys.argv) < 3:
        print("usage: pass-helper <port> <pass-bin> [store-dir]", file=sys.stderr)
        return 2

    port = int(sys.argv[1])
    pass_bin = sys.argv[2]
    configured_store = sys.argv[3] if len(sys.argv) > 3 else ""

    server = http.server.ThreadingHTTPServer(
        ("127.0.0.1", port),
        make_handler(pass_bin, configured_store),
    )
    server.daemon_threads = True
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    finally:
        server.server_close()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
