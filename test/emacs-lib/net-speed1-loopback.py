#!/usr/bin/env python3
"""Exercise GNU and NeLisp network process APIs against the same local peer."""
import argparse
import json
import os
from pathlib import Path
import re
import socket
import socketserver
import subprocess
import tempfile
import threading
import time

ROOT = Path(__file__).resolve().parents[2]
ROWS = ROOT / "test/emacs-lib/net-speed1-loopback.el"
UPLOAD_SIZE = 4 * 1024 * 1024
WAIT_SECONDS = 0.2


class LoopbackPeer(socketserver.StreamRequestHandler):
    def handle(self):
        request = self.rfile.readline(32)
        if request == b"parts\n":
            self.wfile.write(b"abc")
            if self.rfile.readline(32) == b"next\n":
                self.wfile.write(b"def")
        elif request == b"coding\n":
            self.wfile.write("日本語".encode())
        elif request == b"wait\n":
            time.sleep(WAIT_SECONDS)
            self.wfile.write(b"ok")
        elif request == b"eof\n":
            time.sleep(WAIT_SECONDS)
        elif request == b"timeout\n":
            time.sleep(WAIT_SECONDS)
        elif request == b"upload\n":
            # Leave the client enough time to fill its nonblocking send buffer.
            time.sleep(0.15)
            remaining = UPLOAD_SIZE
            while remaining:
                chunk = self.rfile.read(min(65536, remaining))
                if not chunk or chunk != b"z" * len(chunk):
                    return
                remaining -= len(chunk)
            self.wfile.write(b"stored")


def run_client(command, environment):
    completed = subprocess.run(command, env=environment, cwd=ROOT,
                               capture_output=True, text=True, timeout=60)
    if completed.returncode:
        raise RuntimeError(completed.stderr)
    if completed.stderr:
        print(completed.stderr, end="")
    rows = [line for line in completed.stdout.splitlines() if line.startswith("NET ")]
    if len(rows) != 8:
        raise RuntimeError(completed.stdout)
    return rows


def batch_preamble(path):
    core = ROOT / "packages/emacs-lib-core/src"
    ffi = ROOT / "packages/nl-ffi/src"
    async_core = ROOT / "packages/nelisp-eventloop/src/nelisp-async-core.el"
    path.write_text(
        f"(setq load-path (append '({json.dumps(str(core))} "
        f"{json.dumps(str(ffi))}) load-path))\n"
        f"(load {json.dumps(str(core / 'emacs-network-syscall-shim.el'))} nil t t)\n"
        "(require 'emacs-process-events)\n"
        "(require 'emacs-process-builtins)\n"
        "(require 'emacs-cc-gnutls-1)\n"
        f"(load {json.dumps(str(async_core))} nil t t)\n"
        "(defalias 'sleep-for #'nelisp-async-core--nanosleep)\n"
        "(require 'emacs-command-loop)\n"
        "(emacs-process-builtins-install-shared-wait)\n"
        "(setq emacs-standalone-force-mode t)\n"
        f"(load {json.dumps(str(ROWS))} nil t t)\n",
        encoding="utf-8",
    )


def check_blocking_poll(trace):
    for case in ("reply", "eof"):
        _, marker, rest = trace.partition(f"NET-TRACE {case} begin")
        segment, end, _ = rest.partition(f"NET-TRACE {case} end")
        if (not marker or not end or "nanosleep(" in segment
                or not re.search(r"poll\(\[.*events=POLLIN.*\], \d+, [1-9]\d*\)\s+= [1-9]",
                                 segment)):
            raise SystemExit(f"{case}: no blocking readiness wake in the shared wait")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gnu", default="emacs")
    parser.add_argument("--nelisp", default=str(ROOT / "target/nelisp"))
    parser.add_argument("--bootstrap", type=Path,
                        help="Override the batch preamble that loads the NeLisp parity rows")
    parser.add_argument("--require-blocking-poll", action="store_true",
                        help="Verify readiness wakes under strace on the shared wait")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="nelisp-net-par-") as directory, \
         socketserver.ThreadingTCPServer(("127.0.0.1", 0), LoopbackPeer) as peer, \
         socket.socket(socket.AF_INET, socket.SOCK_STREAM) as refused:
        preamble = args.bootstrap
        if preamble is None:
            preamble = Path(directory) / "bootstrap.el"
            batch_preamble(preamble)
        refused.bind(("127.0.0.1", 0))
        threading.Thread(target=peer.serve_forever, daemon=True).start()
        try:
            env = dict(os.environ, NET_PORT=str(peer.server_address[1]),
                       NET_REFUSED=str(refused.getsockname()[1]))
            gnu = run_client([args.gnu, "-Q", "--batch", "-l", str(ROWS)], env)
            command = [args.nelisp, "--load", str(preamble)]
            if args.require_blocking_poll:
                trace = Path(directory) / "poll.trace"
                env["NET_TRACE_WAIT"] = "1"
                command = ["strace", "-qq", "-e", "poll,nanosleep,clock_nanosleep,write",
                           "-o", str(trace), *command]
            nelisp = run_client(command, env)
            if args.require_blocking_poll:
                check_blocking_poll(trace.read_text(encoding="utf-8"))
        finally:
            peer.shutdown()
    for row in nelisp:
        print(row)
    if gnu != nelisp:
        raise SystemExit("GNU and NeLisp rows differ:\n" + "\n".join(gnu))


if __name__ == "__main__":
    main()
