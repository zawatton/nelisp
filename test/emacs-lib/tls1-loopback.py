#!/usr/bin/env python3
"""Exercise the dynamic reader against a loopback OpenSSL server."""
import argparse
import json
import os
from pathlib import Path
import socket
import socketserver
import subprocess
import tempfile
import threading
import time

ROOT = Path(__file__).resolve().parents[2]
CORE = ROOT / "packages/emacs-lib-core/src"
FFI = ROOT / "packages/nl-ffi/src"
ROWS = Path(__file__).with_suffix(".el")


class PlaintextPeer(socketserver.BaseRequestHandler):
    def handle(self):
        self.request.recv(4096)
        self.request.sendall(b"HTTP/1.0 400 Bad Request\r\n\r\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reader", type=Path)
    args = parser.parse_args()
    with (tempfile.TemporaryDirectory(prefix="nelisp-tls1-") as directory,
          socketserver.ThreadingTCPServer(("127.0.0.1", 0), PlaintextPeer) as plain):
        plain.daemon_threads = True
        threading.Thread(target=plain.serve_forever, daemon=True).start()
        work = Path(directory)
        key, cert = work / "key.pem", work / "cert.pem"
        subprocess.run(
            ["openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes",
             "-days", "1", "-subj", "/CN=localhost", "-keyout", key, "-out", cert],
            check=True, capture_output=True,
        )
        with socket.socket() as reservation:
            reservation.bind(("127.0.0.1", 0))
            port = str(reservation.getsockname()[1])
        bootstrap = work / "bootstrap.el"
        bootstrap.write_text(
            f"(setq load-path (append '({json.dumps(str(CORE))} "
            f"{json.dumps(str(FFI))}) load-path))\n"
            f"(load {json.dumps(str(ROWS))} nil t t)\n",
            encoding="utf-8",
        )
        with subprocess.Popen(
            ["openssl", "s_server", "-accept", f"127.0.0.1:{port}",
             "-cert", cert, "-key", key, "-www", "-quiet"],
            stdout=subprocess.DEVNULL,
        ) as server:
            try:
                deadline = time.monotonic() + 5
                while True:
                    try:
                        with socket.create_connection(("127.0.0.1", int(port)), timeout=0.1):
                            break
                    except ConnectionRefusedError:
                        if server.poll() is not None or time.monotonic() >= deadline:
                            raise
                        time.sleep(0.02)
                result = subprocess.run(
                    [str(args.reader.resolve()), "--load", str(bootstrap)],
                    cwd=ROOT, env=dict(os.environ, TLS_PORT=port,
                                       TLS_PLAIN_PORT=str(plain.server_address[1])),
                    capture_output=True, text=True, timeout=20, check=True,
                )
                if ("clean EOF" not in result.stdout or "plaintext peer rejected" not in result.stdout
                        or result.stderr):
                    raise RuntimeError(result.stdout + result.stderr)
                print(result.stdout, end="")
            finally:
                server.terminate()
                plain.shutdown()


if __name__ == "__main__":
    main()
