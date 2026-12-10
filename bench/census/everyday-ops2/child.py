"""Local pipe fixtures for the filter and JSON-RPC census rows."""

import os
import sys


def stream():
    line = (b"0123456789" * 410)[:4095] + b"\n"
    block = line * 16
    for _ in range(800):
        pending = memoryview(block)
        while pending:
            pending = pending[os.write(1, pending):]


def rpc():
    import json

    source = sys.stdin.buffer
    sink = sys.stdout.buffer
    while True:
        header = source.readline()
        if not header:
            return
        name, length = header.split(b":", 1)
        assert name.lower() == b"content-length"
        assert source.readline() == b"\r\n"
        request = json.loads(source.read(int(length)))
        assert request["jsonrpc"] == "2.0" and request["method"] == "textDocument/hover"
        response = json.dumps({
            "jsonrpc": "2.0",
            "id": request["id"],
            "result": request["params"],
        }, ensure_ascii=False, separators=(",", ":")).encode()
        sink.write(b"Content-Length: %d\r\n\r\n" % len(response))
        sink.write(response)
        sink.flush()


if __name__ == "__main__":
    {"stream": stream, "rpc": rpc}[sys.argv[1]]()
