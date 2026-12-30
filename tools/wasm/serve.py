#!/usr/bin/env python3
"""Serve the demo page of the wasm runtime: serve.py [--port N] [--build DIR].

The page needs cross-origin isolation (for SharedArrayBuffer), hence the two
headers.  Only the files the page uses are served.
"""
import argparse
import functools
import http.server
from pathlib import Path

here = Path(__file__).resolve().parent
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('--port', type=int, default=8080)
p.add_argument('--build', type=Path, default=here.parents[1] / 'build' / 'wasm')
a = p.parse_args()
FILES = {
    '/': here / 'demo' / 'index.html',
    '/index.html': here / 'demo' / 'index.html',
    '/worker.mjs': here / 'demo' / 'worker.mjs',
    '/repl.el': here / 'demo' / 'repl.el',
    '/nelisp-host.mjs': here / 'nelisp-host.mjs',
    '/nelisp.wasm': a.build / 'nelisp.wasm',
    '/nemacs-runtime.dump': a.build / 'nemacs-runtime.dump',
}
TYPES = {'.html': 'text/html; charset=utf-8', '.mjs': 'text/javascript', '.wasm': 'application/wasm'}


class Handler(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        path = FILES.get(self.path.split('?')[0])
        if path is None or not path.is_file():
            self.send_error(404)
            return
        data = path.read_bytes()
        self.send_response(200)
        self.send_header('Content-Type', TYPES.get(path.suffix, 'application/octet-stream'))
        self.send_header('Content-Length', str(len(data)))
        self.send_header('Cross-Origin-Opener-Policy', 'same-origin')
        self.send_header('Cross-Origin-Embedder-Policy', 'require-corp')
        self.end_headers()
        self.wfile.write(data)


server = http.server.ThreadingHTTPServer(('127.0.0.1', a.port), Handler)
print(f'http://localhost:{server.server_address[1]}/', flush=True)  # --port 0 picks one
server.serve_forever()
