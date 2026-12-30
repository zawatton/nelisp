#!/usr/bin/env python3
"""HTTPS (and one HTTP) server for the par-net3 tests, on 127.0.0.1.

usage: par-net3-https-server.py DIRECTORY [ARCHIVE-ROOT]

Makes a private CA and a certificate for localhost in DIRECTORY, listens, and
writes DIRECTORY/ports ("NAME PORT" lines): `https', `http', and `other', an
HTTPS port whose certificate is for another host.  Files below ARCHIVE-ROOT
are served under /elpa/.  Ends after 400 seconds, or when DIRECTORY/stop
exists.  DIRECTORY/requests has one line for each request: the number of the
connection, the method, the path.
"""
import base64
import gzip
import hashlib
import http.server
import json
import os
from pathlib import Path
import socket
import socketserver
import ssl
import subprocess
import sys
import threading
import time
import urllib.parse

work = Path(sys.argv[1])
archive = Path(sys.argv[2]) if len(sys.argv) > 2 else None
lock = threading.Lock()
connections = 0
events = threading.Event()


def openssl(*args):
    subprocess.run(["openssl", *args], cwd=work, check=True,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


def make_certificates():
    key = ["-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:prime256v1", "-nodes"]
    openssl("req", "-x509", *key, "-subj", "/CN=par-net3 CA", "-days", "2",
            "-addext", "basicConstraints=critical,CA:true",
            "-keyout", "root.key", "-out", "root.pem")
    openssl("req", "-x509", *key, "-subj", "/CN=untrusted CA", "-days", "2",
            "-addext", "basicConstraints=critical,CA:true",
            "-keyout", "untrusted-root.key", "-out", "untrusted-root.pem")
    for name, san in (("good", "DNS:localhost,IP:127.0.0.1"),
                      ("other", "DNS:other.example")):
        (work / f"{name}.ext").write_text(
            f"basicConstraints=critical,CA:false\nsubjectAltName={san}\n")
        openssl("req", "-new", *key, "-subj", f"/CN={name}",
                "-keyout", f"{name}.key", "-out", f"{name}.csr")
        openssl("x509", "-req", "-in", f"{name}.csr", "-CA", "root.pem",
                "-CAkey", "root.key", "-CAcreateserial", "-days", "1",
                "-extfile", f"{name}.ext", "-out", f"{name}.pem")

    (work / "expired.ext").write_text(
        "basicConstraints=critical,CA:false\nsubjectAltName=DNS:localhost\n")
    (work / "expired.cnf").write_text(
        "[ ca ]\ndefault_ca = CA_default\n[ CA_default ]\n"
        "database = index.txt\nnew_certs_dir = newcerts\nserial = ca.srl\n"
        "private_key = root.key\ncertificate = root.pem\ndefault_md = sha256\n"
        "policy = policy_any\n[ policy_any ]\ncommonName = supplied\n"
        "[ v3_req ]\nbasicConstraints = critical,CA:false\n"
        "subjectAltName = DNS:localhost\n")
    (work / "newcerts").mkdir()
    (work / "index.txt").write_text("")
    (work / "ca.srl").write_text("01\n")
    openssl("req", "-new", *key, "-subj", "/CN=localhost",
            "-keyout", "expired.key", "-out", "expired.csr")
    openssl("ca", "-batch", "-config", "expired.cnf", "-in", "expired.csr",
            "-out", "expired.pem", "-startdate", "20200101000000Z",
            "-enddate", "20200102000000Z", "-extensions", "v3_req", "-notext")


def pattern(size):
    return bytes(32 + i % 91 for i in range(size))


class Handler(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    server_version = "par-net3"
    sys_version = ""

    def setup(self):
        global connections
        with lock:
            connections += 1
            self.number = connections
        super().setup()

    def date_time_string(self, timestamp=None):
        return "Thu, 01 Jan 2026 00:00:00 GMT"

    def log_message(self, *_args):
        pass

    def reply(self, body, status=200, kind="text/plain", **headers):
        self.send_response(status)
        self.send_header("Content-Type", kind)
        for name, value in headers.items():
            self.send_header(name.replace("_", "-"), value)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def chunk(self, data):
        self.wfile.write(b"%x\r\n%s\r\n" % (len(data), data))
        self.wfile.flush()

    def start_chunks(self, kind="text/plain"):
        self.send_response(200)
        self.send_header("Content-Type", kind)
        self.send_header("Transfer-Encoding", "chunked")
        self.end_headers()

    def body(self):
        if self.headers.get("Transfer-Encoding") != "chunked":
            return self.rfile.read(int(self.headers.get("Content-Length") or 0))
        parts = []
        while True:
            count = int(self.rfile.readline().strip() or b"0", 16)
            parts.append(self.rfile.read(count))
            self.rfile.readline()
            if not count:
                return b"".join(parts)

    def frame(self, opcode, payload, fin=True):
        head = bytes([(0x80 if fin else 0) | opcode])
        if len(payload) < 126:
            head += bytes([len(payload)])
        elif len(payload) < 65536:
            head += bytes([126]) + len(payload).to_bytes(2, "big")
        else:
            head += bytes([127]) + len(payload).to_bytes(8, "big")
        self.wfile.write(head + payload)
        self.wfile.flush()

    def websocket(self):
        """RFC 6455: echo, ping, a fragmented reply and the closing handshake."""
        key = self.headers.get("Sec-WebSocket-Key", "")
        digest = hashlib.sha1((key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
                              .encode()).digest()
        self.send_response(101)
        self.send_header("Upgrade", "websocket")
        self.send_header("Connection", "Upgrade")
        self.send_header("Sec-WebSocket-Accept",
                         base64.b64encode(digest).decode())
        self.end_headers()
        self.wfile.flush()
        self.close_connection = True
        while True:
            head = self.rfile.read(2)
            if len(head) < 2:
                return
            opcode, length = head[0] & 15, head[1] & 127
            if length == 126:
                length = int.from_bytes(self.rfile.read(2), "big")
            elif length == 127:
                length = int.from_bytes(self.rfile.read(8), "big")
            mask = self.rfile.read(4) if head[1] & 128 else bytes(4)
            data = bytes(b ^ mask[i % 4]
                         for i, b in enumerate(self.rfile.read(length)))
            if opcode == 8:
                self.frame(8, data)
                return
            if opcode == 9:
                self.frame(10, data)
            elif data == b"fragments":
                self.frame(1, b"one ", fin=False)
                self.frame(9, b"in between")
                self.frame(0, b"two ", fin=False)
                self.frame(0, b"three")
            elif opcode in (1, 2):
                self.frame(opcode, data)

    def serve(self):
        data = self.body()
        parts = urllib.parse.urlsplit(self.path)
        path, query = parts.path, urllib.parse.parse_qs(parts.query)
        size = int(query.get("n", ["0"])[0])
        with lock, open(work / "requests", "a", encoding="utf-8") as log:
            log.write(f"{self.number} {self.command} {self.path}\n")
        if path == "/ws":
            self.websocket()
        elif path == "/hello":
            self.reply(b"hello\n")
        elif path == "/utf8":
            self.reply("h\u00e9 \u65e5\u672c\n".encode(),
                       kind="text/plain; charset=utf-8")
        elif path == "/connection":
            self.reply(f"connection {self.number}\n".encode())
        elif path == "/close":
            self.close_connection = True
            self.reply(b"closing\n", Connection="close")
        elif path == "/until-end":
            self.close_connection = True
            self.send_response(200)
            self.send_header("Content-Type", "text/plain")
            self.send_header("Connection", "close")
            self.end_headers()
            self.wfile.write(b"until the end\n")
        elif path == "/moved":
            self.reply(b"", 302, Location="/hello")
        elif path == "/moved-chain":
            self.reply(b"", 302, Location=f"/moved-chain?n={size - 1}"
                       if size else "/hello")
        elif path == "/moved-loop":
            self.reply(b"", 302, Location="/moved-loop")
        elif path == "/moved-host":
            self.reply(b"", 301, Location=query["to"][0])
        elif path == "/post-moved":
            self.reply(b"", 303, Location="/hello")
        elif path == "/chunked":
            self.start_chunks()
            for start in range(0, size, 777):
                self.chunk(pattern(size)[start:start + 777])
            self.chunk(b"")
        elif path == "/chunked-slow":
            self.start_chunks()
            for piece in (b"1st ", b"2nd ", b"3rd"):
                self.chunk(piece)
                time.sleep(0.1)
            self.chunk(b"")
        elif path == "/gzip":
            wants = "gzip" in (self.headers.get("Accept-Encoding") or "")
            body = pattern(size)
            if wants:
                self.reply(gzip.compress(body, mtime=0), Content_Encoding="gzip")
            else:
                self.reply(body)
        elif path == "/gzip-chunked":
            self.send_response(200)
            self.send_header("Content-Type", "text/plain")
            self.send_header("Content-Encoding", "gzip")
            self.send_header("Transfer-Encoding", "chunked")
            self.end_headers()
            body = gzip.compress(pattern(size), mtime=0)
            for start in range(0, len(body), 777):
                self.chunk(body[start:start + 777])
            self.chunk(b"")
        elif path == "/large":
            self.reply(pattern(size), kind="application/octet-stream")
        elif path == "/slow":
            time.sleep(size / 1000)
            self.reply(f"slow {size}\n".encode())
        elif path == "/never":
            time.sleep(60)
        elif path == "/cut":
            self.close_connection = True
            self.send_response(200)
            self.send_header("Content-Type", "text/plain")
            self.send_header("Content-Length", "100")
            self.end_headers()
            self.wfile.write(b"only this")
            self.wfile.flush()
            # Let the client read the head before the connection goes.
            time.sleep(0.3)
        elif path == "/echo":
            self.reply(json.dumps(
                {"method": self.command, "type": self.headers.get("Content-Type"),
                 "length": len(data), "text": data.decode()}).encode(),
                kind="application/json")
        elif path == "/size":
            self.reply(f"{len(data)}\n".encode())
        elif path == "/private":
            if self.headers.get("Authorization") == "Basic dXNlcjpwYXNz":
                self.reply(b"in\n")
            else:
                self.reply(b"out\n", 401, WWW_Authenticate='Basic realm="r"')
        elif path == "/events":
            # Server-sent events: n of them, as fast as they are read.
            self.start_chunks("text/event-stream")
            for i in range(size):
                self.chunk(b"id: %d\ndata: %s\n\n" % (i, b"x" * 1000))
            self.chunk(b"")
        elif archive and path.startswith("/elpa/"):
            file = archive / urllib.parse.unquote(path[6:])
            if file.is_file():
                self.reply(file.read_bytes(), kind="application/octet-stream")
            else:
                self.reply(b"none\n", 404)
        else:
            self.reply(b"none\n", 404)

    do_GET = do_POST = do_PUT = do_DELETE = serve


class Server(socketserver.ThreadingMixIn, http.server.HTTPServer):
    daemon_threads = True
    context = None

    def finish_request(self, request, client_address):
        # In the thread, so that a slow handshake stops nobody else.
        if self.context:
            request.settimeout(60)
            # url.el connects without blocking, and GNU can finish such a
            # handshake before it has seen the TCP connection complete; the
            # process then stays in `connect' for good.  A late answer keeps
            # the client out of that race.
            time.sleep(0.3)
            try:
                request = self.context.wrap_socket(request, server_side=True)
            except (OSError, ssl.SSLError):
                return
        try:
            super().finish_request(request, client_address)
        except (OSError, ssl.SSLError):
            pass
        finally:
            if self.context:
                try:
                    request.unwrap()
                except (OSError, ValueError):
                    pass
                request.close()

    def handle_error(self, *_args):
        pass


def note(line):
    with lock, open(work / "requests", "a", encoding="utf-8") as log:
        log.write(line + "\n")


def mode():
    try:
        return (work / "relay-mode").read_text().strip() or "pass"
    except OSError:
        return "pass"


def pump(source, sink, stalls=False):
    try:
        while True:
            data = source.recv(65536)
            if not data:
                break
            # A dropped network: the bytes vanish, nothing is closed.
            if stalls and mode() == "stall":
                continue
            sink.sendall(data)
        sink.shutdown(socket.SHUT_WR)
    except OSError:
        pass


def tunnel(client, port, stalls=False):
    with socket.create_connection(("127.0.0.1", port)) as server:
        back = threading.Thread(target=pump, args=(server, client, stalls))
        back.start()
        pump(client, server, stalls)
        back.join()


class Proxy(socketserver.BaseRequestHandler):
    """An HTTP proxy: CONNECT tunnels and plain forwarding, to ALLOWED ports."""

    def handle(self):
        head = b""
        while b"\r\n\r\n" not in head:
            data = self.request.recv(65536)
            if not data:
                return
            head += data
        head, rest = head.split(b"\r\n\r\n", 1)
        lines = head.decode("latin-1").split("\r\n")
        method, target, version = lines[0].split(" ", 2)
        parts = urllib.parse.urlsplit(("//" if method == "CONNECT" else "") + target)
        note(f"proxy {method} {target}")
        if parts.port not in self.server.allowed:
            self.request.sendall(b"HTTP/1.1 403 Forbidden\r\nContent-Length: 3\r\n"
                                 b"Connection: close\r\n\r\nno\n")
            return
        if method == "CONNECT":
            self.request.sendall(b"HTTP/1.1 200 Connection established\r\n\r\n")
            tunnel(self.request, parts.port)
            return
        path = urllib.parse.urlunsplit(("", "", parts.path, parts.query, ""))
        kept = [line for line in lines[1:]
                if line.split(":")[0].lower() not in ("connection", "proxy-connection")]
        forwarded = "\r\n".join([f"{method} {path} {version}", *kept, "Connection: close"])
        with socket.create_connection(("127.0.0.1", parts.port)) as server:
            server.sendall(forwarded.encode("latin-1") + b"\r\n\r\n" + rest)
            pump(server, self.request)


class Relay(socketserver.BaseRequestHandler):
    """A path to the https server that relay-mode can delay, drop or refuse."""

    def handle(self):
        how = mode()
        note(f"relay {how}")
        if how == "refuse":
            return
        if how == "delay":
            time.sleep(1.0)
        try:
            tunnel(self.request, self.server.port, stalls=True)
        except OSError:
            pass


class Forwarder(socketserver.ThreadingTCPServer):
    daemon_threads = True

    def handle_error(self, *_args):
        pass


class Forwarder6(Forwarder):
    address_family = socket.AF_INET6


class Loopback6(socketserver.BaseRequestHandler):
    """Where `localhost' is ::1 first: pass the bytes on to 127.0.0.1."""

    def handle(self):
        try:
            tunnel(self.request, self.server.server_address[1])
        except OSError:
            pass


def serve6(port):
    try:
        server = Forwarder6(("::1", port), Loopback6)
    except OSError:
        return
    threading.Thread(target=server.serve_forever, daemon=True).start()


def main():
    os.umask(0o077)
    make_certificates()
    lines = []
    for name in ("https", "http", "other", "expired"):
        server = Server(("127.0.0.1", 0), Handler)
        if name != "http":
            context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
            pair = {"https": "good", "other": "other",
                    "expired": "expired"}[name]
            context.load_cert_chain(work / f"{pair}.pem", work / f"{pair}.key")
            server.context = context
        lines.append(f"{name} {server.server_address[1]}\n")
        threading.Thread(target=server.serve_forever, daemon=True).start()
    ports = dict(line.split() for line in lines)
    for name, handler in (("proxy", Proxy), ("relay", Relay)):
        server = Forwarder(("127.0.0.1", 0), handler)
        server.allowed = {int(ports["https"]), int(ports["http"])}
        server.port = int(ports["https"])
        lines.append(f"{name} {server.server_address[1]}\n")
        threading.Thread(target=server.serve_forever, daemon=True).start()
    for line in lines:
        serve6(int(line.split()[1]))
    (work / "ports.new").write_text("".join(lines))
    (work / "ports.new").rename(work / "ports")
    end = time.monotonic() + 400
    while time.monotonic() < end and work.exists() and not (work / "stop").exists():
        time.sleep(0.1)


main()
