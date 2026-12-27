#!/usr/bin/env python3
"""TLS peers for par-gnutls-session.el, on ports of 127.0.0.1.

usage: par-gnutls-server.py DIRECTORY

Makes a private CA and certificates in DIRECTORY with openssl, listens, and
writes DIRECTORY/ports ("NAME PORT" lines).  Every key is new and stays in
DIRECTORY, which the caller deletes.  Ends after 300 seconds, or when
DIRECTORY/stop exists.  While DIRECTORY/late exists, TLS peers wait before
the handshake.

After the handshake a peer reads one line and answers it:
  hello      "HELLO CLIENT-SUBJECT SERVER-NAME", then an orderly close
  size N     reads N more bytes and answers their SHA-256
  big N      N bytes
  parts      one record, sent byte group by byte group with pauses
  held N     N bytes in one TCP segment, then the connection stays open
             until the next line
  echo       every later line, until the line "end"
  cut        a complete record, then half of one, then a closed connection
  abrupt     a complete record, then a closed connection without close-notify
"""
import hashlib
import os
from pathlib import Path
import socket
import ssl
import subprocess
import sys
import threading
import time
import warnings

warnings.simplefilter("ignore", DeprecationWarning)
work = Path(sys.argv[1])
VALID = ("20200101000000Z", "20990101000000Z")
CONFIG = """
[ca]
default_ca = main
[main]
database = {name}.index
new_certs_dir = .
serial = {name}.serial
crlnumber = {name}.crlnumber
default_md = sha256
policy = any
unique_subject = no
[any]
commonName = supplied
[req]
distinguished_name = dn
prompt = no
[dn]
CN = placeholder
[authority]
basicConstraints = critical,CA:true
keyUsage = critical,keyCertSign,cRLSign
subjectKeyIdentifier = hash
[host]
basicConstraints = critical,CA:false
subjectAltName = {san}
"""


def openssl(*args):
    subprocess.run(["openssl", *args], cwd=work, check=True,
                   stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)


def make(name, issuer, extensions, dates=VALID, san="DNS:localhost"):
    """Make NAME.key and NAME.pem, signed by ISSUER (itself for a root)."""
    (work / f"{name}.cnf").write_text(CONFIG.format(name=issuer, san=san))
    if extensions == "authority" or issuer == name:
        (work / f"{name}.index").write_text("")
        (work / f"{name}.serial").write_text("1000\n")
        (work / f"{name}.crlnumber").write_text("01\n")
    openssl("req", "-new", "-newkey", "ec", "-pkeyopt",
            "ec_paramgen_curve:prime256v1", "-nodes", "-subj", f"/CN={name}",
            "-config", f"{name}.cnf", "-keyout", f"{name}.key",
            "-out", f"{name}.csr")
    signer = (["-selfsign", "-keyfile", f"{name}.key"] if issuer == name else
              ["-cert", f"{issuer}.pem", "-keyfile", f"{issuer}.key"])
    openssl("ca", "-batch", "-notext", "-config", f"{name}.cnf", *signer,
            "-extensions", extensions, "-startdate", dates[0],
            "-enddate", dates[1], "-in", f"{name}.csr", "-out", f"{name}.pem")


def context(chain, key, old=False, client=False):
    result = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    if old:
        result.set_ciphers("ALL:@SECLEVEL=0")
        result.minimum_version = result.maximum_version = ssl.TLSVersion.TLSv1_1
    if client:
        result.verify_mode = ssl.CERT_REQUIRED
        result.load_verify_locations(work / "root.pem")
    text = "".join((work / f"{name}.pem").read_text() for name in chain)
    path = work / ("-".join(chain) + ".chain")
    path.write_text(text)
    result.load_cert_chain(path, work / f"{key}.key")
    return result


class Peer:
    """A TLS connection whose encrypted bytes this program sends itself."""

    def __init__(self, connection, tls):
        self.connection = connection
        self.inside, self.outside = ssl.MemoryBIO(), ssl.MemoryBIO()
        self.name = None
        tls.sni_callback = self.server_name
        self.tls = tls.wrap_bio(self.inside, self.outside, server_side=True)

    def server_name(self, _tls, name, _context):
        self.name = name

    def flush(self):
        if self.outside.pending:
            self.connection.sendall(self.outside.read())

    def run(self, function, *args):
        while True:
            try:
                result = function(*args)
                self.flush()
                return result
            except ssl.SSLWantReadError:
                self.flush()
                data = self.connection.recv(65536)
                if not data:
                    raise ConnectionError("closed")
                self.inside.write(data)
            except ssl.SSLError:
                self.flush()
                raise

    def read(self, size):
        return self.run(self.tls.read, size)

    def write(self, data):
        for start in range(0, len(data), 16384):
            self.run(self.tls.write, data[start:start + 16384])

    def serve(self):
        self.run(self.tls.do_handshake)
        line = b""
        while not line.endswith(b"\n"):
            line += self.read(1)
        words = line.decode().split()
        if words[0] == "hello":
            peer = self.tls.getpeercert() or {}
            subject = peer.get("subject", ((("", "none"),),))[0][0][1]
            self.write(f"HELLO {subject} {self.name}\n".encode())
        elif words[0] == "size":
            digest, left = hashlib.sha256(), int(words[1])
            time.sleep(0.2)             # let the client fill its socket
            while left:
                data = self.read(min(left, 16384))
                digest.update(data)
                left -= len(data)
            self.write(digest.hexdigest().encode() + b"\n")
        elif words[0] == "big":
            self.write(bytes(i % 251 for i in range(int(words[1]))))
        elif words[0] == "parts":
            self.tls.write(b"in several parts\n")
            record = self.outside.read()
            for start in (0, 3, 5, 6, 12):
                stop = {0: 3, 3: 5, 5: 6, 6: 12, 12: len(record)}[start]
                self.connection.sendall(record[start:stop])
                time.sleep(0.05)
        elif words[0] == "held":
            self.write(b"x" * int(words[1]))
            self.read(1)
        elif words[0] == "echo":
            line = b""
            while line != b"end\n":
                line = b""
                while not line.endswith(b"\n"):
                    line += self.read(1)
                self.write(b"<" + line)
        else:
            self.write(b"complete\n")
            if words[0] == "cut":
                self.tls.write(b"never seen" * 100)
                self.connection.sendall(self.outside.read()[:300])
            return
        try:
            self.tls.unwrap()
        except ssl.SSLError:
            pass
        self.flush()


def accept(listener, tls, behavior):
    while True:
        connection, _ = listener.accept()
        threading.Thread(target=answer, args=(connection, tls, behavior),
                         daemon=True).start()


def answer(connection, tls, behavior):
    connection.settimeout(60)
    try:
        converse(connection, tls, behavior)
    except (OSError, ConnectionError):
        pass
    # An orderly end of the TCP stream, not a reset.
    try:
        connection.shutdown(socket.SHUT_WR)
        while connection.recv(65536):
            pass
    except OSError:
        pass
    finally:
        connection.close()


def converse(connection, tls, behavior):
    if behavior == "cut-handshake":
        connection.recv(65536)
        connection.sendall(b"\x16\x03\x03\x00\x7a\x02\x00\x00\x76\x03\x03")
    elif behavior == "close-first":
        connection.recv(65536)
    elif behavior == "clear-text":
        connection.recv(65536)
        connection.sendall(b"HTTP/1.0 400 Bad Request\r\n\r\n")
    elif behavior == "mute":
        time.sleep(60)
    else:
        # GNU can finish a nonblocking handshake before it has seen the TCP
        # connection complete, and the process then stays in `connect' for
        # good.  A late answer keeps the client out of that race.
        if (work / "late").exists():
            time.sleep(0.5)
        Peer(connection, tls()).serve()


def main():
    os.umask(0o077)
    make("root", "root", "authority")
    make("middle", "root", "authority")
    make("good", "root", "host", san="DNS:localhost,IP:127.0.0.1")
    make("expired", "root", "host", ("20200101000000Z", "20201231000000Z"))
    make("future", "root", "host", ("20980101000000Z", "20990101000000Z"))
    make("other", "root", "host", san="DNS:other.example")
    make("revoked", "root", "host")
    make("leaf", "middle", "host")
    make("alone", "alone", "host")
    make("client", "root", "host")
    openssl("ca", "-config", "root.cnf", "-cert", "root.pem", "-keyfile",
            "root.key", "-revoke", "revoked.pem")
    openssl("ca", "-config", "root.cnf", "-cert", "root.pem", "-keyfile",
            "root.key", "-gencrl", "-crldays", "2", "-out", "root.crl")
    openssl("pkcs8", "-topk8", "-in", "client.key", "-out", "client-secret.key",
            "-passout", "pass:sesame")
    peers = {name: lambda name=name: context([name], name)
             for name in ("good", "expired", "future", "other", "revoked",
                          "alone")}
    peers["chain"] = lambda: context(["leaf", "middle"], "leaf")
    peers["incomplete"] = lambda: context(["leaf"], "leaf")
    peers["old"] = lambda: context(["good"], "good", old=True)
    peers["client"] = lambda: context(["good"], "good", client=True)
    for name in ("cut-handshake", "close-first", "clear-text", "mute"):
        peers[name] = None
    lines = []
    for name, tls in peers.items():
        listener = socket.create_server(("127.0.0.1", 0))
        lines.append(f"{name} {listener.getsockname()[1]}\n")
        threading.Thread(target=accept, args=(listener, tls, name),
                         daemon=True).start()
        # `localhost' may be ::1 first: listen there too, on the same port.
        try:
            six = socket.create_server(("::1", listener.getsockname()[1]),
                                       family=socket.AF_INET6)
        except OSError:
            continue
        threading.Thread(target=accept, args=(six, tls, name),
                         daemon=True).start()
    with socket.create_server(("127.0.0.1", 0)) as closed:
        lines.append(f"refused {closed.getsockname()[1]}\n")
    (work / "ports.new").write_text("".join(lines))
    (work / "ports.new").rename(work / "ports")
    end = time.monotonic() + 300
    while time.monotonic() < end and work.exists() and not (work / "stop").exists():
        time.sleep(0.1)


main()
