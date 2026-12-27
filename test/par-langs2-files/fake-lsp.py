#!/usr/bin/env python3
"""Small language server on stdin/stdout for test/par-langs2-eglot.el."""
import json
import sys

seen = []
docs = {}


def send(msg):
    body = json.dumps(dict(msg, jsonrpc="2.0"), sort_keys=True).encode()
    sys.stdout.buffer.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
    sys.stdout.buffer.flush()


def recv():
    length = None
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        if line == b"\r\n":
            break
        name, _, value = line.partition(b":")
        if name.lower() == b"content-length":
            length = int(value)
    return json.loads(sys.stdin.buffer.read(length))


def rng(line, start, end):
    return {"start": {"line": line, "character": start},
            "end": {"line": line, "character": end}}


def diagnostics(uri):
    out = []
    for i, line in enumerate(docs[uri].split("\n")):
        col = line.find("bogus")
        if col >= 0:
            out.append({"range": rng(i, col, col + 5), "severity": 1,
                        "message": "bogus is not defined ☃"})
    send({"method": "textDocument/publishDiagnostics",
          "params": {"uri": uri, "diagnostics": out}})


def offset(text, pos):
    lines = text.split("\n")
    return sum(len(x) + 1 for x in lines[:pos["line"]]) + pos["character"]


while True:
    msg = recv()
    if msg is None:
        break
    method = msg.get("method")
    params = msg.get("params") or {}
    ident = msg.get("id")
    if method is None:
        continue
    seen.append(method)
    if method == "initialize":
        send({"id": ident, "result": {"capabilities": {
            "textDocumentSync": {"openClose": True, "change": 2},
            "hoverProvider": True,
            "completionProvider": {"triggerCharacters": ["."]},
            "definitionProvider": True,
            "documentSymbolProvider": True,
            "documentFormattingProvider": True,
            "renameProvider": True},
            "serverInfo": {"name": "fake", "version": "1"}}})
    elif method == "textDocument/didOpen":
        doc = params["textDocument"]
        docs[doc["uri"]] = doc["text"]
        diagnostics(doc["uri"])
    elif method == "textDocument/didChange":
        uri = params["textDocument"]["uri"]
        for change in params["contentChanges"]:
            if "range" in change:
                text = docs[uri]
                a = offset(text, change["range"]["start"])
                b = offset(text, change["range"]["end"])
                docs[uri] = text[:a] + change["text"] + text[b:]
            else:
                docs[uri] = change["text"]
        diagnostics(uri)
    elif method == "textDocument/hover":
        send({"id": ident, "result": {"contents": {
            "kind": "plaintext",
            "value": "hover at %d:%d" % (params["position"]["line"],
                                         params["position"]["character"])}}})
    elif method == "textDocument/completion":
        send({"id": ident, "result": {"isIncomplete": False, "items": [
            {"label": "alpha_one", "kind": 3, "detail": "def"},
            {"label": "alpha_two", "kind": 6},
            {"label": "beta", "kind": 6}]}})
    elif method == "textDocument/definition":
        send({"id": ident, "result": [{
            "uri": params["textDocument"]["uri"], "range": rng(0, 4, 9)}]})
    elif method == "textDocument/documentSymbol":
        send({"id": ident, "result": [
            {"name": "first", "kind": 12, "range": rng(0, 0, 9),
             "selectionRange": rng(0, 4, 9)}]})
    elif method == "textDocument/formatting":
        send({"id": ident, "result": [
            {"range": rng(1, 0, 0), "newText": "    "}]})
    elif method == "textDocument/rename":
        uri = params["textDocument"]["uri"]
        edits = []
        for i, line in enumerate(docs[uri].split("\n")):
            col = line.find("first")
            if col >= 0:
                edits.append({"range": rng(i, col, col + 5),
                              "newText": params["newName"]})
        send({"id": ident, "result": {"changes": {uri: edits}}})
    elif method == "test/echo":
        send({"id": ident, "result": params})
    elif method == "test/fail":
        send({"id": ident, "error": {"code": -32001, "message": "no luck",
                                     "data": {"why": "asked"}}})
    elif method == "test/notifyMe":
        send({"method": "test/notified", "params": {"n": 1}})
        send({"id": 9001, "method": "test/ask", "params": {"q": "x"}})
        send({"id": ident, "result": None})
    elif method == "test/seen":
        send({"id": ident, "result": seen})
    elif method == "test/never":
        pass
    elif method == "shutdown":
        send({"id": ident, "result": None})
    elif method == "exit":
        break
    elif ident is not None:
        send({"id": ident, "error": {"code": -32601, "message": "unknown"}})
