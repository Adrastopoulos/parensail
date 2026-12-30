#!/usr/bin/env python3
"""A small language server. A name is a run of letters, and every file ending in .fake is source."""
import json, os, re, sys, threading, time
from urllib.parse import quote, unquote

modes = set(sys.argv[1:])
root, texts, cancelled = os.getcwd(), {}, 0
encoding = "utf-8" if "utf-8" in modes else "utf-16"
indexing = "slow" in modes or "endless" in modes
lock = threading.Lock()
RUN = os.urandom(8).hex()


def send(message):
    body = json.dumps(dict(message, jsonrpc="2.0")).encode()
    with lock:
        sys.stdout.buffer.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        sys.stdout.buffer.flush()


def units(text):
    return len(text.encode("utf-8" if encoding == "utf-8" else "utf-16-le")) // (1 if encoding == "utf-8" else 2)


def path(uri):
    return unquote(uri[len("file://"):])


def load(name):
    try:
        with open(name, encoding="utf-8") as file:
            texts[name] = file.read()
    except OSError:
        texts.pop(name, None)


def location(name, line, start, end):
    row = texts[name].split("\n")[line]
    return {"uri": "file://" + quote(name), "range": {"start": {"line": line, "character": units(row[:start])},
                                                     "end": {"line": line, "character": units(row[:end])}}}


def uses(word):
    return [location(name, i, m.start(), m.end()) for name, text in texts.items()
            for i, row in enumerate(text.split("\n")) for m in re.finditer(r"[a-z]+", row) if m.group() == word]


def index():
    global indexing
    send({"method": "$/progress", "params": {"token": 1, "value": {"kind": "begin", "title": "Reading files"}}})
    if "endless" in modes:
        return
    time.sleep(1)
    indexing = False
    send({"method": "$/progress", "params": {"token": 1, "value": {"kind": "end"}}})


def answer(method, params):
    if method == "workspace/symbol":
        first = sorted(texts)[0]
        return [{"name": name, "kind": 12, "location": location(first, 0, 0, 1)}
                for name in ("run-" + RUN, "cancelled-%d" % cancelled)]
    if method == "textDocument/documentSymbol":
        return []
    name, position = path(params["textDocument"]["uri"]), params["position"]
    row = texts[name].split("\n")[position["line"]]
    word = next((m.group() for m in re.finditer(r"[a-z]+", row) if units(row[:m.start()]) == position["character"]), None)
    if word == "crash":
        print("crashed on purpose", file=sys.stderr, flush=True)
        os._exit(3)
    return "hang" if word == "hang" else [] if indexing else uses(word)


for folder, _, names in os.walk(root):
    for name in names:
        if name.endswith(".fake"):
            load(os.path.join(folder, name))

while True:
    size = None
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            sys.exit(0)
        if not line.strip():
            break
        size = int(line.split(b":")[1])
    message = json.loads(sys.stdin.buffer.read(size))
    method, params = message.get("method"), message.get("params") or {}
    if method == "initialize":
        # Like clojure-lsp, it knows no code if it cannot write into this directory.
        cache = (params.get("initializationOptions") or {}).get("cache-in")
        if "cache" in modes:
            try:
                kept = sorted(os.listdir(cache))
                open(os.path.join(cache, "new"), "w").close()
                RUN = ",".join(kept)
            except (OSError, TypeError):
                texts = {}
        send({"id": message["id"], "result": {"capabilities": {"positionEncoding": encoding}}})
    elif method == "initialized" and indexing:
        threading.Thread(target=index, daemon=True).start()
    elif method == "exit":
        sys.exit(0)
    elif method == "$/cancelRequest":
        cancelled += 1
    elif method == "textDocument/didOpen":
        texts[path(params["textDocument"]["uri"])] = params["textDocument"]["text"]
    elif method == "textDocument/didChange":
        texts[path(params["textDocument"]["uri"])] = params["contentChanges"][0]["text"]
    elif method == "workspace/didChangeWatchedFiles":
        for change in params["changes"]:
            load(path(change["uri"]))
    elif method and "id" in message:
        result = answer(method, params)
        if result != "hang":
            send({"id": message["id"], "result": result})
