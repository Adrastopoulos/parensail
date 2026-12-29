"""Opens Parensail in a terminal for the first time, answers its questions, and
gets the first answer of a model. Then it adds a second service. first_start.py PROGRAM HOME"""
import fcntl, json, os, pty, re, select, struct, sys, termios, threading, time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Model(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *_):
        pass

    def reply(self, kind, text):
        self.send_response(200)
        self.send_header("Content-Type", kind)
        self.send_header("Content-Length", str(len(text)))
        self.end_headers()
        self.wfile.write(text)

    def do_GET(self):
        self.reply("application/json", json.dumps({"data": [{"id": "old-1", "created": 1}, {"id": "new-2", "created": 2}]}).encode())

    def do_POST(self):
        asked = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        answer = {"choices": [{"delta": {"content": f"Hello from {asked['model']}."}, "finish_reason": "stop"}]}
        self.reply("text/event-stream", f"data: {json.dumps(answer)}\n\ndata: [DONE]\n\n".encode())


def main(program, home):
    server = ThreadingHTTPServer(("127.0.0.1", 0), Model)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    pid, terminal = pty.fork()
    if pid == 0:
        os.execve(program, [program], {"HOME": home, "XDG_CONFIG_HOME": home + "/.config", "XDG_STATE_HOME": home + "/.local/state",
                                       "PATH": "/usr/bin:/bin", "TERM": "xterm-256color"})
    fcntl.ioctl(terminal, termios.TIOCSWINSZ, struct.pack("HHHH", 30, 100, 0, 0))
    started = time.time()
    for wanted, answer in [("Which service", "another"), ("Address of", f"127.0.0.1:{server.server_address[1]}"),
                           ("How do you sign in", ""), ("Which API", ""), ("Which model", ""), ("Ask anything", "hello"), ("Hello from new-2.", "(+ 40 2)"),
                           # The same chat goes on with a service that the person adds.
                           ("42", "(setup)"), ("Models and services", "add"), ("Which service", "another"),
                           ("Address of", f"127.0.0.1:{server.server_address[1]}"), ("How do you sign in", ""), ("Which API", ""),
                           ("Which model", "old-1"), ("from now on", ""), ("Added", "again"), ("Hello from old-1.", "(exit)")]:
        shown, end = b"", time.time() + 60
        while wanted not in re.sub(r"\x1b\[[0-9;:?]*[a-zA-Z]", "", shown.decode(errors="replace")):
            if time.time() > end:
                sys.exit(f"Not on screen: {wanted!r}. Instead: {shown[-3000:]!r}")
            if select.select([terminal], [], [], 0.05)[0]:
                shown += os.read(terminal, 65536)
        os.write(terminal, (answer + "\r").encode())
    print(f"The answer of the second service came {time.time() - started:.1f} seconds after the first start.")
    # Read to the end, or the program waits for its terminal.
    try:
        while select.select([terminal], [], [], 20)[0] and os.read(terminal, 65536):
            pass
    except OSError:
        pass
    os.waitpid(pid, 0)


main(*sys.argv[1:])
