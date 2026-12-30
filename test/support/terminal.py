"""Runs a program in a terminal of its own and prints what it shows there. When the
program says READY, the window gets another size. When it says WINCH at the end of a
line, somebody types Ctrl+C.
terminal.py PROGRAM ARGUMENT ..."""
import fcntl, os, pty, select, signal, struct, sys, termios, time

pid, terminal = pty.fork()
if pid == 0:
    # A script that starts this with & makes it ignore Ctrl+C, and each program would inherit that.
    for ignored in (signal.SIGINT, signal.SIGQUIT):
        signal.signal(ignored, signal.SIG_DFL)
    # A shell between them, as at a prompt: the program is not the first of its session.
    os.execv("/bin/sh", ["sh", "-c", '"$@"; exit $?', "sh"] + sys.argv[1:])
shown, sized, typed, started = b"", False, False, time.time()
while time.time() - started < 120:
    if select.select([terminal], [], [], 0.1)[0]:
        try:
            text = os.read(terminal, 4096)
        except OSError:
            break
        if not text:
            break
        shown += text
    if b"READY" in shown and not sized:
        fcntl.ioctl(terminal, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 100, 0, 0))
        sized = True
    if b"WINCH\r\n" in shown and not typed:
        os.write(terminal, b"\x03")
        typed = True
else:
    os.kill(pid, 9)
print(shown.decode(errors="replace"))
