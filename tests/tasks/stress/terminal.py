"""Open the clean Doom configuration in a PTY and drive its dashboard keys."""

import errno
import fcntl
import os
import pathlib
import pty
import select
import signal
import struct
import subprocess
import termios
import sys
import time

root, config, emacs, client = sys.argv[1:]
root = pathlib.Path(root).resolve()
address = (root / "address").read_text().strip()
assert address.startswith("127.0.0.1:") and address != "127.0.0.1:7358"
socket = root / "sockets" / "stress-tty"
boot = root / "tty.el"
boot.write_text(f'''(require 'server)
(setq server-name "stress-tty" server-socket-dir "{socket.parent}")
(server-start)
''')
environment = {"TERM": "xterm-256color", "HOME": str(root / "home"),
               "PATH": os.environ["PATH"], "DOOMDIR": config,
               "DOOMLOCALDIR": str(root / "local"), "TMPDIR": str(root),
               "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_CONFIG_NOSYSTEM": "1",
               "SCINDO_SESSIONS_DIR": str(root / "state"),
               "SCINDO_SESSIONS_URL": "http://" + address}
pid, fd = pty.fork()
if pid == 0:
    os.chdir(root)
    os.execve(emacs, [emacs, "-nw", "--init-directory", str(root / "doom-core"),
                     "-l", str(boot)], environment)


fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 36, 120, 0, 0))


def read_for(seconds):
    stop = time.monotonic() + seconds
    while (left := stop - time.monotonic()) > 0:
        if select.select([fd], [], [], left)[0]:
            try:
                log.write(os.read(fd, 65536))
                log.flush()
            except OSError as error:
                if error.errno != errno.EIO:
                    raise
                break


def evaluate(expr):
    with subprocess.Popen([client, "--socket-name", socket, "--eval", expr],
                          text=True, stdout=subprocess.PIPE) as request:
        stop = time.monotonic() + 10
        while request.poll() is None and time.monotonic() < stop:
            read_for(0.1)
        if request.poll() is None:
            request.kill()
            raise TimeoutError("Terminal Emacs server timed out")
        assert request.returncode == 0
        return request.stdout.read().strip()


try:
    with (root / "terminal.ansi").open("wb") as log:
        for _ in range(200):
            read_for(0.25)
            if socket.is_socket():
                break
        assert socket.is_socket(), "Terminal Doom did not open its private socket"
        read_for(1)
        os.write(fd, b"\x1bxbndos/task-dashboard-all\r")
        read_for(4)
        print(evaluate("(with-selected-window (selected-window) "
                       "(list (display-graphic-p) major-mode (buffer-size) (window-body-width)))"))
        os.write(fd, b"jjgr")
        read_for(2)
        print(evaluate("(with-selected-window (selected-window) "
                       "(list (line-number-at-pos) (buffer-size) (point) init-file-had-error))"))
finally:
    os.close(fd)
    try:
        os.kill(pid, signal.SIGTERM)
        for _ in range(20):
            if os.waitpid(pid, os.WNOHANG)[0]:
                break
            time.sleep(0.1)
        else:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
    except ProcessLookupError:
        pass
