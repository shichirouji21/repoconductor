"""One short session of an installed program on a terminal of its own: wait for a text, press a key, and see it end.

The test suite has the real terminal driver. This is for the checks that have no suite beside them: the public
installation, and the system's own Git."""

import fcntl
import os
import pathlib
import pty
import re
import select
import struct
import termios
import time

from common import need, run
import verify

QUIT = "(Q)uit"


def drive(command, cwd, env, steps, limit=60):
    """Starts a program and goes through the steps (text to wait for, keys to press). Returns its last screens in order.
    The program has to end by itself with status 0. It is waited for in any case."""
    master, slave = pty.openpty()  # this side of the terminal stays open, so that the last output is not lost
    until, screens, seen = time.monotonic() + limit, [], b""
    try:
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 100, 0, 0))
        child = verify.start(["/bin/sh", "-c", 'exec <"$0" >"$0" 2>&1 && exec "$@"', os.ttyname(slave), *command], cwd, env)

        def read():
            nonlocal seen
            if select.select([master], [], [], 0.05)[0]:
                seen += os.read(master, 65536)
                return True
            return False

        def shown():
            last = re.split(rb"\x1b\[2J", seen)[-1].decode(errors="replace")
            return re.sub(r"\x1b\[[0-9;?]*[A-Za-z]|\r", "", last)

        def waits():  # for a single key, with everything written before it read. Echo goes off last, see app/OS.hs.
            return not termios.tcgetattr(slave)[3] & (termios.ICANON | termios.ECHO) and not read()
        try:
            for text, keys in steps:
                while text not in shown() or not waits():
                    read()
                    need(child.poll() is None, f"the program ended early with status {child.returncode}: {shown()[-1500:]}")
                    need(time.monotonic() < until, f"no {text!r} on the screen: {shown()[-1500:]}")
                screens.append(shown())
                seen = b""
                os.write(master, keys.encode())
            while child.poll() is None and time.monotonic() < until:
                read()
            status = child.poll()
        finally:
            verify.end(child)
        need(status == 0, f"the program {'did not end' if status is None else f'ended with status {status}'}: {shown()[-1500:]}")
        return screens
    finally:
        os.close(slave)
        os.close(master)


def repositories(place, git, env):
    """A clone that is one commit behind its local remote, below place/work."""
    def commit(message):
        run(git, "-C", place / "origin", "commit", "-q", "--allow-empty", "-m", message, cwd=place, env=env)
    (place / "work").mkdir()
    run(git, "init", "-q", "-b", "main", place / "origin", cwd=place, env=env)
    commit("first")
    run(git, "clone", "-q", place / "origin", place / "work/example", cwd=place, env=env)
    commit("second")
    return place / "work"


def dashboard(program, place, git, env):
    """Status and one local Fetch in a disposable repository. Returns what the screens showed. The program can be a command."""
    place = pathlib.Path(place)
    place.mkdir()
    env = {**env, "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_CONFIG_NOSYSTEM": "1", "GIT_ALLOW_PROTOCOL": "file", "TERM": "xterm",
           **{f"GIT_{role}_{field}": "sandbox@example.invalid" for role in ("AUTHOR", "COMMITTER") for field in ("NAME", "EMAIL")}}
    root = repositories(place, git, env)

    def known():
        return run(git, "-C", root / "example", "rev-parse", "refs/remotes/origin/main", cwd=place, env=env)
    before = known()
    screens = drive([*(program if isinstance(program, list) else [program]), "--path", root], place, env, [(QUIT, "a"), ("(F)etch", "f"), (QUIT, "q")])
    row = [re.search(r"^1 +example +main +(\S+)", screen, re.M) for screen in (screens[0], screens[-1])]
    need(all(row) and [match[1] for match in row] == ["ok", "behind"], f"unexpected status before and after the Fetch:\n{screens[0]}\n{screens[-1]}")
    need(known() != before, "the Fetch did not move the remote's branch")
    return "\n---\n".join(screens)
