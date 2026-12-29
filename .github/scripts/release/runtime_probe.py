"""Offline behavioral checks for an already verified native installation.

Run on disposable copies only. Never return transcripts, paths or child output.
The SSH tests prove routing to local stand-ins, not the real client's behavior.
"""

from contextlib import contextmanager, suppress
import os
import hashlib
from contextvars import ContextVar
from pathlib import Path
import re
import select
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import termios
import time


def require(condition, message):
    if not condition:
        raise ValueError(message)


_history = ContextVar("native_operations", default=None)


@contextmanager
def observe():
    """Only the native verifier opts in. Do not retain terminal contents."""
    rows = []
    token = _history.set(rows)
    try:
        yield rows
    finally:
        _history.reset(token)


def _shape(tool, args, terminal):
    """Classify only this fixture vocabulary. Never record private values."""
    if terminal:
        require(tool=="repoconductor", "non-dashboard PTY")
        return "dashboard", ["--path", "--no-recurse", "--debug"]
    require(args, "missing operation")
    if tool=="ssh":
        flags = list(args[:-2])
        require(flags in (["-G","-T","-F"],["-v","-G","-T","-F"]), "wrong SSH fixture")
        return "ssh-settings", flags
    # Only flags preceding the verb can be global Git settings. For example
    # switch -q -c witness creates a branch and has no global configuration.
    if tool=="git" and args[0]=="switch":
        require(tuple(args)==("switch","-q","-c","witness"), "unexpected switch fixture")
        return "switch", list(args)
    if tool=="git" and args[0]=="-c":
        fields = []
        while args and args[0]=="-c":
            require(len(args)>2 and isinstance(args[1],str) and "=" in args[1], "incomplete Git option")
            key = args[1].partition("=")[0]
            args=args[2:]
            if key=="credential.helper":
                fields.append("credential.helper")
            elif key=="core.sshCommand":
                fields.append("core.sshCommand")
            elif re.fullmatch(r"http(?:\.https://(?:fixture|other)\.invalid/)?\.sslBackend",key):
                fields.append("http.sslBackend")
            else:
                raise ValueError("unapproved Git configuration")
        if tuple(args)==("credential","fill"):
            require(fields in (["credential.helper"],["credential.helper"]*2),"wrong credential settings")
            return "credential", ["-c","credential.helper"]*len(fields)+["credential","fill"]
        if args[0]=="config":
            require(fields==["core.sshCommand"] and tuple(args[1:])==("--get","core.sshCommand"),
                    "wrong configuration fixture")
            return "configuration", ["-c","core.sshCommand","config","--get"]
        require(fields==["http.sslBackend"] and tuple(args[:2])==("remote-https","probe")
                and len(args)==3, "wrong backend configuration fixture")
        return "configuration", ["-c","http.sslBackend","remote-https","probe"]
    return str(args[0]), [str(args[0])]


def observation(started, argv, status, stdout, stderr, *, terminal=False):
    rows = _history.get()
    if rows is None:
        return
    tool = Path(argv[0]).name
    require(tool in ("repoconductor", "git", "ssh"), "unrecognized release fixture command")
    action,shape = _shape(tool,argv[1:],terminal)
    rows.append(dict(start_ns=started, end_ns=time.monotonic_ns(), tool=tool, operation=action, shape=shape,
                     argv_sha256=hashlib.sha256(b"\0".join(map(os.fsencode, argv))).hexdigest(),
                     status=status, stdout_size=len(stdout), stderr_size=len(stderr),
                     stdout_sha256=hashlib.sha256(stdout).hexdigest(),
                     stderr_sha256=hashlib.sha256(stderr).hexdigest()))


class SessionRecord:
    """Bounded private observations. The session still owns the child."""

    def __init__(self):
        self.events = []
        self.output = bytearray()
        self.size = 0

    def event(self, name, child):
        self.events.append(dict(event=name, pid=child.pid, exit=child.returncode,
                                monotonic_ns=time.monotonic_ns(), size=self.size))

    def read(self, data):
        self.size += len(data)
        self.output.extend(data[:65536 - len(self.output)])


def reap(child, record=None):
    # The pid is ours only until the first successful wait. Each child
    # leads its own session, except before the PTY helper reaches login_tty.
    if child.poll() is None:
        try:
            if record:
                record.event("kill-group", child)
            os.killpg(child.pid, signal.SIGKILL)
        except ProcessLookupError:
            if record:
                record.event("kill-child", child)
            child.kill()
    try:
        child.wait(timeout=5)
        if record:
            record.event("waited", child)
    except subprocess.TimeoutExpired:
        raise ValueError("probe child did not exit") from None


def run(cwd, env, *argv):
    started = time.monotonic_ns()
    child = subprocess.Popen(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                             stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True)
    try:
        stdout, stderr = child.communicate(timeout=20)
        observation(started, argv, child.returncode, stdout, stderr)
        require(child.returncode == 0, f"fixture command failed ({Path(argv[0]).name} {argv[1]})")
        return stdout, stderr
    except subprocess.TimeoutExpired:
        raise ValueError("fixture command timed out") from None
    finally:
        reap(child)
        child.stdout.close()
        child.stderr.close()


# Use a fresh interpreter, not a preexec_fn in the driver. login_tty creates
# a session and installs the slave as the controlling terminal and descriptors
# 0..2. Keep the child's close-fds work bounded on hosts with very high limits.
LOGIN = """
import os, resource, sys
soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
if soft == resource.RLIM_INFINITY or soft > 1024:
    resource.setrlimit(resource.RLIMIT_NOFILE, (1024, hard))
os.login_tty(int(sys.argv[1]))
os.execvp(sys.argv[2], sys.argv[2:])
"""


def cursor_reply(data):
    # Linux asks for a series of cursor positions before reading consent.
    # Only answer the specific save / move / query / restore of app/OS.hs.
    pair = rb"\x1b\[([0-9]+;[0-9]+)H\x1b\[6n"
    request = re.search(rb"\x1b7(?:" + pair + rb")+\x1b8", data)
    require(request is not None, "missing terminal acknowledgement request")
    return b"".join(b"\x1b[" + position + b"R" for position in re.findall(pair, request[0]))


class Terminal:
    def __init__(self, master, child, record=None):
        self.record = record
        self.master, self.child = master, child

    def read(self, delay):
        if select.select([self.master], [], [], delay)[0]:
            with suppress(BlockingIOError):
                data = os.read(self.master, 65536)
                if self.record:
                    self.record.read(data)
                return data
        return b""

    def write(self, data):
        end = time.monotonic() + 2
        while data:
            require(time.monotonic() < end, "terminal write timed out")
            if select.select([], [self.master], [], 0.02)[1]:
                with suppress(BlockingIOError):
                    data = data[os.write(self.master, data):]

    def ready(self, line):
        # Darwin can invalidate the slave as the session leader exits.
        modes = termios.tcgetattr(self.master)[3]
        mask = termios.ECHO | termios.ICANON
        return modes & mask == (mask if line else 0)

    def step(self, key=b"", prompt=b"(Q)uit", *, line=False, question=False, timeout=30):
        self.write(key)
        data = bytearray()
        end = time.monotonic() + timeout
        acknowledge = question and sys.platform == "linux"
        while time.monotonic() < end:
            data.extend(self.read(0.01))
            require(len(data) < 4_000_000, "excessive terminal output")
            require(self.child.poll() is None, "dashboard exited before prompt")
            if prompt not in data or (acknowledge and b"\x1b8" not in data) or not self.ready(line):
                continue
            # A mode change can overtake the last bytes of a redraw.
            more = self.read(0.005)
            if more:
                data.extend(more)
                continue
            if acknowledge:
                self.write(cursor_reply(data))
            screen = data.rsplit(b"\x1b[2J\x1b[H", 1)[-1]
            return re.sub(rb"\x1b\[[0-9;]*m|\r", b"", screen)
        raise ValueError(f"dashboard not ready at {prompt!r}")

    def action(self, key, prompt=None):
        menu = self.step(b"a", b"(M)anual")
        require(b"Selected: 1 of 1 repositories" in menu, "unexpected action selection")
        return self.step(key, prompt, line=True) if prompt else self.step(key)

    def drain(self):
        # A session leader on Darwin may not finish exiting until we read.
        end = time.monotonic() + 5
        output = bytearray()
        while time.monotonic() < end:
            chunk = self.read(0.02)
            if len(output) < 65536:
                output.extend(chunk)
            if not chunk and self.child.poll() is not None:
                break
        if self.record:
            self.record.event("drained" if self.child.returncode is not None else "incomplete", self.child)
        return output


@contextmanager
def session(cwd, env, *argv, record=None):
    """Own both PTY ends and the child until the caller has checked its exit."""
    master, slave = os.openpty()
    child = None
    try:
        os.set_blocking(master, False)
        termios.tcsetwinsize(slave, (70, 240))
        child = subprocess.Popen([sys.executable, "-IBS", "-c", LOGIN, str(slave), *argv],
                                 pass_fds=(slave,), cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                                 stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        if record:
            record.event("spawned", child)
        term = Terminal(master, child, record)
        try:
            yield term
        except BaseException:
            # Interrupt first so the dashboard can retire its isolated Git jobs.
            if child.poll() is None:
                with suppress(OSError):
                    if record:
                        record.event("interrupt", child)
                    os.write(master, b"\x03")
                with suppress(OSError):
                    term.drain()
            raise
    except termios.error:
        raise ValueError("could not inspect or configure terminal") from None
    finally:
        try:
            os.close(master)
        finally:
            try:
                os.close(slave)
            finally:
                if child is not None:
                    reap(child, record)


@contextmanager
def terminal(cwd, env, *argv, record=None):
    with session(cwd, env, *argv, record=record) as term:
        yield term
        term.write(b"q")
        goodbye = term.drain()
        if record:
            record.event("exit-check", term.child)
        require(term.child.returncode == 0 and b"Thank you for using RepoConductor." in goodbye
                and term.ready(True), "unclean terminal exit")


def script(path, body):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("x", encoding="utf-8") as file:
        file.write("#!/bin/sh\nset -eu\n" + body + "\n")
    path.chmod(0o755)


class Fixture:
    def __init__(self, box, prefix):
        self.box, self.prefix = box, prefix
        self.core = prefix / "libexec/git-core"
        self.app = prefix / "bin/repoconductor"
        self.home = box / "home"
        self.tools = box / "host/bin"
        for folder in (self.home, self.tools, box / "empty"):
            folder.mkdir(parents=True)
        (self.tools / "repoconductor").symlink_to(self.app)
        decoy = 'echo "$0" >> "$BOX/decoy"; exit 91'
        for name in ("git git-submodule git-upload-pack git-receive-pack git-remote-https "
                     "ssh sed uname basename cat rm rmdir tr expr").split():
            script(self.tools / name, decoy)
        script(box / "host/libexec/git-core/git", decoy)
        (self.home / ".gitconfig").write_text("[user]\n name=Fixture\n email=probe@example.invalid\n")
        self.env = dict(HOME=str(self.home), XDG_CONFIG_HOME=str(self.home / ".config"),
                        TMPDIR=str(box), BOX=str(box), TERM="xterm", PATH=str(self.tools),
                        LC_ALL="C.UTF-8" if sys.platform == "linux" else "en_US.UTF-8",
                        GIT_CEILING_DIRECTORIES=str(box.parent), GIT_CONFIG_NOSYSTEM="1",
                        GIT_CONFIG_SYSTEM=str(box / "system settings"), GIT_ATTR_NOSYSTEM="1",
                        GIT_TERMINAL_PROMPT="0", GIT_ALLOW_PROTOCOL="file",
                        SSH_AUTH_SOCK=str(box / "unused"))

    def git(self, cwd, *args):
        return run(cwd, self.env, self.core / "git", *args)[0].rstrip(b"\n")

    def commit(self, repo, text):
        (repo / "tracked").write_text(text)
        self.git(repo, "add", ".")
        self.git(repo, "commit", "-qm", text)
        return self.git(repo, "rev-parse", "HEAD")

    def check_host(self):
        require(not (self.box / "decoy").exists(), "unexpected host program")

    @contextmanager
    def dashboard(self, scan, *, direct=False, **settings):
        entry = self.app if direct else "repoconductor"
        argv = (entry, "--path", scan, "--no-recurse", "--debug")
        started = time.monotonic_ns()
        record = SessionRecord() if _history.get() is not None else None
        try:
            with terminal(self.box, self.env | settings, *argv, record=record) as term:
                yield term
        finally:
            if record and record.events:
                observation(started, argv, record.events[-1]["exit"], record.output, b"", terminal=True)
        self.check_host()


def command_line(f, version):
    require("GIT_EXEC_PATH" not in f.env, "injected helper path")
    require(f.git(f.box, "--exec-path") == os.fsencode(f.core), "wrong Git exec path")
    for entry in (f.app, "repoconductor"):
        require(run(f.box, f.env, entry, "--version") == (f"repoconductor {version}\n".encode(), b""),
                "unexpected version output")
        help_text, errors = run(f.box, f.env, entry, "--help")
        require(not errors and f"RepoConductor {version} - multi-repo dashboard".encode() in help_text
                and b"--no-recurse" in help_text, "unexpected help output")
    f.check_host()


def integrations(f, term, repo):
    log = f.box / "user"
    for name in ("lazygit", "manual-proof"):
        script(f.tools / name, ('test -t 0 && test -t 1 || exit 92\n' if name == "lazygit" else "") +
               'test -z "${GIT_EXEC_PATH+x}${GIT_SSH_COMMAND+x}${GIT_SSH+x}${SSH_ASKPASS_REQUIRE+x}"\n'
               'printf "%s\\n" ' + name + ' "$PWD" "$PATH" >> "$BOX/user"\necho journal-witness')
    term.action(b"l")
    term.action(b"m", b"Command:")
    summary = term.step(b"manual-proof\r")
    journal = term.step(b"j")
    require(b"journal-witness" not in summary and b"journal-witness" in journal
            and b"manual-proof" in journal, "missing Manual Journal result")
    expected = [str(repo), str(f.tools)]
    require(log.read_text().splitlines() == ["lazygit", *expected, "manual-proof", *expected],
            "user integration directory or environment changed")


# A nested Git can prepend the same private directory more than once.
# Require that exact prefix followed by the dashboard's original PATH.
GIT_CHILD = '''
test ! -t 0 && test ! -t 1 && test ! -t 2 || exit 93
test "$GIT_TERMINAL_PROMPT" = 0 && test "$SSH_ASKPASS_REQUIRE" = never || exit 94
test "$(command -v git)" = "$GIT_EXEC_PATH/git" || exit 98
paths=$PATH
while test "$paths" != "$BOX/host/bin"; do
    case "$paths" in
        "$GIT_EXEC_PATH":*) paths=${paths#*:};;
        *) exit 98;;
    esac
done
'''


def publication(f, term, repo, origin):
    git = f.git
    hook = f.box / "hook"
    script(repo / ".git/hooks/pre-push", GIT_CHILD + 'printf "%s\\n" "$GIT_EXEC_PATH" >> "$BOX/hook"')

    def snapshot():
        return (git(repo, "rev-parse", "HEAD"), git(origin, "rev-parse", "HEAD"),
                git(repo, "ls-files", "--stage"), (repo / "tracked").read_bytes(),
                (repo / "untracked").read_bytes())

    before = snapshot()
    for answer in (b"n", b"y"):
        term.action(b"c", b"Message:")
        preview = term.step(b"probe\r", b"any other key = cancel", question=True)
        require(b"Publish 1 repository, tracked files only?" in preview
                and b"modified      tracked" in preview and b"1 untracked file, not included" in preview,
                "wrong publication preview")
        require(snapshot() == before and not hook.exists(), "publication before consent")
        require(git(repo, "remote", "get-url", "--push", "--all", "origin") == os.fsencode(origin),
                "unexpected push destination")
        result = term.step(answer)
        if answer == b"n":
            require(b"Commit & Push cancelled." in result and b"did not stage, commit or push" in result
                    and snapshot() == before and not hook.exists(), "cancellation changed repository")
    after = snapshot()
    require(b"and pushed to origin/main" in result and after[0] == after[1] != before[0]
            and git(origin, "rev-parse", "HEAD^") == before[0] and after[3:] == before[3:]
            and git(origin, "show", "HEAD:tracked") == b"modified"
            and git(repo, "status", "--porcelain") == b"?? untracked"
            and git(origin, "ls-tree", "--name-only", "HEAD") == b"tracked", "wrong publication readback")
    require(hook.read_text().splitlines() == [str(f.core)], "wrong Git hook environment")
    return dict(local_before=before[0].decode(), remote_before=before[1].decode(),
                local_after=after[0].decode(), remote_after=after[1].decode(),
                cancelled_snapshot=hashlib.sha256(b"\0".join(before)).hexdigest())


def local(f, version):
    git, scan, origin = f.git, f.home / "scan", f.box / "origin.git"
    repo, ignored = scan / "project:active", scan / "ignored"
    scan.mkdir()
    git(f.box, "init", "-q", "--bare", "-b", "main", origin)
    git(f.box, "init", "-q", "-b", "main", repo)
    for template in ("description", "info/exclude"):
        require((repo / ".git" / template).read_bytes() ==
                (f.prefix / "share/git-core/templates" / template).read_bytes(), "wrong Git templates")
    base = f.commit(repo, "old")
    git(repo, "remote", "add", "origin", origin)
    git(repo, "push", "-qu", "origin", "main")
    git(f.box, "clone", "-q", origin, ignored)
    git(ignored, "switch", "-q", "-c", "witness")
    witness = f.commit(ignored, "other")
    git(ignored, "push", "-qu", "origin", "witness")
    (repo / "tracked").write_text("modified")
    (repo / "untracked").write_text("private")
    config = f.home / ".config/repoconductor"
    config.mkdir(parents=True)
    tags = config / "tags.shi"
    tags.write_bytes(b"ignored/legacy\n")
    with f.dashboard(scan, direct=True, PATH=str(f.box / "empty")) as term:
        screen = term.step()
        require(f"[RepoConductor] (v{version})".encode() in screen
                and re.search(rb"1 ignored +witness +ok ", screen)
                and re.search(rb"2 project:active +main +changed +2 ", screen), "wrong initial scan")
        term.step(b"f", b"(D)irty")
        dirty = term.step(b"d")
        require(b"2 project:active" in dirty and b"1 ignored" not in dirty, "unstable dirty filter")

    (config / "config.toml").write_text('[discovery]\nignored_paths = ["~/scan/ignored"]\n')
    Path(f.env["GIT_CONFIG_SYSTEM"]).write_text("[core]\n sshCommand=ssh -tt\n")

    def fetched():
        return git(repo, "for-each-ref", "--format=%(objectname)", "refs/remotes/origin/witness")

    with f.dashboard(scan, GIT_CONFIG_NOSYSTEM="0") as term:
        screen = term.step()
        require(b"1 project:active" in screen and b"ignored" not in screen, "ignored path was scanned")
        term.action(b"f")
        details = term.step(b"d")
        require(b"Fetch | err" in details and b"SSH command requests interactive input" in details
                and b"0 ahead, 0 behind, 2 changed" in details and not fetched(), "prompt was not refused")
    with f.dashboard(scan) as term:
        term.step()
        term.action(b"f")
        details = term.step(b"d")
        require(b"| Fetch" in details and b"Fetch | err" not in details and fetched() == witness != base
                and git(repo, "rev-parse", "HEAD") == base, "local fetch did not transfer new ref")
        term.step(b"d")
        effects = publication(f, term, repo, origin)
        integrations(f, term, repo)
    require(tags.read_bytes() == b"ignored/legacy\n" and git(ignored, "rev-parse", "HEAD") == witness
            and git(ignored, "rev-parse", "origin/main") == base, "excluded repository or tags changed")
    return dict(fetch_before=base.decode(), fetch_after=witness.decode(), **effects)


def recorder(path, label):
    # Never execute any part of the command provided by the caller.
    script(path, GIT_CHILD + '''
test "$GIT_EXEC_PATH/git" = "$PRIVATE_GIT" || exit 98
test "$SSH_AUTH_SOCK" = "$BOX/unused" && test -z "${GIT_SSH+x}" || exit 95
printf '%s|%s|%s|%s\\n' ''' + label + ''' "${GIT_SSH_COMMAND-absent}" "$GIT_EXEC_PATH" "$*" >> "$BOX/routes"
if test "$1" = -oBatchMode=yes; then shift; fi
if test "$1" = -o && test "$2" = SendEnv=GIT_PROTOCOL; then shift 2; fi
test "$#" = 2 && test "$1" = fixture.invalid || exit 96
case "$2" in
    "git-upload-pack '/parent'") exec "$PRIVATE_GIT" upload-pack "$BOX/parent";;
    "git-upload-pack '/library'") exec "$PRIVATE_GIT" upload-pack "$BOX/library";;
esac
exit 96''')


def pull(f, mixed):
    git, repo = f.git, f.box / "copy"
    parent, lib, sub = f.box / "parent", f.box / "library", repo / "sub"
    private, custom = f.prefix / "libexec/ssh/ssh", f.box / "user's command/ssh"
    recorder(custom, "custom")
    git(f.box, "init", "-q", "-b", "main", parent)
    f.commit(parent, "old")
    if mixed:
        git(f.box, "init", "-q", "-b", "main", lib)
        old_sub = f.commit(lib, "previous")
        git(parent, "submodule", "add", "-q", lib, "sub")
        f.commit(parent, "linked")
    git(f.box, "clone", "-q", "--recurse-submodules", parent, repo)
    old = git(repo, "rev-parse", "HEAD")
    if mixed:
        git(sub, "remote", "set-url", "origin", "ssh://fixture.invalid/library")
        git(sub, "config", "core.sshCommand", shlex.quote(str(custom)))
        git(repo, "config", "submodule.recurse", "true")
        new_sub = f.commit(lib, "updated")
        git(parent / "sub", "pull", "--ff-only")
    git(repo, "remote", "set-url", "origin", "ssh://fixture.invalid/parent")
    new = f.commit(parent, "new")
    routes = f.box / "routes"
    with f.dashboard(repo, GIT_ALLOW_PROTOCOL="file:ssh", PRIVATE_GIT=str(f.core / "git")) as term:
        require(b"main" in term.step() and not routes.exists(), "unexpected initial transport")
        result = term.action(b"p")
        require(b"| Pull" in result and b"Pull | err" not in result and git(repo, "rev-parse", "HEAD") == new != old
                and (repo / "tracked").read_text() == "new", "Pull did not advance parent")
        if mixed:
            require(git(sub, "rev-parse", "HEAD") == new_sub != old_sub
                    and (sub / "tracked").read_text() == "updated", "Pull did not advance submodule")
    seen = [line.split("|", 3) for line in routes.read_text(encoding="utf-8").splitlines()]
    require(len(seen) == (2 if mixed else 1) and all(len(row) == 4 and row[2] == str(f.core) for row in seen),
            "wrong SSH call count or helper directory")
    if mixed:
        require({(row[0], row[1], row[3].split("/")[-1]) for row in seen}
                == {("bundled", "absent", "parent'"), ("custom", "absent", "library'")},
                "wrong recursive SSH selection")
    else:
        require(seen[0][0] == "bundled" and shlex.split(seen[0][1]) == [str(private), "-oBatchMode=yes"]
                and seen[0][3].startswith("-oBatchMode=yes "), "wrong default SSH command")
    return len(seen)


def inventory_controls(f):
    # Replace Git last, after all real Git checks. Success means this exact
    # first inventory reached our private recorder. Refusal must precede it.
    git = f.core / "git"
    git.unlink()
    script(git, 'echo "$*" >> "$BOX/inventory"\necho inventory-witness >&2\nexit 97')
    calls = f.box / "inventory"
    link = f.tools / "repoconductor"
    repo = f.home / "repo:ok"
    (repo / ".git").mkdir(parents=True)
    counts = {"private_inventories": 0, "runtime_refusals": 0}

    def check(reason=None, **settings):
        with f.dashboard(repo, **settings) as term:
            overview = term.step()
            details = term.step(b"d")
            require(b"Status | err" in details and (reason or b"inventory-witness") in details,
                    "wrong first inventory diagnostic")
            prefix = link.resolve(strict=True).parents[1]
            require(os.fsencode(prefix) not in overview + details and b"private-value" not in overview + details,
                    "inventory diagnostic exposed a private value")
        if reason:
            require(not calls.exists(), "Git started despite runtime refusal")
            counts["runtime_refusals"] += 1
        else:
            require(calls.read_bytes() == b"rev-parse --local-env-vars\n", "wrong first inventory")
            calls.unlink()
            counts["private_inventories"] += 1

    check()
    for value in ("", str(f.core)):
        check(GIT_EXEC_PATH=value)
    for value in ("private-value", str(f.core) + "/", str(f.core) + "/."):
        check(b"unset GIT_EXEC_PATH", GIT_EXEC_PATH=value)
    missing = b"Reinstall the complete archive"
    helper = f.core / "git-remote-https"
    saved = helper.rename(f.box / "saved")
    check(missing)
    helper.symlink_to(f.tools / helper.name)
    check(missing)
    helper.unlink()
    saved.rename(helper)
    helper.chmod(0o644)
    check(missing)
    helper.chmod(0o755)
    template = f.prefix / "share/git-core/templates/info/exclude"
    saved = template.rename(f.box / "saved")
    check(missing)
    saved.rename(template)
    link.unlink()
    link.symlink_to(f.prefix.rename(f.box / "bad:prefix") / "bin/repoconductor")
    check(b"Move the complete installation")
    return counts


def exercise(tree: Path, workspace: Path, version: str) -> dict:
    """Use a fresh, private empty workspace outside the verified archive."""
    require(not workspace.is_symlink() and not any(workspace.iterdir()), "need an empty workspace")
    tree, workspace = tree.resolve(strict=True), workspace.resolve(strict=True)
    require(not workspace.is_relative_to(tree) and not tree.is_relative_to(workspace), "overlapping roots")
    require(isinstance(version, str) and re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+", version),
            "expected a three-part version")

    with tempfile.TemporaryDirectory(dir=workspace) as path:
        root = Path(path)
        prefix = shutil.copytree(tree, root / "user's 75% 雪 installation")
        f = Fixture(root / "file", prefix)
        command_line(f, version)
        observations = local(f, version)
    with tempfile.TemporaryDirectory(dir=workspace) as path:
        root = Path(path)
        prefix = shutil.copytree(tree, root / "user's 75% 雪 installation")
        private = prefix / "libexec/ssh/ssh"
        private.unlink()
        recorder(private, "bundled")
        plain = pull(Fixture(root / "plain", prefix), False)
        mixed = pull(Fixture(root / "mixed", prefix), True)
        counts = inventory_controls(Fixture(root / "inventory", prefix))

    return {"readback": observations, "entry_points": 2, "status_and_filter": True, "excluded_and_tags_unchanged": True,
            "prompt_refused": True, "file_fetch": True, "cancel_unchanged": True, "file_push_readback": True,
            "manual_journal": True, "lazygit": True, "plain_ssh_recordings": plain,
            "mixed_ssh_recordings": mixed, **counts}
