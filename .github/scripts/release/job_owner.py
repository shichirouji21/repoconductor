"""Private, one-shot native worker lifetimes. No capability to transfer files.

The parent retains its own claim, exact wait result and numeric observations.
The adapter receives only a reference to the parent's live generation. An
on-disk record cannot substitute for the direct parent's completion checks.
"""

import hashlib
import os
import signal
import stat
import subprocess
import sys
import threading
import time
from pathlib import Path

import archives
import identity
import process_table
from gmp import need


RESERVE = 12.0
LIMIT = 2400
ACTIONS = ("package", "verify", "substitute", "relink")
TICKET = "RC_NATIVE_GENERATION"


def _digest(data):
    return hashlib.sha256(data).hexdigest()


def _identity(path, directory=False):
    st = path.lstat()
    need(path.resolve(strict=True) == path and st.st_uid == os.getuid() and
         (stat.S_ISDIR(st.st_mode) and stat.S_IMODE(st.st_mode) == 0o700 if directory
          else stat.S_ISREG(st.st_mode) and st.st_nlink == 1), "changed native ownership")
    return [st.st_dev, st.st_ino, st.st_uid, st.st_mode]


def _write(path, value):
    body = identity.encode(value)
    with path.open("xb") as file:
        file.write(body)
        file.flush()
        os.fsync(file.fileno())
    return _identity(path), _digest(body)


def _check(path, binding):
    need(_identity(path) == binding[0] and archives.digest(path) == binding[1],
         "changed native generation record")


def _control(argv):
    # No raw invocation, process listing or private paths enter the transfer.
    tools = {str(f): archives.digest(f) for arg in argv if
             (f := Path(arg)).is_absolute() and f.suffix in (".sh", ".py") and f.is_file()}
    return _digest(identity.encode(dict(command=list(map(str, argv)), tools=tools,
        interpreter=archives.digest(Path(sys.executable).resolve()),
        owner=archives.digest(Path(__file__).resolve()))))


def _path(root, role, suffix):
    need(role in ACTIONS, "unknown native action")
    return root / (".native-" + role + "-" + suffix + ".json")


class Lease:
    """The adapter cannot grant itself an extension or close its owner's claim."""

    def __init__(self, root, role, argv):
        self.root = root
        self.role = role
        self.path = _path(root, role, "start")
        self.binding = _identity(self.path), archives.digest(self.path)
        self.claim = identity.decode(self.path.read_bytes())
        identity._fields(self.claim, ("role","root","owner","generation","start","deadline",
                                     "scope","control"), "native generation")
        for key in ("generation", "scope", "control"):
            identity._hex(self.claim[key])
        self.deadline = self.claim["deadline"] / 1e9
        need(os.environ.pop(TICKET, None) == self.binding[1] and self.claim["role"] == role
             and self.claim["control"] == _control(argv)
             and 0 < self.claim["deadline"] - self.claim["start"] <= LIMIT * 10**9,
             "wrong native worker generation")
        self.check()

    def check(self):
        _check(self.path, self.binding)
        need(self.claim["root"] == _identity(self.root, True) and os.getppid() == self.claim["owner"]
             and self.claim["start"] <= time.monotonic_ns() < self.claim["deadline"] - int(RESERVE * 1e9)
             and not os.path.lexists(_path(self.root, self.role, "stop")), "inactive native owner")

    def complete(self):
        self.check()
        _write(_path(self.root, self.role, "ack"), dict(start=self.binding[1], pid=os.getpid()))


def _wait(child):
    """Treat loss of the exclusive wait as an error, even with Popen.returncode unset."""
    got, status = os.waitpid(child.pid, os.WNOHANG)
    if got == 0:
        need(status == 0, "ambiguous worker status")
        return None
    need(got == child.pid and 0 <= status <= 65535
         and (os.WIFEXITED(status) or os.WIFSIGNALED(status)), "ambiguous worker status")
    child.returncode = os.waitstatus_to_exitcode(status)
    return child.returncode


class Observation:
    """Run one read at a time. An expired reader cannot authorize an effect."""

    def __init__(self, operation, deadline):
        self.deadline = deadline
        self.done = threading.Event()
        self.error = None

        def observe():
            try:
                self.result = operation(deadline)
            except BaseException as exc:
                self.error = exc
            finally:
                self.end = time.monotonic()
                self.done.set()

        threading.Thread(target=observe, daemon=True).start()

    def read(self):
        need(self.done.is_set() and self.end < self.deadline, "missing or late numeric observation")
        if self.error is not None:
            raise self.error
        return self.result


def _bounded(operation, deadline):
    task = Observation(operation, deadline)
    task.done.wait(max(0, deadline - time.monotonic()))
    return task.read()


class Owner:
    """Hold an exclusive generation across spawn, direct wait, drainage and readback."""

    def __init__(self, root, scope, deadline, lease=None):
        self.root = root
        self.owner = os.getpid()
        self.identity = _identity(root, True)
        identity._hex(scope)
        self.scope = scope
        self.deadline = deadline
        self.lease = lease
        self.failed = False
        self.pending = None
        self.receipts = {}
        self.completed = set()
        self.interrupted = None

    def check(self):
        try:
            self._check()
        except BaseException:
            self.failed = True
            raise

    def _check(self):
        need(not self.failed and self.interrupted is None and self.pending is None and self.owner == os.getpid()
             and self.identity == _identity(self.root, True) and time.monotonic() < self.deadline - RESERVE,
             "native worker unresolved or deadline reached")
        if self.lease is not None:
            self.lease.check()
        for path, digest in self.receipts.items():
            _check(path, digest)

    def idle(self):
        """A fresh capability and family check before a filesystem handoff."""
        self.check()
        try:
            monitor = process_table.Monitor()
            need(_bounded(monitor.preflight, min(self.deadline - RESERVE, time.monotonic() + 2)) is True,
                 "uncertain workspace handoff")
            self.check()
        except BaseException:
            self.failed = True
            raise

    def require(self, roles):
        self.check()
        if self.completed != set(roles):
            self.failed = True
            raise ValueError("incomplete native operations")

    def _save(self, role, kind, value):
        path = _path(self.root, role, kind)
        binding = _write(path, value)
        self.receipts[path] = binding
        return binding[1]

    def _validate_claim(self, role, argv, control):
        need(self.interrupted is None and self.owner == os.getpid() and self.pending == role
             and self.identity == _identity(self.root, True)
             and _control(argv) == control and not os.path.lexists(_path(self.root, role, "stop")),
             "lost native claim")
        for path, digest in self.receipts.items():
            _check(path, digest)

    def _stop(self, role, pid, error):
        self.failed = True
        try:
            self._save(role, "stop", dict(reason=type(error).__name__, pid=pid))
        except BaseException:
            # A failed record cannot discharge the in-memory wait obligation.
            pass

    def _wait_and_observe(self, role, child, monitor, birth):
        # The reader is independently bounded. Its failure stops new work
        # immediately and must not suppress the direct wait.
        error = task = None
        next_read = time.monotonic()
        try:
            need(monitor.register(child.pid, birth) is True, "worker enrollment failed")
        except BaseException as exc:
            error = exc
            self._stop(role, child.pid, exc)
        while time.monotonic() < self.deadline:
            try:
                code = _wait(child)
            except InterruptedError as exc:
                if error is None:
                    error = exc
                    self._stop(role, child.pid, exc)
                continue
            except BaseException as exc:
                self._stop(role, child.pid, exc)
                raise
            if code is not None:
                break
            try:
                if error is None:
                    need(self.interrupted is None, "native owner interrupted")
                    if self.lease is not None:
                        self.lease.check()
                    need(time.monotonic() < self.deadline - RESERVE, "native work deadline")
                now = time.monotonic()
                if task is not None:
                    if task.done.is_set():
                        finished, task = task, None
                        present = finished.read()
                        if present is not True:
                            code = _wait(child)
                            need(present is False and code is not None, "lost native worker")
                            break
                    else:
                        need(now < task.deadline, "late numeric observer")
                if task is None and now >= next_read:
                    task = Observation(monitor.poll, min(self.deadline, now + 2))
                    next_read = now + 0.35
            except BaseException as exc:
                if error is None:
                    error = exc
                    self._stop(role, child.pid, exc)
            time.sleep(min(0.02, max(0, self.deadline - time.monotonic())))
        else:
            raise TimeoutError("unresolved native worker")
        try:
            if task is not None:
                task.done.wait(max(0, task.deadline - time.monotonic()))
                need(type(task.read()) is bool, "partial worker observation")
            need(_bounded(monitor.drained, min(self.deadline, time.monotonic()+4)) is True
                 and time.monotonic() < self.deadline,
                 "native family not drained")
        finally:
            if error is not None:
                raise error
        return code

    def run(self, role, argv, cwd, out, env):
        self.check()
        need(signal.getsignal(signal.SIGCHLD) == signal.SIG_DFL and TICKET not in env,
             "exclusive native wait required")
        self.pending = role
        previous = {}

        def mark(number, frame):
            self.interrupted = number

        try:
            for number in (signal.SIGTERM, signal.SIGINT, signal.SIGHUP):
                previous[number] = signal.signal(number, mark)
            return self._run(role, argv, cwd, out, env)
        except BaseException:
            self.failed = True
            raise
        finally:
            for number, old in previous.items():
                signal.signal(number, old)

    def _run(self, role, argv, cwd, out, env):
        adapter = role in ("package", "verify")
        control = _control(argv)
        for suffix in ("start", "ack", "stop", "failed", "done"):
            need(not os.path.lexists(_path(self.root, role, suffix)), "occupied native claim")
        claim = dict(role=role, owner=self.owner, root=self.identity, generation=os.urandom(32).hex(),
                     scope=self.scope, start=time.monotonic_ns(), deadline=int(self.deadline * 1e9),
                     control=control)
        need(0 < claim["deadline"] - claim["start"] <= LIMIT * 10**9, "invalid native budget")
        start = self._save(role, "start", claim)
        monitor = process_table.Monitor()
        need(_bounded(monitor.preflight, min(self.deadline - RESERVE, time.monotonic() + 2)) is True,
             "native numeric observation unavailable")
        self._validate_claim(role, argv, control)
        if self.lease is not None:
            self.lease.check()
        with out.open("xb") as log:
            need(time.monotonic() < self.deadline - RESERVE, "native launch deadline")
            birth = time.time_ns()
            child = subprocess.Popen(argv, cwd=cwd, stdin=subprocess.DEVNULL, stdout=log,
                                     stderr=subprocess.STDOUT, close_fds=True, start_new_session=True,
                                     env=env | ({TICKET:start} if adapter else {}))
            try:
                code = self._wait_and_observe(role, child, monitor, birth)
            except BaseException:
                self.failed = True
                if child.returncode is not None:
                    self._save(role, "failed", dict(start=start, pid=child.pid, exit=child.returncode,
                                                   observations=monitor.evidence()))
                raise
        self._validate_claim(role, argv, control)
        receipt = dict(exit=code, sha256=archives.digest(out))
        receipt_path = out.with_suffix(".log.json")
        self.receipts[receipt_path] = _write(receipt_path, receipt)
        if code:
            raise subprocess.CalledProcessError(code, argv)
        if adapter:
            ack = _path(self.root, role, "ack")
            expected = _digest(identity.encode(dict(start=start, pid=child.pid)))
            self.receipts[ack] = _identity(ack), expected
            _check(ack, self.receipts[ack])
        finish = self._save(role, "done", dict(start=start, pid=child.pid, exit=code, log=receipt,
                                               observations=monitor.evidence(), end=time.monotonic_ns()))
        self.completed.add(role)
        self.pending = None
        self.check()
        return dict(owner=start, completion=finish, pid=child.pid)
