"""Private numeric observations for a single hosted adapter or kit invocation.

The caller is the exclusive child owner. It must reserve a cleanup interval,
bound the observer lane independently, and obtain its own direct wait before
calling drained(). No observation grants authority to signal or remove.
"""

from copy import deepcopy
from datetime import datetime, timezone
import math
import os
import re
import selectors
import subprocess
import sys
import time
from typing import NamedTuple


_SECOND = 1_000_000_000
_LIMIT = 16 << 20
_COMMANDS = {
    "darwin": ["/bin/ps", "-axo", "pid=,ppid=,pgid=,uid=,ruid=,lstart=,state="],
    "linux": ["/bin/ps", "-e", "-o", "pid=,ppid=,pgid=,euid=,ruid=,sid=,lstart=,state="],
}
_DAYS = "Mon Tue Wed Thu Fri Sat Sun".split()
_MONTHS = "Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec".split()


def _need(condition, reason):
    if not condition:
        raise ValueError(reason)


class _Process(NamedTuple):
    pid: int
    parent: int
    group: int
    uid: int
    real: int
    born: int
    session: int | None
    state: int


def _owner():
    return (os.getpid(), os.getppid(), os.getpgrp(), os.geteuid(), os.getuid(), os.getsid(0))


def _remaining(deadline):
    _need(type(deadline) in (float, int) and math.isfinite(deadline), "invalid observation deadline")
    remaining = deadline - time.monotonic()
    _need(remaining > 0, "expired observation deadline")
    return remaining


def _wait(reader, deadline):
    """Only an actual wait may retire the reader, even if its pipes closed."""
    while True:
        _remaining(deadline)
        pid, status = os.waitpid(reader.pid, os.WNOHANG)
        if pid:
            _need(pid == reader.pid and (os.WIFEXITED(status) or os.WIFSIGNALED(status)),
                  "ambiguous process reader wait")
            reader.returncode = os.waitstatus_to_exitcode(status)
            return reader.returncode
        time.sleep(min(0.005, _remaining(deadline)))


def _read(deadline, audit):
    # Avoid a shell, ps defaults, command text and environment fields.
    _need(sys.platform in _COMMANDS, "unsupported numeric process table")
    stop = min(deadline, time.monotonic() + 1.0)
    _need(_remaining(stop) > 0.05, "insufficient reader budget")
    reader = subprocess.Popen(_COMMANDS[sys.platform], stdin=subprocess.DEVNULL,
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE, close_fds=True,
                              env={"PATH": "/usr/bin:/bin", "LC_ALL": "C", "TZ": "UTC0"})
    audit["pid"] = reader.pid
    output = bytearray()
    try:
        # A direct uncollected child still reserves its number.
        audit["session"] = os.getsid(reader.pid)
        audit["group"] = os.getpgid(reader.pid)
        with selectors.DefaultSelector() as streams:
            for f in (reader.stdout, reader.stderr):
                os.set_blocking(f.fileno(), False)
                streams.register(f, selectors.EVENT_READ)
            while streams.get_map():
                for key, _ in streams.select(_remaining(stop - 0.05)):
                    raw = os.read(key.fd, 65536)
                    if not raw:
                        streams.unregister(key.fileobj)
                        continue
                    _need(key.fileobj is reader.stdout, "numeric reader emitted diagnostics")
                    output.extend(raw)
                    _need(len(output) <= _LIMIT, "excessive process table")
    finally:
        reader.stdout.close()
        reader.stderr.close()
        audit["exit"] = _wait(reader, stop)
    _need(audit["exit"] == 0, "failed numeric process reader")
    return bytes(output)


def _integer(token):
    _need(token.isascii() and token.isdecimal() and len(token) <= 10, "invalid process number")
    return int(token)


def _parse(raw, platform):
    """Strict C-locale UTC rows. Keep a numeric state code, never free text."""
    _need(platform in _COMMANDS and type(raw) is bytes and 0 < len(raw) <= _LIMIT
          and raw.endswith(b"\n"), "incomplete process table")
    linux = platform == "linux"
    result = {}
    try:
        for line in raw[:-1].decode("ascii").split("\n"):
            fields = line.split()
            _need(len(fields) == (12 if linux else 11), "incomplete numeric process row")
            pid, parent, group, uid, real = map(_integer, fields[:5])
            session = _integer(fields[5]) if linux else None
            weekday, month, day, clock, year, state = fields[-6:]
            _need(re.fullmatch(r"\d{2}:\d{2}:\d{2}", clock)
                  and re.fullmatch(r"[SRDITtZUXxWPKOL][a-zA-Z0-9+<>-]{0,15}", state),
                  "unrecognized process time or state")
            stamp = datetime(_integer(year), _MONTHS.index(month) + 1, _integer(day),
                             *map(int, clock.split(":")), tzinfo=timezone.utc)
            _need(weekday == _DAYS[stamp.weekday()] and pid not in result, "invalid or repeated process row")
            result[pid] = _Process(pid, parent, group, uid, real, int(stamp.timestamp()), session, ord(state[0]))
    except (ValueError, OverflowError):
        raise ValueError("malformed numeric process table") from None
    return result


def _sessions(table, uid):
    # Darwin's ps "sess" is not a session ID. Query our numeric candidates
    # separately. ESRCH can race a short child; retain that fact for drainage.
    for pid, row in table.items():
        if not pid or uid not in (row.real, row.uid):
            continue
        try:
            table[pid] = row._replace(session=os.getsid(pid))
        except ProcessLookupError:
            pass


class Monitor:
    """An observation state machine. Calls must be serialized by the owner."""

    def __init__(self):
        self.owner = _owner()
        self.registered = None
        self.failed = self.finished = False
        self.samples, self.errors = [], []
        self.processes, self.groups, self.sessions = {}, set(), set()
        self.started = None
        self.missing = set()

    def _fail(self, reason):
        self.failed = True
        self.errors.append(reason)
        raise ValueError(reason)

    def preflight(self, deadline):
        if self.samples or self.registered or self.failed or self.finished:
            self._fail("repeated process preflight")
        return self._sample("preflight", deadline)

    def register(self, pid, born_ns):
        if (self.failed or self.finished or self.registered or len(self.samples) != 1
                or type(pid) is not int or pid <= 1 or pid in self.owner[:3]
                or type(born_ns) is not int or not self.samples[0]["end_ns"] <= born_ns <= time.time_ns()):
            self._fail("wrong process enrollment")
        self.registered, self.started = pid, born_ns
        self.groups.add(pid)
        self.sessions.add(pid)
        return True

    def poll(self, deadline):
        """False denotes a missing leader. The owner must resolve that race by wait."""
        if not self.registered or self.finished:
            self._fail("observation without active enrollment")
        return self._sample("poll", deadline)

    def drained(self, deadline):
        if not self.registered or self.finished:
            self._fail("wrong drainage phase")
        self.finished = True
        for _ in range(2):
            self._sample("post", deadline)
        if self.failed:
            self._fail("previous observation failed")
        return True

    def evidence(self):
        return deepcopy(dict(owner=self.owner, pid=self.registered, started=self.started,
                             failed=self.failed, errors=self.errors, samples=self.samples))

    def _sample(self, phase, deadline):
        entry = dict(phase=phase, start_ns=time.time_ns(), reader={}, family=[])
        try:
            _remaining(deadline)
            _need(_owner() == self.owner and self.owner[3] == self.owner[4], "changed observer identity")
            if self.samples:
                _need(self.samples[-1]["end_ns"] <= entry["start_ns"], "overlapping process samples")
            raw = _read(deadline, entry["reader"])
            table = _parse(raw, sys.platform)
            owner, _, group, uid, real, session = self.owner
            sampler = entry["reader"]
            _need(owner in table and sampler["pid"] in table and sampler["pid"] != owner,
                  "missing observer or reader")
            process = table[owner]
            reader = table.pop(sampler["pid"])
            if sys.platform == "darwin":
                _sessions(table, uid)
                process = table[owner]
                reader = reader._replace(session=sampler["session"])
            entry.update(subject=process, sampler=reader)
            _need(process[:5] + (process.session,) == self.owner and _owner() == self.owner
                  and 0 < process.born*_SECOND <= entry["start_ns"]
                  and process.state not in (88, 90), "wrong observer row")
            _need(reader.parent == owner and reader.group == group == sampler["group"]
                  and reader.session == session == sampler["session"] and reader.real == real
                  and (reader.uid == uid or sys.platform == "darwin" and reader.uid == 0)
                  and reader.state not in (88, 90) and sampler["exit"] == 0
                  and entry["start_ns"] < (reader.born+1)*_SECOND
                  and reader.born*_SECOND <= time.time_ns(), "wrong numeric reader identity")
            _need(not self.samples or self.samples[0]["subject"][:7] == process[:7],
                  "changed observer lifetime")
            present = self._family(table, entry)
            _remaining(deadline)
            _need(time.time_ns() >= entry["start_ns"], "process clock moved backwards")
            return present
        except Exception as error:
            reason = str(error) if type(error) is ValueError else type(error).__name__
            entry["error"] = reason
            self._fail(reason)
        except BaseException as error:
            self.failed = True
            entry["error"] = type(error).__name__
            self.errors.append(entry["error"])
            raise
        finally:
            entry["end_ns"] = time.time_ns()
            self.samples.append(entry)

    def _family(self, table, entry):
        pid = self.registered
        members = set(self.processes)
        if pid is not None:
            members.add(pid)
        while True:
            linked = {p for p, r in table.items() if r.parent == self.owner[0] or r.parent in members
                      or r.group in self.groups or r.session in self.sessions}
            if linked <= members:
                break
            members.update(linked)
        scoped = [r for p, r in table.items() if p in members]
        entry["family"] = scoped
        if entry["phase"] != "poll":
            _need(not scoped, "unresolved child, group or session")
            return True
        self.missing.update(members - table.keys())
        for row in scoped:
            _need(row.pid not in self.missing and row.real == self.owner[4]
                  and (row.uid == row.real or sys.platform == "darwin" and row.uid == 0)
                  and row.group > 0 and self.started < (row.born+1)*_SECOND
                  and row.born*_SECOND <= time.time_ns(), "unresolved child lifetime")
            if row.pid == pid:
                _need(row.parent == self.owner[0] and row.group == pid and row.uid == row.real
                      and row.session in (pid, None), "wrong direct worker identity")
            else:
                _need(row.parent in members and row.parent in table and row.parent != row.pid
                      and row.group in members and (row.session is None or row.session in members),
                      "escaped or foreign child")
            previous = self.processes.get(row.pid)
            if previous is not None:
                _need(previous[:6] == row[:6] and row.session in (previous.session, None),
                      "changed child identity")
            self.groups.add(row.group)
            if row.session is None:
                self.missing.add(row.pid)
            else:
                _need(row.session > 0, "missing child session")
                self.sessions.add(row.session)
            self.processes[row.pid] = row
        # A detached session may first appear alongside an already reparented
        # child. Check the newly learned groups against this same sample.
        unaccounted = [r for p, r in table.items() if p not in members and
                       (r.group in self.groups or r.session in self.sessions)]
        if unaccounted:
            entry["family"].extend(unaccounted)
            self._fail("unresolved member of a newly observed session")
        return pid in table and table[pid].session == pid
