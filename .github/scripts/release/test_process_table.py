"""Synthetic numeric rows. Never start ps, a worker, or a terminal."""

import errno
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import process_table as pt


OWNER, READER, JOB, DETACHED = 41, 42, 43, 44
NOW = 100_600_000_000
FIRST = 100_500_000_000


def row(pid, parent, group, session, birth=100, *, uid=501, real=501, state="S"):
    return pt._Process(pid, parent, group, uid, real, birth, session, ord(state))


CONTROL = row(OWNER, 10, 11, 10, 20)
PS = row(READER, OWNER, 11, 10, state="R")
LEADER = row(JOB, OWNER, JOB, JOB)
PTY = row(DETACHED, JOB, DETACHED, DETACHED)
GRANDCHILD = row(45, DETACHED, DETACHED, DETACHED)


def render(rows, platform):
    lines = []
    for r in rows:
        minute, second = divmod(r.born, 60)
        sid = f"{r.session} " if platform == "linux" else ""
        state = chr(r.state) + ("s+" if platform == "darwin" else "")
        lines.append(f"{r.pid:5} {r.parent} {r.group} {r.uid} {r.real} {sid}"
                     f"Thu Jan  1 00:{minute:02}:{second:02} 1970 {state}\n")
    return "".join(lines).encode()


class Observation(unittest.TestCase):
    def setUp(self):
        self.platform = "linux"
        self.samples = []
        self.reader_pid = READER
        self.enterContext(patch.object(pt.sys, "platform", self.platform))
        self.enterContext(patch.object(pt.time, "monotonic", return_value=15))
        self.clock = self.enterContext(patch.object(pt.time, "time_ns", return_value=NOW))
        self.identity = self.enterContext(patch.object(pt, "_owner", return_value=(41, 10, 11, 501, 501, 10)))
        self.reader = self.enterContext(patch.object(pt, "_read", side_effect=self.read))
        self.enterContext(patch.object(pt.os, "getsid", side_effect=self.session))
        self.active = []
        self.disappear = set()

    def read(self, deadline, audit):
        self.assertEqual(deadline, 20)
        value = self.samples.pop(0)
        if isinstance(value, BaseException):
            raise value
        audit.update(pid=self.reader_pid, group=11, session=10, exit=0)
        if isinstance(value, bytes):
            return value
        self.active = value
        return render(value, pt.sys.platform)

    def session(self, pid):
        if pid in self.disappear:
            raise ProcessLookupError(errno.ESRCH, "process disappeared")
        return next(r.session for r in self.active if r.pid == pid)

    def sample(self, *rows):
        reporter = PS._replace(uid=0) if pt.sys.platform == "darwin" else PS
        self.samples.append([CONTROL, reporter, *rows])

    def owner(self):
        monitor = pt.Monitor()
        self.sample()
        self.assertTrue(monitor.preflight(20))
        self.assertTrue(monitor.register(JOB, NOW))
        return monitor

    def test_scoped_family_with_detached_session_and_two_final_censuses(self):
        for system in ("darwin", "linux"):
            with self.subTest(system=system), patch.object(pt.sys, "platform", system):
                monitor = self.owner()
                self.sample(LEADER, PTY, GRANDCHILD, row(81, 5, 6, 6))
                self.assertTrue(monitor.poll(20))
                self.sample(LEADER)
                self.assertTrue(monitor.poll(20))
                self.sample()
                self.sample()
                self.assertTrue(monitor.drained(20))
                evidence = monitor.evidence()
                self.assertEqual(len(evidence["samples"]), 5)
                self.assertEqual(evidence["samples"][1]["family"], [LEADER, PTY, GRANDCHILD])
                self.assertFalse(evidence["failed"])
                evidence["samples"].clear()
                self.assertTrue(monitor.evidence()["samples"])

    def test_unavailable_partial_malformed_or_wrong_reader(self):
        for system in ("darwin", "linux"):
            good = render([CONTROL, PS], system)
            for bad in (PermissionError(), TimeoutError(), b"", None, b"\xff\n",
                        good[:-1], good[:-4] + b"\n", good + good, good + b"arbitrary\n",
                        good.replace(b"Jan", b"Feb"), good.replace(b"Thu", b"Fri"),
                        good.replace(b"501", b"-1"), good.replace(b"1970", b"nan"),
                        [CONTROL], [PS], [CONTROL, PS._replace(parent=10)],
                        [CONTROL, PS._replace(real=0)], [CONTROL, PS._replace(uid=500)],
                        [CONTROL, PS._replace(group=99)], [CONTROL, PS._replace(born=12)],
                        [CONTROL._replace(born=112), PS], [CONTROL._replace(real=0), PS],
                        [CONTROL, PS, LEADER]):
                with self.subTest(system=system, bad=bad), patch.object(pt.sys, "platform", system):
                    self.samples.append(bad)
                    monitor = pt.Monitor()
                    with self.assertRaises(ValueError):
                        monitor.preflight(20)
                    with self.assertRaises(ValueError):
                        monitor.register(JOB, NOW)
                    self.assertTrue(monitor.failed)
                    self.assertNotIn("arbitrary", str(monitor.evidence()))

    def test_enrollment_order_and_deadline(self):
        for deadline in (False, None, float("nan"), float("inf"), -1, 15):
            with self.assertRaises(ValueError):
                pt.Monitor().preflight(deadline)
        self.reader.assert_not_called()
        for pid, born in ((True, NOW), (1, NOW), (OWNER, NOW), (JOB, None), (JOB, False),
                          (JOB, NOW+1), (JOB, FIRST)):
            self.sample()
            monitor = pt.Monitor()
            monitor.preflight(20)
            with self.assertRaises(ValueError):
                monitor.register(pid, born)
        for method in ("poll", "drained"):
            with self.assertRaises(ValueError):
                getattr(pt.Monitor(), method)(20)
        monitor = self.owner()
        with self.assertRaises(ValueError):
            monitor.register(JOB, NOW)

    def test_postwait_or_midflight_reader_failure_stays_failed(self):
        for operation in ("drained", "poll"):
            monitor = self.owner()
            self.samples.append(ChildProcessError())
            with self.assertRaises(ValueError):
                getattr(monitor, operation)(20)
            if operation == "poll":
                self.sample()
                self.sample()
            with self.assertRaises(ValueError):
                monitor.drained(20)
            self.assertTrue(monitor.failed)

    def test_wrong_leader_or_changed_membership(self):
        for changed in (LEADER._replace(uid=0), LEADER._replace(real=0),
                        LEADER._replace(parent=11), LEADER._replace(session=10),
                        LEADER._replace(group=10), LEADER._replace(born=101),
                        LEADER._replace(born=99), PTY._replace(session=JOB),
                        PTY._replace(parent=1), PTY._replace(group=JOB)):
            monitor = self.owner()
            self.sample(LEADER, PTY)
            self.assertTrue(monitor.poll(20))
            self.sample(*([LEADER, changed] if changed.pid == DETACHED else [changed]))
            with self.subTest(changed=changed), self.assertRaises(ValueError):
                monitor.poll(20)

    def test_kernel_and_init_rows_do_not_grant_membership(self):
        kernel = row(0, 0, 0, 0, 10, uid=0, real=0)
        launchd = row(1, 0, 1, 1, 11, uid=0, real=0)
        for system in ("darwin", "linux"):
            with self.subTest(system=system), patch.object(pt.sys, "platform", system):
                monitor = self.owner()
                self.sample(kernel, launchd, LEADER)
                self.assertTrue(monitor.poll(20))
                self.assertEqual(monitor.evidence()["samples"][-1]["family"], [LEADER])

    def test_new_detached_group_and_orphan_in_same_observation(self):
        monitor = self.owner()
        orphan = GRANDCHILD._replace(parent=1)
        self.sample(LEADER, PTY, orphan)
        with self.assertRaisesRegex(ValueError, "newly observed session"):
            monitor.poll(20)
        self.assertIn(orphan, monitor.evidence()["samples"][-1]["family"])

    def test_escaped_descendant_and_reused_pid_block_drainage(self):
        for survivor in (PTY, GRANDCHILD, row(90, 1, DETACHED, DETACHED),
                         row(91, 1, 91, DETACHED), row(92, 1, JOB, JOB),
                         row(93, JOB, 93, 93), row(JOB, 2, 31, 31, 20)):
            monitor = self.owner()
            self.sample(LEADER, PTY, GRANDCHILD)
            self.assertTrue(monitor.poll(20))
            self.sample()
            self.sample(survivor)
            with self.subTest(survivor=survivor), self.assertRaisesRegex(ValueError, "unresolved"):
                monitor.drained(20)

    def test_exit_race_is_never_an_acknowledgement(self):
        monitor = self.owner()
        self.sample()
        self.assertFalse(monitor.poll(20))
        self.assertFalse(monitor.finished)
        self.sample(LEADER)
        with self.assertRaisesRegex(ValueError, "lifetime"):
            monitor.poll(20)
        with patch.object(pt.sys, "platform", "darwin"):
            monitor = self.owner()
            self.disappear.add(JOB)
            self.sample(LEADER)
            self.assertFalse(monitor.poll(20))
            self.disappear.clear()
            self.sample(LEADER)
            with self.assertRaisesRegex(ValueError, "lifetime"):
                monitor.poll(20)

    def test_session_lost_during_lookup_requires_disappearance(self):
        with patch.object(pt.sys, "platform", "darwin"):
            monitor = self.owner()
            self.disappear.add(DETACHED)
            self.sample(LEADER, PTY)
            self.assertTrue(monitor.poll(20))
            self.assertIsNone(monitor.evidence()["samples"][-1]["family"][1].session)
            self.disappear.clear()
            self.sample()
            self.sample(PTY)
            with self.assertRaisesRegex(ValueError, "unresolved"):
                monitor.drained(20)

    def states(self, records, tokens):
        """Supply the exact state field, independently of the mocked SID lookup."""
        self.active = records
        lines = render(records, pt.sys.platform).splitlines()
        self.samples.append(b"".join(
            line.rsplit(b" ", 1)[0] + b" " + tokens.get(r.pid, b"S") + b"\n"
            for r, line in zip(records, lines, strict=True)))

    def test_darwin_racing_chain_is_present_until_a_complete_absence(self):
        with patch.object(pt.sys, "platform", "darwin"):
            monitor = self.owner()
            first = row(71, JOB, JOB, JOB)
            second = row(72, 71, JOB, JOB)
            self.sample(LEADER, first)
            self.assertTrue(monitor.poll(20))
            self.disappear.update((71, 72))
            self.states([CONTROL, PS, second, first, LEADER], {71: b"?", 72: b"?E", JOB: b"Ss"})
            self.assertTrue(monitor.poll(20))
            event = monitor.evidence()["samples"][-1]
            self.assertEqual(event["races"], [[71, errno.ESRCH], [72, errno.ESRCH]])
            later, earlier, leader = event["family"]
            self.assertEqual([later.pid, earlier.pid, leader.pid], [72, 71, JOB])
            self.assertIsNone(later.session)
            self.assertIsNone(earlier.session)
            self.assertNotEqual(earlier.state, later.state)
            self.assertTrue(all(type(r.state) is int for r in event["family"]))
            self.assertEqual(monitor.missing, {71, 72})
            self.sample(LEADER)
            self.assertTrue(monitor.poll(20))
            self.sample()
            self.sample()
            self.assertTrue(monitor.drained(20))

    def test_racing_child_cannot_survive_or_return(self):
        child = row(71, JOB, JOB, JOB)
        with patch.object(pt.sys, "platform", "darwin"):
            for phase in ("immediate", "return", "post", "second post", "reader"):
                with self.subTest(phase=phase):
                    monitor = self.owner()
                    self.disappear.add(71)
                    self.states([CONTROL, PS, LEADER, child], {71: b"?E"})
                    self.assertTrue(monitor.poll(20))
                    self.disappear.clear()
                    if phase in ("post", "second post"):
                        if phase == "second post":
                            self.sample()
                        self.sample(child)
                        with self.assertRaises(ValueError):
                            monitor.drained(20)
                    else:
                        if phase == "return":
                            self.sample(LEADER)
                            self.assertTrue(monitor.poll(20))
                        if phase == "reader":
                            self.samples.append([CONTROL, PS._replace(pid=71), LEADER])
                            with patch.object(self, "reader_pid", 71), self.assertRaises(ValueError):
                                monitor.poll(20)
                        else:
                            self.sample(LEADER, child)
                            with self.assertRaises(ValueError):
                                monitor.poll(20)
                    self.assertTrue(monitor.failed)

    def test_unknown_state_is_not_a_usable_process_or_an_unrelated_exception(self):
        child = row(71, JOB, JOB, JOB)
        for system in ("darwin", "linux"):
            with patch.object(pt.sys, "platform", system):
                for token in (b"?", b"?E"):
                    for subject in (OWNER, READER, JOB, 71, 73):
                        with self.subTest(system=system, token=token, subject=subject):
                            monitor = self.owner()
                            extra = row(73, 1, 73, 73)
                            self.states([CONTROL, PS, LEADER, child, extra], {subject:token})
                            self.disappear = {73}
                            with self.assertRaises(ValueError):
                                monitor.poll(20)
                            self.assertTrue(monitor.failed)
                            self.assertNotIn(73, [r.pid for r in monitor.evidence()["samples"][-1]["family"]])
                            self.disappear.clear()
                    if system == "linux":
                        with self.assertRaises(ValueError):
                            pt._parse(render([child], system).replace(b" S\n", b" " + token + b"\n"), system)

    def test_darwin_race_needs_exact_lookup_failure_and_complete_current_chain(self):
        child = row(71, JOB, JOB, JOB)
        parent = row(72, JOB, JOB, JOB)
        nested = child._replace(parent=72)
        with patch.object(pt.sys, "platform", "darwin"):
            for records in (
                [child], [LEADER, child._replace(parent=1)], [LEADER, child._replace(group=71)],
                [LEADER, child._replace(uid=0)], [LEADER, child._replace(real=502)],
                [LEADER, child._replace(born=99)], [LEADER, child._replace(born=101)],
                [LEADER, nested], [LEADER, nested, parent._replace(parent=71)],
                [LEADER, nested, parent._replace(group=72, session=72)],
                [LEADER, nested, parent._replace(uid=0)], [LEADER, nested, parent._replace(session=72)],
                [LEADER, nested, parent, PTY, GRANDCHILD._replace(parent=1)],
            ):
                with self.subTest(records=records):
                    monitor = self.owner()
                    self.disappear = {71}
                    self.states([CONTROL, PS, *records], {71: b"?"})
                    with self.assertRaises(ValueError):
                        monitor.poll(20)
            for token in (b"??", b"?EE", b"?+", b"?s", b"E?", b"?X", b"?\xff", b""):
                monitor = self.owner()
                self.states([CONTROL, PS, LEADER, child], {71:token})
                with self.subTest(token=token), self.assertRaises(ValueError):
                    monitor.poll(20)
            for error in (ProcessLookupError(), ProcessLookupError(errno.EPERM, "wrong"),
                          PermissionError(), OSError(errno.EIO, "failed")):
                monitor = self.owner()
                self.states([CONTROL, PS, LEADER, child], {71: b"?E"})

                def lookup(pid):
                    if pid == 71:
                        raise error
                    return self.session(pid)

                with patch.object(pt.os, "getsid", side_effect=lookup), self.assertRaises(ValueError):
                    monitor.poll(20)
            for states, lost in (({71: b"?", JOB: b"Z"}, {71}), ({71: b"?"}, {71, JOB}),
                                 ({71: b"?E", 72: b"T"}, {71})):
                self.disappear.clear()
                monitor = self.owner()
                self.disappear = lost
                self.states([CONTROL, PS, LEADER, parent, nested], states)
                with self.assertRaises(ValueError):
                    monitor.poll(20)

    def test_bad_lookup_or_late_reader_cannot_restore_authority(self):
        with patch.object(pt.sys, "platform", "darwin"):
            for value in (0, -1, True, None, "43"):
                monitor = self.owner()
                self.sample(LEADER, row(71, JOB, JOB, value))
                with self.subTest(value=value), self.assertRaises(ValueError):
                    monitor.poll(20)
                self.assertTrue(monitor.failed)
                with self.assertRaises(ValueError):
                    monitor.poll(20)
                self.sample()
                self.sample()
                with self.assertRaisesRegex(ValueError, "previous observation failed"):
                    monitor.drained(20)
        child = SimpleNamespace(pid=READER, returncode=None)
        with patch.object(pt.os, "waitpid", return_value=(READER, 0)), \
                patch.object(pt.time, "monotonic", side_effect=[15, 20]):
            with self.assertRaisesRegex(ValueError, "deadline"):
                pt._wait(child, 20)
            self.assertEqual(child.returncode, 0)

    def test_invalid_wait_target_cannot_select_another_child(self):
        for pid in (None, False, True, 0, -7, 1, 2**31, "42", 42.0):
            with self.subTest(pid=pid), patch.object(pt.os, "waitpid") as wait:
                with self.assertRaises(ValueError):
                    pt.wait_child(pid)
                wait.assert_not_called()

    def test_reader_requires_exact_wait_pairs(self):
        for result in ((READER, False), (READER, True), (READER, 65536), (READER, -1),
                       (0, 256), (False, 0), (0, False), (float(READER), 0), (READER, None),
                       [READER, 0], (READER,), None, (READER, float("nan")), (READER, float("inf"))):
            child = SimpleNamespace(pid=READER, returncode=None)
            with self.subTest(result=result), patch.object(pt.os, "waitpid", side_effect=[result, (READER, 0)]):
                with self.assertRaises(ValueError):
                    pt._wait(child, 20)
                self.assertIsNone(child.returncode)
        for raw, code in ((0, 0), (256, 1), (15, -15)):
            child = SimpleNamespace(pid=READER, returncode=None)
            with patch.object(pt.os, "waitpid", side_effect=[(0, 0), (READER, raw)]):
                self.assertEqual(pt._wait(child, 20), code)
                self.assertEqual(child.returncode, code)

    def test_direct_reader_wait_cannot_guess_completion(self):
        for response in (ChildProcessError(), (READER+1, 0), (READER, 0x7f)):
            with patch.object(pt.os, "waitpid", side_effect=[response]):
                reader = SimpleNamespace(pid=READER, returncode=None)
                with self.assertRaises((ValueError, ChildProcessError)):
                    pt._wait(reader, 20)
                self.assertIsNone(reader.returncode)
        with patch.object(pt.os, "waitpid", return_value=(0, 0)), \
                patch.object(pt.time, "monotonic", side_effect=[15, 15, 20]):
            with self.assertRaisesRegex(ValueError, "deadline"):
                pt._wait(SimpleNamespace(pid=READER), 20)


if __name__ == "__main__":
    unittest.main()
