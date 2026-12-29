"""Check command spelling without treating a displayed line as an execution record."""

import hashlib
import unittest

import compiler_display as display


class Commands(unittest.TestCase):
    def test_literal_and_shell_displays_keep_distinct_spellings(self):
        for argv, data, literal in (
            (["record-cc", '-DTOYBOX_VERSION="0.8.15"', "-c", "main.c"],
             b'record-cc -DTOYBOX_VERSION="0.8.15" -c main.c', True),
            (["record-cc", '-DK="a"', "-o", "main.o"],
             b'record-cc  -DK="\\"a\\"" \\\n\t-o main.o ', False),
            (["CC=cc", "/usr/bin/perl", "tool.pl"], b'CC="cc" /usr/bin/perl tool.pl', False),
        ):
            with self.subTest(data=data):
                value = display.capture(data, argv, literal)
                self.assertEqual(value["sha256"], hashlib.sha256(data).hexdigest())
                self.assertEqual(display.replay(value, argv, literal), data)
                for bad in (dict(value, size=True), dict(value, extra=5), dict(value, sha256="3"*64),
                            dict(value, gaps=[]), dict(value, breaks=[-1]), dict(value, style=[False])):
                    with self.assertRaises(ValueError):
                        display.replay(bad, argv, literal)
                with self.assertRaisesRegex(ValueError, "display"):
                    display.capture(data + b" unexpected", argv, literal)

    def test_do_not_strip_toybox_quotes(self):
        literal = b'record-cc -DTOYBOX_VERSION="0.8.15"'
        with self.assertRaisesRegex(ValueError, "display"):
            display.capture(literal, ["record-cc", "-DTOYBOX_VERSION=0.8.15"], True)
        with self.assertRaisesRegex(ValueError, "display"):
            display.capture(literal, ["record-cc", '-DTOYBOX_VERSION="0.8.15"'], False)

    def test_line_and_argument_identity_are_independent(self):
        data = b"record-cc -c source.c"
        layout = display.capture(data, ["record-cc", "-c", "source.c"], False)
        with self.assertRaisesRegex(ValueError, "display"):
            display.replay(layout, ["record-cc", "-c", "second.c"], False)
        with self.assertRaisesRegex(ValueError, "display"):
            display.capture(data + b"\nrecord-cc -c other.c", ["record-cc", "-c", "source.c"], False)

    def test_require_complete_unique_recorded_compilations(self):
        body = b'record-cc -DTOYBOX_VERSION="0.8.15" -c main.c -o main.o'
        records = {"first": {"argv": body.decode().split()[1:]}}
        log = b"record-cc -x c - -o /dev/null\n" + body + b"\n"
        found = display.recorded(log, "toybox", records)
        self.assertEqual(found["first"]["line"], 2)
        info = dict(invocations=[], markers=[], size=len(log), recorded=found, sha256=hashlib.sha256(log).hexdigest())
        display.reconcile("toybox", info, records)
        for variant in (log + body, log.replace(b'"', b""), b"", b"warning" + body,
                        body.replace(b"main.o", b"/dev/null")):
            with self.subTest(data=variant), self.assertRaises(ValueError):
                display.recorded(variant, "toybox", records)
        with self.assertRaisesRegex(ValueError, "overlapping"):
            display.reconcile("toybox", info | {"markers": [{"line": 1, "physical": 2}]}, records)
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            display.recorded(log, "toybox", records | {"second": records["first"]})

    def test_interleaving_is_not_a_generic_prefix_or_tail_rule(self):
        body = b"record-cc -c mux.c -o mux.o"
        records = {display.SSH_COMMAND: {"argv": body.decode().split()[1:]}}
        value = display.recorded(body, "ssh", records)
        self.assertIsNone(value[display.SSH_COMMAND]["prefix"])
        for line in (b"warning: " + body, body + b"ated(x)))", body[:4] + b"warning" + body[4:],
                     body.replace(b"mux.c", b"mux.c warn"), b"x"*64 + body + b"\nated(x)))",
                     b"record-cc " + body):
            with self.subTest(line=line), self.assertRaises(ValueError):
                display.recorded(line, "ssh", records)
        info = dict(size=len(body), invocations=[], markers=[], recorded=value, sha256=display.SSH_LOG)
        with self.assertRaisesRegex(ValueError, "interleaved diagnostic"):
            display.reconcile("ssh", info, records)


if __name__ == "__main__":
    unittest.main()
