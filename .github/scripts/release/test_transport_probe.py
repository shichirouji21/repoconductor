"""Transport command, parser and postcondition tests without native programs."""

import os
from pathlib import Path
import shlex
import sys
import tempfile
import unittest
from unittest.mock import Mock, patch

import transport_probe as probe


OK = (0, b"fetch\noption\npush\n\n", b"")


def rejected(backend, names):
    text = f"fatal: Unsupported SSL backend '{backend}'. Supported SSL backends:\n"
    return 128, b"", (text + "".join(f"\t{name}\n" for name in names)).encode()


class TransportTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        root = Path(private.name).resolve()
        self.f = probe.Fixture(root / "box", root / "user's 50% prefix")

    def test_isolated_input(self):
        code = ("import os, sys; assert 'GIT_EXEC_PATH' not in os.environ; "
                "assert os.getcwd() == os.environ['BOX']; sys.stdout.buffer.write(sys.stdin.buffer.read())")
        with patch.dict(os.environ, {"GIT_EXEC_PATH": "foreign"}):
            reply = probe.invoke(self.f, sys.executable, "-IBS", "-c", code, data=probe.CAPABILITIES)
        self.assertEqual(reply, (0, b"capabilities\n\n", b""))

    def test_proxy_jump_quoting(self):
        exe = Path("/a user's 40% path/ssh")
        config = Path("/test's 50% config")
        line = (rb"debug1: Setting implicit ProxyCommand from ProxyJump: '/a user'\\''s 40%% path/ssh' "
                rb"-F '/test'\\''s 50%% config' -v -W '[%h]:%p' jump.invalid")
        probe.jump_arguments(line, exe, config)
        for bad in (line + b"\n" + line, line.replace(b"40%%", b"40%"), line.replace(b"-F ", b""),
                    line.replace(b"/a user", b"/foreign")):
            with self.assertRaises(ValueError):
                probe.jump_arguments(bad, exe, config)

    def test_ssh_defaults_and_bare_provider(self):
        out = (b"user fixture\nbatchmode yes\nsecuritykeyprovider internal\ngssapiauthentication no\n"
               b"gssapidelegatecredentials no\nhostbasedauthentication no\nenablesshkeysign no\n")
        with patch.object(probe, "invoke", side_effect=[(0, out, b""), (0, out.replace(b"internal", b"external"), b"")]) as run:
            with self.assertRaisesRegex(ValueError, "securitykeyprovider"):
                probe.ssh_settings(self.f)
            for call in run.call_args_list:
                self.assertEqual(call.args[1:5], (self.f.prefix / "libexec/ssh/ssh", "-G", "-T", "-F"))
                self.assertEqual(call.args[-1], "fixture.invalid")
                self.assertIn("CanonicalizeHostname no", call.args[-2].read_text())
            self.assertIn("SSH_SK_PROVIDER", run.call_args.kwargs["settings"])
        for error in ((0, out, b"Unsupported option GSSAPIAuthentication"), (0, out + b"user other\n", b"")):
            with patch.object(probe, "invoke", return_value=error), self.assertRaises(ValueError):
                probe.ssh_settings(self.f)

    def test_capabilities_only_and_backend_precedence(self):
        for target, names in (("macos-arm64", ("secure-transport", "openssl")), ("linux-x64", ("gnutls",))):
            seen = set()

            def invoke(f, git, *args, settings, data):
                self.assertEqual(git, f.core / "git")
                self.assertEqual(data, b"capabilities\n\n")
                protocol = settings["GIT_ALLOW_PROTOCOL"]
                self.assertEqual(args[-3:], ("remote-" + protocol, "probe", f"{protocol}://fixture.invalid/repo"))
                self.assertTrue(settings["all_proxy"].endswith(":65536"))
                seen.add(protocol)
                if len(args) == 3:
                    return OK
                self.assertEqual((len(args), args[0]), (5, "-c"))
                key, value = args[1].split("=")
                if key == "http.https://other.invalid/.sslBackend" or value in names:
                    return OK
                return rejected(value, names)

            with patch.object(probe, "invoke", invoke):
                results = probe.capabilities(self.f, target)
            self.assertEqual(seen, {"http", "https", "ftp", "ftps"})
            self.assertEqual(sum(results.values()), 16)
            self.assertEqual(results["backend_rejections"], 8 - len(names))

    def test_bad_backend_must_report_exact_reason(self):
        for reply in (OK, (128, b"", b"fatal: network error"), rejected("other", ["gnutls"]),
                      rejected("openssl", ["gnutls", "openssl"])):
            with self.assertRaises(ValueError):
                probe.check_reply(reply, "openssl", ["gnutls"])
        with self.assertRaises(ValueError):
            probe.check_reply((0, b"fetch\noption\n\n", b""), None, [])

    def test_credential_commands_and_missing_helper_evidence(self):
        def fake(f, git, *args, settings, data):
            self.assertEqual(git, f.core / "git")
            self.assertEqual(args[:3], ("-c", "credential.helper=", "-c"))
            self.assertEqual(args[-2:], ("credential", "fill"))
            self.assertEqual(data, b"protocol=https\nhost=fixture.invalid\n\n")
            self.assertEqual(settings["SSH_ASKPASS_REQUIRE"], "never")
            self.assertEqual(f.env["GIT_CONFIG_NOSYSTEM"], "1")
            helper = args[3].removeprefix("credential.helper=")
            if helper != "offline":
                self.assertTrue(helper.startswith("/"))
                self.assertEqual(shlex.split(helper), [str(f.box / "explicit helper/git-credential-offline")])
            # A matching output alone cannot establish which helper ran.
            (f.box / "helper").touch()
            return 0, data[:-1] + b"username=fixture\npassword=offline-only\n", b""

        with patch.object(probe, "invoke", fake), self.assertRaisesRegex(ValueError, "wrong credential helper"):
            probe.credentials(self.f)

    def test_switch_needs_a_visible_failure(self):
        term = Mock()
        term.step.side_effect = [b"main", b"side", b"Switch | err"]
        with patch.object(self.f, "git", return_value=b""), patch.object(self.f, "commit"), \
                patch.object(self.f, "dashboard") as session:
            session.return_value.__enter__.return_value = term
            with self.assertRaisesRegex(ValueError, "dashboard hid"):
                probe.local_diagnostic(self.f)
        term.action.assert_called_once_with(b"s", b"Branch:")
        hook = (self.f.home / "local/.git/hooks/post-checkout").read_text()
        self.assertIn(r"printf 'capabilities\n\n'", hook)
        self.assertIn("remote-https probe https://fixture.invalid/repo", hook)


if __name__ == "__main__":
    unittest.main()
