"""Simulate the complete curl evidence path. No product, compiler or provider runs."""
from hashlib import sha256
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import curl_probe as probe
import identity
from test_bundle import synthetic_header


def digest(data):
    return sha256(data).hexdigest()


def metadata(target, backend="", file="", directory=""):
    if target == "macos-arm64":
        tls = ("SecureTransport (LibreSSL/3.3.6)" if backend == "secure-transport"
               else "(SecureTransport) LibreSSL/3.3.6")
        header = f"defaults\t8.7.1\t{tls}\t{probe.APPLE}\t-\n"
    else:
        header = f"defaults\t8.24.0\tGnuTLS/3.8.14\t{probe.BUNDLE}\t-\n"
    body = header + "peer\t0\t1\nhost\t0\t2\n"
    if directory:
        body += f"dir\t0\t{directory}\n"
    if file:
        body += f"file\t0\t{file}\n"
    return 0, body.encode(), b""


class CurlTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.tree = self.root / "user's 50% tree"
        self.core = self.tree / identity.CORE
        self.work = self.root / "controls"
        self.work.mkdir()
        self.core.mkdir(parents=True)
        self.target = "linux-x64"
        self.call_count = 0

        def write(path, data):
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(data)
            return digest(data)

        self.sdk = self.root / "fake.sdk"
        write(self.sdk / "usr/include/curl/curl.h", b"fixture")
        write(self.root / "prefix/include/curl/curl.h", b"fixture")
        write(self.root / "pristine/curl-8.24.0/include/curl/curl.h", b"fixture")
        write(self.tree / "lib/libcurl.so.4", b"fixture")
        store = self.root / "platform-ca"
        write(store, b"fixture")
        self.sources = {}
        self.report = dict(target=self.target, programs={}, units={}, sources={})
        for rel in probe.PINS:
            name = probe.GIT + rel
            data = (b"".join(f"line{i}\n".encode() for i in range(1, 1500))
                    if rel == "http.c" else rel.encode())
            self.sources[rel] = write(self.root / "pristine" / name, data)
            write(self.root / "native" / name, data)
            self.report["sources"][name] = dict(pristine=digest(data), sha256=digest(data))
            if rel.endswith(".c"):
                obj = name[:-1] + "o"
                self.report["units"][obj] = dict(source=name, dependencies=[probe.GIT + "git-curl-compat.h"],
                                                  sha256=write(self.root / "native" / obj, obj.encode()))
        for program, path in (("git", "git"), ("git-remote-http", "git-remote-https")):
            key = identity.CORE + path
            binary = (b"curl_easy_setopt\0curl_global_sslset\0GIT_SSL_CAINFO\0GIT_SSL_CAPATH\0"
                      b"GIT_SSL_NO_VERIFY\0")
            self.report["programs"][program] = dict(
                installed={key: write(self.tree / key, binary)},
                link_map=write(self.root / "maps" / (program + ".map"), program.encode()),
                objects={obj: dict(live=True) for obj in self.report["units"]})
        for mock in (patch.object(probe, "invoke", side_effect=self.invoke),
                     patch.object(probe.subprocess, "run", side_effect=self.compile),
                     patch.object(probe.targets, "check_host"),
                     patch.object(probe, "PINS", self.sources),
                     patch.object(probe, "BUNDLE", str(store)), patch.object(probe, "APPLE", str(store))):
            mock.start()
            self.addCleanup(mock.stop)

    def verify(self):
        self.report["target"] = self.target
        (self.root / "runtime-link.json").write_bytes(identity.encode(self.report))
        return probe.verify(self.root, self.tree, self.target, self.work)

    def compile(self, argv, **kwargs):
        self.assertEqual(kwargs["env"]["HOME"], str(self.work))
        self.assertEqual(kwargs["env"]["PATH"], "/usr/bin:/bin")
        if argv[0] == "/usr/bin/xcrun":
            self.assertEqual(self.target, "macos-arm64")
            out = str(self.sdk).encode()
        else:
            self.assertEqual(argv[0], "/usr/bin/cc")
            self.assertNotIn("-lcurl", argv)
            self.assertIn(self.work, argv)
            body = (self.work / "git-settings.inc").read_bytes()
            self.assertIn(b"line1472\nline1473\n", body)
            self.assertIn(b"line1131\n", body)
            self.assertNotIn(b"line1127\n", body)
            self.assertNotIn(b"line1128\n", body)
            argv[-1].write_bytes(synthetic_header(self.target))
            out = b""
        return subprocess.CompletedProcess(argv, 0, stdout=out, stderr=b"")

    def invoke(self, f, exe, *args, data=b"", settings=None):
        self.assertEqual(f.env["PATH"], str(self.work / "empty"))
        self.assertFalse({"LD_PRELOAD", "DYLD_INSERT_LIBRARIES", "GIT_EXEC_PATH",
                          "GIT_SSL_NO_VERIFY", "LD_LIBRARY_PATH"}.intersection(f.env))
        self.assertEqual(f.env["GIT_CONFIG_NOSYSTEM"], "1")
        self.assertEqual(f.env["GIT_TERMINAL_PROMPT"], "0")
        self.assertEqual(f.env["GIT_ALLOW_PROTOCOL"], "https")
        if exe == self.work / "metadata":
            self.assertEqual(data, b"")
            provider, backend, file, directory = args
            self.assertEqual(provider, Path("/usr/lib/libcurl.4.dylib") if self.target == "macos-arm64"
                             else self.tree / "lib/libcurl.so.4")
            if backend == "fixture-unknown":
                names = b"available\tGnuTLS\n" if self.target != "macos-arm64" else (
                    b"available\tSecure-Transport\navailable\tOpenSSL\n")
                return 18, names, b""
            return metadata(self.target, backend or settings.get("CURL_SSL_BACKEND"), settings.get("GIT_SSL_CAINFO", file),
                            settings.get("GIT_SSL_CAPATH", directory))
        self.assertEqual(exe, self.core / "git")
        if args == ("--exec-path",):
            return 0, (str(self.core) + "\n").encode(), b""
        pairs = {}
        while args[0] == "-c":
            key, eq, value = args[1].partition("=")
            pairs[key] = value if eq else None
            args = args[2:]
        if args[:2] == ("config", "get"):
            self.assertEqual(data, b"")
            self.assertEqual(args[2], "--url=https://fixture.invalid/repo/")
            key = args[3]
            value = pairs.get("http.https://fixture.invalid/repo/." + key.split(".")[1], pairs.get(key))
            return (0, (value + "\n").encode(), b"") if value else (1, b"", b"")
        self.assertEqual(args, ("remote-https", "probe", "https://fixture.invalid/repo/"))
        self.assertEqual(data, b"capabilities\n\n")
        self.call_count += 1
        for key, value in pairs.items():
            if value is None and key.startswith("http.https://fixture.invalid/repo/."):
                flag = key.rsplit(".", 1)[-1].lower()
                return 128, b"", (f"error: missing value for 'http.{flag}'\n"
                                   "fatal: unable to parse from command-line config\n").encode()
        return 0, b"option\nfetch\npush\n\n", b""

    def test_linux(self):
        result = self.verify()
        selected = result["observations"]["file-env/auto"]["selected"]
        self.assertEqual(selected, {"file": "environment", "dir": "scoped"})
        self.assertEqual(result["observations"]["dir-env/auto"]["selected"]["file"], "scoped")
        self.assertEqual(result["observations"]["both-env/gnutls"]["active"], "gnutls")
        self.assertEqual(self.call_count, 15)
        self.assertNotIn(str(self.core), str(result))
        self.assertNotIn(str(self.work), str(result))

    def test_mac(self):
        self.target = "macos-arm64"
        result = self.verify()
        self.assertEqual(result["backends"], ["openssl", "secure-transport"])
        self.assertEqual(self.call_count, 18)
        self.assertEqual(result["observations"]["defaults/preference-secure-transport"]["active"], "secure-transport")
        self.assertEqual(result["observations"]["defaults/openssl"]["active"], "openssl")
        self.assertEqual(result["observations"]["defaults/secure-transport"]["active"], "secure-transport")

    def test_missing_or_changed_compilation(self):
        obj = self.report["programs"]["git-remote-http"]["objects"][probe.GIT + "http.o"]
        obj["live"] = False
        with self.assertRaisesRegex(ValueError, "live Git"):
            self.verify()
        obj["live"] = True
        (self.root / "native" / probe.GIT / "http.c").write_bytes(b"changed")
        with self.assertRaisesRegex(ValueError, "changed Git HTTP input"):
            self.verify()
        with self.assertRaisesRegex(ValueError, "unreviewed HTTP source"):
            probe._subset(b"changed")
        self.assertEqual(self.call_count, 0)

    def test_wrong_trust_and_option_controls(self):
        _, good, _ = metadata(self.target, file="scoped", directory="config")
        for bad in (good.replace(b"GnuTLS", b"OpenSSL"), good.replace(b"8.24.0", b"8.7.1"),
                    good.replace(probe.BUNDLE.encode(), b"/builder-ca"), good.replace(b"\t-\n", b"\t/etc\n"),
                    good.replace(b"peer\t0\t1", b"peer\t0\t0"), good.replace(b"host\t0\t2", b"host\t0\t1"),
                    good.replace(b"scoped", b"wrong"), good.replace(b"file\t0", b"file\t4"),
                    good.replace(b"dir\t0", b"dir\t4"), good + b"file\t0\tother\n"):
            with self.assertRaises(ValueError):
                probe._metadata((0, bad, b""), self.target, "", ("scoped", "config"))
        apple = metadata("macos-arm64", "secure-transport", directory="config")
        with self.assertRaisesRegex(ValueError, "active TLS backend"):
            probe._metadata(apple, "macos-arm64", "openssl", ("", "config"))
        observed = probe._metadata((0, apple[1].replace(b"dir\t0", b"dir\t4"), b""),
                                   "macos-arm64", "secure-transport", ("", "config"))
        self.assertEqual(observed["setters"]["dir"], 4)

    def test_missing_helper_error(self):
        def bad(*args, **kwargs):
            result = self.invoke(*args, **kwargs)
            return (128, b"", b"another error") if result[0] == 128 else result

        with patch.object(probe, "invoke", side_effect=bad), self.assertRaisesRegex(ValueError, "CA rejection"):
            self.verify()

    def test_lost_scope_match(self):
        def wrong(*args, **kwargs):
            result = self.invoke(*args, **kwargs)
            if "config" in args and b"scoped" in result[1]:
                return 0, result[1].replace(b"scoped", b"general"), b""
            return result

        with patch.object(probe, "invoke", side_effect=wrong), self.assertRaisesRegex(ValueError, "URL-scoped"):
            self.verify()


if __name__ == "__main__":
    unittest.main()
