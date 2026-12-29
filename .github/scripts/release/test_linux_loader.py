"""Non-runnable ELF metadata fixtures. Neither payloads nor tools are run."""
import json
from pathlib import Path
import shutil
import struct
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import identity
import linux_loader as elf

APP = "bin/repoconductor"
SSH = "libexec/ssh/ssh"
SK = "libexec/ssh/ssh-sk-helper"
SPAKE = "lib/krb5/plugins/preauth/spake.so"
CORE = "libexec/git-core/"
LIBS = """
z.1 expat.1 ffi.8 gmp.10 hogweed.6 nettle.8 curl.4 gnutls.30 nghttp2.14 psl.5
idn2.0 unistring.5 tasn1.6 p11-kit.0 udev.1 krb5.3 krb5support.0 k5crypto.3
com_err.3 keyutils.1 gssapi_krb5.2
""".split()
EDGES = {
    APP: "gmp.10", SSH: "z.1 gssapi_krb5.2", SK: "udev.1 z.1", SPAKE: "krb5.3",
    "git": "z.1", "remote": "curl.4", CORE + "git-http-fetch": "curl.4",
    CORE + "git-http-push": "curl.4 expat.1",
    "lib/libcurl.so.4": "gnutls.30 psl.5 gssapi_krb5.2 idn2.0 nghttp2.14 z.1",
    "lib/libgnutls.so.30": "hogweed.6 nettle.8 gmp.10 tasn1.6 idn2.0 unistring.5 p11-kit.0 z.1",
    "lib/libp11-kit.so.0": "ffi.8", "lib/libidn2.so.0": "unistring.5",
    "lib/libhogweed.so.6": "nettle.8 gmp.10", "lib/libpsl.so.5": "idn2.0 unistring.5",
    "lib/libkrb5.so.3": "k5crypto.3 com_err.3 krb5support.0 keyutils.1",
    "lib/libgssapi_krb5.so.2": "krb5.3",
}
FUNCTIONS = {
    APP: "-__gmpn_mul", "lib/libgmp.so.10": "__gmpn_mul",
    SSH: "EVP_PKEY_new EVP_DigestInit_ex OPENSSL_init_crypto sshsk_sign pkcs11_init",
    SK: "EVP_PKEY_new EVP_DigestInit_ex OPENSSL_init_crypto sshsk_sign fido_init fido_dev_open cbor_load",
    SPAKE: "clpreauth_spake_initvt", "lib/libkrb5.so.3": "-keyctl_get_persistent -add_key",
    "lib/libkeyutils.so.1": "keyctl_get_persistent add_key",
    "lib/libcurl.so.4": "-gnutls_init -psl_latest -gss_init_sec_context",
    "lib/libgnutls.so.30": "gnutls_init -p11_kit_modules_load",
    "lib/libp11-kit.so.0": "p11_kit_modules_load", "lib/libpsl.so.5": "psl_latest",
    "lib/libgssapi_krb5.so.2": "gss_init_sec_context",
    "lib/libudev.so.1": "udev_enumerate_new udev_device_get_devnode",
}
FUNCTIONS[SSH] += " -gss_init_sec_context"
FUNCTIONS[SK] += " -udev_enumerate_new -udev_device_get_devnode"
MARK = b"\nTEST DATA\n"


def abi(lib):
    return "lib" + lib.replace(".", ".so.")


def specimen(name, target):
    if name in tuple(CORE + s for s in ("git", "git-upload-pack", "git-upload-archive", "git-receive-pack")):
        name = "git"
    if name.startswith(CORE + "git-remote-"):
        name = "remote"
    dso = name.startswith("lib/")
    interpreter = "/lib64/ld-linux-x86-64.so.2" if target == "linux-x64" else "/lib/ld-linux-aarch64.so.1"
    arch = "x86_64" if target == "linux-x64" else "aarch64"
    defaults = {
        "lib/libkrb5.so.3": ["$ORIGIN/krb5/plugins", "$ORIGIN/krb5/plugins/libkrb5",
                             "$ORIGIN/krb5/plugins/authdata", "/etc/krb5.conf"],
        "lib/libgssapi_krb5.so.2": ["/etc/gss/mech", "GSS_MECH_CONFIG", f"/usr/lib/{arch}-linux-gnu/gss/"],
        "lib/libp11-kit.so.0": ["/etc/pkcs11/modules", "/usr/share/p11-kit/modules",
                               "~/.config/pkcs11/modules", "P11_MODULE_PATH", f"/usr/lib/{arch}-linux-gnu/pkcs11"],
    }
    return dict(name=name, cpu=62 if target == "linux-x64" else 183, tags=[],
                defaults=defaults.get(name, []), version_file="libgmp.so.10",
                search=name == APP, entry=0 if dso else 400, interp="" if dso else interpreter,
                needed=["libc.so.6"] + [abi(s) for s in EDGES.get(name, "").split()],
                soname=Path(name).name if dso and name != SPAKE else "",
                symbols=FUNCTIONS.get(name, "").split(), glibc="2.38" if name == SSH else "2.9",
                flags="none", weak="", stack=6, kind=3)


def save(path, meta):
    data = bytearray(4096)
    strings = bytearray(b"\0")

    def index(text):
        n = len(strings)
        strings.extend(text.encode() + b"\0")
        return n

    tags = [(1, index(s)) for s in meta["needed"]]
    for default in meta["defaults"]:
        index(default)
    if meta["soname"]:
        tags.append((14, index(meta["soname"])))
    if meta["search"]:
        tags.append((29, index("/home/builder/deps")))
    tags.extend(((5, 2048), (6, 1536), (10, len(strings)), (11, 24),
                 (0x6ffffffe, 1680), (0x6fffffff, 2 if meta["name"] == APP else 1)))
    tags.extend(meta["tags"])
    tags.append((0, 0))
    data[2048:2048 + len(strings)] = strings
    for i, pair in enumerate(tags):
        struct.pack_into("<QQ", data, 512 + 16 * i, *pair)
    phdrs = [(1, 5, 0, len(data)), (2, 6, 512, len(tags) * 16),
             (0x6474e551, meta["stack"], 0, 0)]
    if meta["interp"]:
        raw = meta["interp"].encode() + b"\0"
        data[384:384 + len(raw)] = raw
        phdrs.append((3, 4, 384, len(raw)))
    for i, (tag, flags, off, size) in enumerate(phdrs):
        struct.pack_into("<IIQQQQQQ", data, 64 + i * 56, tag, flags, off, off, 0, size, size, 1)
    data[:7] = b"\x7fELF\x02\x01\x01"
    struct.pack_into("<HHIQQQIHHH", data, 16, meta["kind"], meta["cpu"], 1,
                     meta["entry"], 64, 0, 0, 64, 56, len(phdrs))
    path.write_bytes(data + MARK + json.dumps(meta, sort_keys=True).encode())


def read(path):
    return json.loads(path.read_bytes().split(MARK)[1])


def readelf(meta):
    lines = [" (NEEDED) Shared library: [" + k + "]" for k in meta["needed"]]
    if meta["soname"]:
        lines.append(" (SONAME) Library soname: [" + meta["soname"] + "]")
    lines += ["  000000: Version: 1  File: libc.so.6  Cnt: 1",
              f"  0x0010:   Name: GLIBC_{meta['glibc']}  Flags: {meta['flags']}  Version: 3"]
    if meta["name"] == APP:
        lines += [f"  0x0020: Version: 1  File: {meta['version_file']}  Cnt: 1",
                  "  0x0030:   Name: TEST_ABI  Flags: none  Version: 4"]
    if meta["name"] == "lib/libgmp.so.10":
        lines.append("  0x001c: Rev: 1  Flags: none  Index: 2  Cnt: 1  Name: TEST_ABI")
    lines.append("Symbol table '.dynsym' contains 20 entries:")
    for symbol in meta["symbols"]:
        section = "UND" if symbol.startswith("-") else "23"
        binding = "WEAK" if symbol == meta["weak"] else "GLOBAL"
        lines.append(f"  7: 00000000000000  0 FUNC {binding} DEFAULT {section} {symbol.lstrip('-')}")
    return "\n".join(lines)


class Loader(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.tool = self.root / "patchelf"
        self.tool.write_text("test stub")
        self.tool.chmod(0o755)
        self.version = "patchelf 0.19.3\n"
        self.broken = False
        for mock in (patch.object(elf.targets, "check_host"),
                     patch.object(elf.subprocess, "run", side_effect=self.run_stub)):
            mock.start()
            self.addCleanup(mock.stop)
        self.prepare("linux-x64")

    def run_stub(self, args, **opts):
        self.assertTrue(opts["check"])
        self.assertEqual(opts["env"], {"PATH": "/usr/bin:/bin", "LC_ALL": "C"})
        self.assertEqual(opts["stdin"], subprocess.DEVNULL)
        if args[0] == "/usr/bin/readelf":
            out = readelf(read(args[-1]))
        else:
            self.assertEqual(args[0], self.tool)
            if args[1] == "--version":
                out = self.version
            else:
                path = args[-1]
                self.assertTrue(path.is_relative_to(self.tree))
                record = read(path)
                i = 1
                if args[i] == "--remove-rpath":
                    record["search"] = False
                    i += 1
                while i < len(args) - 1:
                    self.assertEqual(args[i], "--replace-needed")
                    old, new = args[i + 1:i + 3]
                    record["needed"][record["needed"].index(old)] = new
                    i += 3
                if not self.broken:
                    save(path, record)
                out = ""
        return subprocess.CompletedProcess(args, 0, out.encode(), b"")

    def prepare(self, target):
        self.target = target
        self.tree = self.root / ("tree ø % ' " + target)
        self.prefix = self.root / ("input-" + target)
        for name in (*identity.BINARIES, *elf.TEXT):
            file = self.tree / name
            file.parent.mkdir(parents=True, exist_ok=True)
            if name in elf.TEXT:
                file.write_bytes(b"#!/bin/sh\n")
            else:
                save(file, specimen(name, target))
            file.chmod(elf.TEXT.get(name, 0o755))
        for d in self.tree.rglob("*"):
            if d.is_dir():
                d.chmod(0o755)
        (self.prefix / SPAKE).parent.mkdir(parents=True)
        for name in (SPAKE, *("lib/" + abi(s) for s in LIBS)):
            file = self.prefix / name
            if name == "lib/libgmp.so.10":
                file.symlink_to("libgmp.so.10.5.0")
                file = file.with_name("libgmp.so.10.5.0")
            save(file, specimen(name, target))
            file.chmod(0o644)

    def stage(self):
        return elf.stage(self.tree, self.prefix, self.target, self.tool)

    def verify(self):
        return elf.verify(self.tree, self.target)

    def test_graph(self):
        for target in ("linux-x64", "linux-arm64"):
            if target != self.target:
                self.prepare(target)
            original = {f: f.read_bytes() for f in self.prefix.rglob("*") if f.is_file()}
            graph = self.stage()
            self.assertEqual(graph["glibc"], "2.38")
            self.assertEqual(graph["modules"], [SPAKE])
            self.assertEqual(graph["objects"][APP]["needed"], ["libc.so.6", "$ORIGIN/../lib/libgmp.so.10"])
            self.assertEqual(graph["objects"][APP]["version_files"]["libgmp.so.10"], "libgmp.so.10")
            self.assertIn("$ORIGIN/../../../libkrb5.so.3", graph["objects"][SPAKE]["needed"])
            self.assertIn("$ORIGIN/libgnutls.so.30", graph["objects"]["lib/libcurl.so.4"]["needed"])
            self.assertIn("$ORIGIN/../../lib/libcurl.so.4", graph["objects"][CORE + "git-remote-https"]["needed"])
            self.assertTrue(all(not f.is_symlink() and f.stat().st_mode & 0o777 == 0o755
                                for f in (self.tree / "lib").rglob("*")))
            self.assertEqual(original, {f: f.read_bytes() for f in original})
            self.tree = self.tree.rename(self.root / ("moved " + target))
            shutil.rmtree(self.prefix)
            self.assertEqual(graph, self.verify())

    def test_no_partial_output_on_failed_binding(self):
        initial = (self.tree / APP).read_bytes()
        self.version = "patchelf 0.18\n"
        with self.assertRaisesRegex(ValueError, "patchelf version"):
            self.stage()
        self.version = "patchelf 0.19.3\n"
        self.broken = True
        with self.assertRaisesRegex(ValueError, "RUNPATH|unbound"):
            self.stage()
        self.assertEqual((self.tree / APP).read_bytes(), initial)
        self.assertFalse((self.tree / "lib").exists())

    def test_exact_version_records(self):
        self.stage()
        app = self.tree / APP
        meta = read(app)
        edge = "$ORIGIN/../lib/libgmp.so.10"
        save(app, {**meta, "version_file": edge})
        objects = self.verify()["objects"]
        self.assertEqual(objects[APP]["version_files"]["libgmp.so.10"], edge)
        self.assertEqual(objects["lib/libgmp.so.10"]["soname"], "libgmp.so.10")
        for owner in ("$ORIGIN/libgmp.so.10", "$ORIGIN/../lib/../lib/libgmp.so.10", "libc.so.6"):
            save(app, {**meta, "version_file": owner})
            with self.assertRaisesRegex(ValueError, "version provider"):
                self.verify()

    def test_untrusted_files(self):
        alias = self.prefix / "lib/libgmp.so.10"
        alias.unlink()
        for target in (str(self.tree / APP), "../elsewhere", alias.name):
            alias.symlink_to(target)
            with self.assertRaisesRegex(ValueError, "escaped or cyclic"):
                self.stage()
            alias.unlink()
        with self.assertRaisesRegex(ValueError, "missing or unsafe"):
            self.stage()
        alias.symlink_to("libgmp.so.10.5.0")
        self.stage()
        for name in (SPAKE, "lib/libz.so.1", APP, SK, CORE + "git-submodule"):
            path = self.tree / name
            path.chmod(0o777)
            with self.assertRaisesRegex(ValueError, "mode"):
                self.verify()
            path.chmod(0o755)
            backup = path.rename(self.root / "backup")
            with self.assertRaisesRegex(ValueError, "missing or extra"):
                self.verify()
            for link in (path.symlink_to, path.hardlink_to):
                link(backup)
                with self.assertRaisesRegex(ValueError, "invalid file"):
                    self.verify()
                path.unlink()
            backup.rename(path)
        extra = self.tree / "lib/krb5/plugins/rogue.so"
        extra.write_bytes(b"ignored?")
        with self.assertRaisesRegex(ValueError, "missing or extra"):
            self.verify()
        extra.unlink()
        other = self.tree / "other"
        shutil.copyfile(self.tree / SK, other)
        with self.assertRaisesRegex(ValueError, "unaccounted ELF"):
            self.verify()
        other.unlink()
        (self.tree / "lib").chmod(0o777)
        with self.assertRaisesRegex(ValueError, "invalid runtime directory"):
            self.verify()

    def test_loader_and_abi_rejections(self):
        self.stage()
        for name, changes, reason in (
            (APP, dict(cpu=183), "wrong ELF machine"),
            (APP, dict(interp="/usr/lib/ld.so"), "interpreter"),
            (APP, dict(entry=7000), "entry point"),
            (APP, dict(stack=7), "executable stack"),
            (APP, dict(tags=[[0x7fffffff, 1]]), "dynamic tag"),
            (APP, dict(tags=[[30, 4]]), "dynamic flags"),
            (APP, dict(tags=[[5, 2048]]), "dynamic tag"),
            (APP, dict(search=True), "RUNPATH"),
            (APP, dict(glibc="PRIVATE"), "unsupported glibc"),
            (APP, dict(flags="WEAK"), "weak or ambiguous"),
            (APP, dict(version_file="/builder/libgmp.so.10"), "unexpected version provider"),
            (APP, dict(needed=["libc.so.6", "libgmp.so.10"]), "unbound"),
            (APP, dict(needed=["libc.so.6", "$ORIGIN/../../lib/libgmp.so.10"]), "escaped"),
            (APP, dict(needed=["libc.so.6", "libc.so.6"]), "duplicate NEEDED"),
            (SSH, dict(needed=["libc.so.6", "libgcc_s.so.1"]), "unexpected private"),
            (SK, dict(weak="-udev_enumerate_new"), "symbol binding"),
            (SK, dict(symbols=["cbor_load"]), "capability symbols"),
            (CORE + "git", dict(symbols=["EVP_PKEY_new"]), "OpenSSL"),
            (CORE + "git", dict(needed=["libc.so.6", "libcrypto.so.3"]), "unexpected private"),
            (SPAKE, dict(kind=2), "ELF type"),
            ("lib/libkrb5.so.3", dict(needed=["libc.so.6"]), "missing required dependency"),
            ("lib/libkrb5.so.3", dict(defaults=["/usr/lib/krb5/plugins"]), "module defaults"),
            ("lib/libz.so.1", dict(soname="libz.so.2"), "wrong SONAME"),
            ("lib/libp11-kit.so.0", dict(needed=["libc.so.6", "$ORIGIN/libp11-kit.so.0"]), "cycle"),
            ("lib/libgnutls.so.30", dict(needed=["libc.so.6", "/usr/lib/libnettle.so.8"]), "escaped"),
            ("lib/libgmp.so.10", dict(name="different ABI"), "unavailable ABI"),
            (CORE + "git-upload-pack", dict(glibc="2.14"), "inconsistent Git"),
        ):
            with self.subTest(name=name, changes=changes):
                path = self.tree / name
                original = read(path)
                save(path, {**original, **changes})
                with self.assertRaisesRegex(ValueError, reason):
                    self.verify()
                save(path, original)


if __name__ == "__main__":
    unittest.main()
