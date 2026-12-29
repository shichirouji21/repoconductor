"""Local format, resource bound and extraction tests. No payload is run."""

import gzip
import hashlib
import os
from pathlib import Path
import tarfile
import tempfile
import unittest
from unittest.mock import patch

import archives


def header(name, kind=tarfile.REGTYPE, mode=0o644, size=0, **fields):
    member = tarfile.TarInfo(name)
    member.type, member.mode, member.size = kind, mode, size
    for key, value in fields.items():
        setattr(member, key, value)
    return member.tobuf(tarfile.GNU_FORMAT, "ascii", "surrogateescape")


BASE = (header("bin", tarfile.DIRTYPE, 0o755)
        + header("bin/repoconductor", mode=0o755, size=1) + b"x" + bytes(511))
END = bytes(1024)
INVALID = (None, b"\xff", "", False, True, -1, 2**64, [], {}, 1.0,
           float("nan"), float("inf"), float("-inf"))


class ArchiveTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.parent = Path(private.name)
        self.root = self.parent / "stage"
        self.exe = self.root / "bin/repoconductor"
        self.exe.parent.mkdir(parents=True)
        self.exe.parent.chmod(0o755)
        self.exe.write_bytes(b"fixture")
        self.exe.chmod(0o755)
        self.archive = self.parent / "test.tar.gz"
        self.out = self.parent / "extracted"

    def reject(self, data, error=None):
        self.archive.write_bytes(data)
        with self.assertRaisesRegex(ValueError, error or "."):
            archives.unpack(self.archive, self.out, archives.digest(self.archive))
        self.assertFalse(self.out.exists())

    def test_round_trip(self):
        # Exercise multiple copy buffers, long file and directory names, empty
        # files and exact permissions under a restrictive umask.
        long_dir = "licenses/" + "a" * 100
        for directory in ("lib", "libexec", "licenses", long_dir):
            (self.root / directory).mkdir()
            (self.root / directory).chmod(0o755)
        payload = os.urandom(2**20 + 1) + bytes(2**20)
        for name, mode, data in (("libexec/helper", 0o755, payload),
                                 ("lib/empty", 0o644, b""),
                                 (long_dir + "/COPYING", 0o644, b"notice")):
            (self.root / name).write_bytes(data)
            (self.root / name).chmod(mode)
        expected = archives.inventory(self.root)
        self.assertEqual(expected["lib"], {"type": "dir", "mode": 0o755})
        self.assertEqual(expected["libexec/helper"], {
            "type": "file", "mode": 0o755, "size": len(payload),
            "sha256": hashlib.sha256(payload).hexdigest(),
        })
        self.assertEqual(archives.pack(self.root, self.archive, 123), expected)
        digest = hashlib.sha256(self.archive.read_bytes()).hexdigest()
        self.assertEqual(archives.digest(self.archive), digest)
        with tarfile.open(self.archive) as tar:
            self.assertEqual(tar.getnames(), list(expected))
            self.assertTrue(all(m.mtime == 123 and m.uid == m.gid == 0 for m in tar))
            self.assertEqual(tar.extractfile(long_dir + "/COPYING").read(), b"notice")
        os.utime(self.exe, (0, 0))
        other = self.parent / "other"
        archives.pack(self.root, other, 123)
        self.assertEqual(archives.digest(other), digest)
        old = os.umask(0o077)
        try:
            self.assertEqual(archives.unpack(self.archive, self.out, digest), expected)
        finally:
            os.umask(old)
        self.assertEqual(archives.inventory(self.out), expected)

    def test_ownership(self):
        for path in (self.archive, self.out):
            path.symlink_to(self.exe)
        with self.assertRaises(OSError):
            archives.pack(self.root, self.archive, 0)
        self.assertTrue(self.archive.is_symlink())
        self.archive.unlink()
        archives.pack(self.root, self.archive, 0)
        checksum = archives.digest(self.archive)
        with self.assertRaises(OSError):
            archives.unpack(self.archive, self.out, checksum)
        self.assertTrue(self.out.is_symlink())
        self.assertEqual(self.exe.read_bytes(), b"fixture")
        self.out.unlink()
        self.out.mkdir()
        old = self.out / "old"
        old.write_bytes(b"preserve")
        with self.assertRaises(OSError):
            archives.unpack(self.archive, self.out, checksum)
        self.assertEqual(old.read_bytes(), b"preserve")
        with self.assertRaises(ValueError):
            archives.pack(self.root, self.root / "inside", 0)
        self.assertFalse((self.root / "inside").exists())
        alias = self.parent / "STAGE"
        if alias.exists() and alias.samefile(self.root):
            with self.assertRaises(ValueError):
                archives.pack(self.root, alias / "inside", 0)
            self.assertFalse((self.root / "inside").exists())

    def test_invalid_inputs(self):
        for path in (*INVALID, 0):
            with self.subTest(path=path), self.assertRaises(ValueError):
                archives.inventory(path)
        for epoch in (*INVALID, 2**32, "0"):
            with self.subTest(epoch=epoch), self.assertRaises(ValueError):
                archives.pack(self.root, self.archive, epoch)
            self.assertFalse(self.archive.exists())
        archives.pack(self.root, self.archive, 0)
        for checksum in (*INVALID, 0, "F"*64, "0"*63, "0"*64 + "\n", "0"*64):
            with self.subTest(checksum=checksum), self.assertRaisesRegex(ValueError, "SHA-256"):
                archives.unpack(self.archive, self.out, checksum)
            self.assertFalse(self.out.exists())

    def test_reject_unsafe_source(self):
        bad = self.root / "bad"
        for create in (lambda: bad.symlink_to(self.exe), lambda: bad.hardlink_to(self.exe),
                       lambda: os.mkfifo(bad)):
            create()
            with self.assertRaises(ValueError):
                archives.pack(self.root, self.archive, 0)
            self.assertFalse(self.archive.exists())
            bad.unlink()
        for mode in (0o644, 0o777):
            with self.subTest(mode=mode):
                self.exe.chmod(mode)
                self.assertEqual(self.exe.stat().st_mode & 0o7777, mode)
                with self.assertRaises(ValueError):
                    archives.inventory(self.root)
        # A sandbox can mask special bits. Supply the metadata without
        # granting the fixture any special permission on disk.
        original = Path.lstat
        def metadata(path):
            info = original(path)
            if path == self.exe:
                return os.stat_result((0o104755, *info[1:]))
            return info
        with patch.object(Path, "lstat", metadata), self.assertRaises(ValueError):
            archives.inventory(self.root)
        self.exe.unlink()
        with self.assertRaises(ValueError):
            archives.pack(self.root, self.archive, 0)
        self.assertFalse(self.archive.exists())

    def test_require_payload_before_any_writes(self):
        self.exe.write_bytes(b"")
        with self.assertRaisesRegex(ValueError, "executable"):
            archives.pack(self.root, self.archive, 0)
        self.assertFalse(self.archive.exists())
        self.reject(gzip.compress(header("bin", tarfile.DIRTYPE, 0o755)
                                  + header("bin/repoconductor", mode=0o755) + END))
        self.archive.write_bytes(gzip.compress(BASE + END))
        with patch.object(archives, "_extract", side_effect=AssertionError("premature extraction")):
            with self.assertRaisesRegex(ValueError, "SHA-256"):
                archives.unpack(self.archive, self.out, "0" * 64)
        self.assertFalse(self.out.exists())

    def test_paths_and_metadata(self):
        sentinel = self.parent / "sentinel"
        sentinel.write_bytes(b"safe")
        for name in ("", ".", "..", "./next", "../sentinel", str(sentinel),
                     "bin//x", "bin/./x", "bin/../next", "missing/x", "bin/x/",
                     "bin/repoconductor/x", "x:y", "bin\\name", "a\nb", "\udcff",
                     "bin/repoconductor", "BIN/repoconductor", "BIN/other", "Bin",
                     "a"*256, "a"*1024, "../" + "x"*150):
            with self.subTest(name=name):
                self.reject(gzip.compress(BASE + header(name) + END))
        for kind in (tarfile.LNKTYPE, tarfile.SYMTYPE, tarfile.CHRTYPE, tarfile.BLKTYPE,
                     tarfile.FIFOTYPE, tarfile.GNUTYPE_SPARSE, tarfile.AREGTYPE,
                     tarfile.XHDTYPE, tarfile.XGLTYPE, tarfile.GNUTYPE_LONGLINK):
            with self.subTest(kind=kind):
                self.reject(gzip.compress(BASE + header("x", kind, linkname="../sentinel") + END))
        for item in (header("x", mode=0o777), header("x", mode=0o4644),
                     header("x", tarfile.DIRTYPE), header("x", tarfile.DIRTYPE, 0o755, 1),
                     header("x", uid=1), header("x", linkname="y"), header("x", mtime=-1),
                     header("x", size=-1), header("x", size=3 * 2**30 + 1),
                     header("x", tarfile.GNUTYPE_LONGNAME, size=2**40)):
            self.reject(gzip.compress(BASE + item + END))
        self.assertEqual(sentinel.read_bytes(), b"safe")

    def test_framing(self):
        raw = BASE + END
        valid = gzip.compress(raw)
        self.archive.write_bytes(valid)
        fresh = self.parent / "valid"
        archives.unpack(self.archive, fresh, archives.digest(self.archive))
        self.assertEqual((fresh / "bin/repoconductor").read_bytes(), b"x")
        comment = valid[:3] + b"\x10" + valid[4:10] + b"ignored\0" + valid[10:]
        for data in (b"", b"invalid", valid[:8], valid[:-1], valid + b"\0",
                     valid + gzip.compress(b""), valid[:-8] + bytes(8), comment):
            self.reject(data)
        for data in (END, raw[:-1], raw + bytes(512), raw + raw, raw + b"junk",
                     BASE + header("x", size=1) + b"xx" + bytes(510) + END,
                     BASE + b"?" + header("x")[1:] + END, BASE + header("x", size=5) + b"x"):
            self.reject(gzip.compress(data))

    def test_bounds(self):
        for limit in ("MAX_COMPRESSED", "MAX_CONTENT", "MAX_ENTRIES", "MAX_METADATA"):
            with self.subTest(limit=limit), patch.object(archives, limit, 1):
                with self.assertRaisesRegex(ValueError, "limit"):
                    archives.pack(self.root, self.archive, 0)
                self.assertFalse(self.archive.exists())
                data = gzip.compress(BASE + header("x", size=2) + bytes(512) + END)
                self.reject(data, "limit")
                self.archive.unlink()


if __name__ == "__main__":
    unittest.main()
