"""Supply-chain evidence independent of upstream package build scripts."""

import hashlib
import io
import json
from pathlib import Path
import tarfile
import tempfile
import unittest
from unittest.mock import patch

import materials
import provenance


class Materials(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()

    def make_source(self, blob=b"Copyright upstream\n"):
        p = self.root / "source.tar.gz"
        with tarfile.open(p, "w:gz") as archive:
            for name in ("module/LICENSE", "module/alias", "module/unchosen.c"):
                item = tarfile.TarInfo(name)
                if name.endswith("/alias"):
                    item.type = tarfile.LNKTYPE
                    item.linkname = "module/LICENSE"
                    archive.addfile(item)
                else:
                    item.size = len(blob)
                    archive.addfile(item, io.BytesIO(blob))
        return p, hashlib.sha256(p.read_bytes()).hexdigest()

    def test_selected_and_redistributed_source(self):
        path, digest = self.make_source()
        output = self.root / "picked"
        output.mkdir()
        result = materials.selection(path, digest, output, {"module/LICENSE", "module/alias"})
        self.assertEqual(len(result), 2)
        self.assertEqual((output / "module/alias").read_bytes(), b"Copyright upstream\n")
        self.assertFalse((output / "module/unchosen.c").exists())
        self.assertEqual((output / "module/alias").stat().st_nlink, 1)
        with self.assertRaisesRegex(ValueError, "missing"):
            materials.selection(path, digest, output, {"module/not-present"})
        with self.assertRaisesRegex(ValueError, "unsafe"):
            materials.selection(path, digest, output, {"../module/file"})
        with self.assertRaisesRegex(ValueError, "source digest"):
            materials.selection(path, "a"*64, output, {"module/not-present"})

    def test_either_qualified_owner_missing(self):
        rows = materials.tables()
        for package, path in (("hashable", "xxHash-0.8.3/xxhash.h"), ("rts", "xxhash.h")):
            old = rows["embedded"][package]["files"].pop(path)
            with self.assertRaisesRegex(ValueError, "xxHash"):
                provenance.owners(rows)
            rows["embedded"][package]["files"][path] = old

    def test_direct_passage_omission(self):
        source = b"prefix\nComplete notice\nsecond line\nmore material\n"
        text = b"file.c lines 2-3\nComplete notice\nsecond line\n"
        provenance.passage(text, source, "file.c", (2,3))
        for bad in (text.replace(b"notice", b"edited"), text.replace(b"second line", b""),
                    b"file.c lines 2-3\n", b"", b"\xff", text.replace(b"file.c", b"other.c")):
            with self.assertRaisesRegex(ValueError, "credit"):
                provenance.passage(bad, source, "file.c", (2,3))

    def test_untrusted_terms_and_source_only(self):
        tables = materials.tables()
        for key in ("terms", "source_only"):
            row = tables["native"]["git"]
            before = row[key]
            row[key] = "altered" if key=="terms" else []
            if before == row[key]:
                row[key] = ["COPYING"]
            with self.assertRaisesRegex(ValueError, "terms or classification"):
                provenance.decisions(tables)
            row[key] = before
        provenance.decisions(tables)

    def test_joint_omissions_and_role(self):
        tables = materials.tables()
        for key, name in (("native", "gmp"), ("embedded","template-haskell"), ("references","highwayhash")):
            group = tables[key] if key != "references" else tables[key]["origins"]
            saved = group.pop(name)
            with self.assertRaisesRegex(ValueError, "terms or classification"):
                provenance.decisions(tables)
            group[name] = saved
        tables["embedded"]["rts"]["role"] = "Build only"
        with self.assertRaisesRegex(ValueError, "terms or classification"):
            provenance.decisions(tables)


if __name__ == "__main__":
    unittest.main()
