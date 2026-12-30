"""Private, inert source kit fixtures. No compiler or tested binary is executed."""

from copy import deepcopy
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import Mock, patch

import archives
import identity
import relink


class Workspaces(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.path = self.root / "relink"
        self.saved = self.root / "substitute"

    def make(self):
        self.path.mkdir(mode=0o700)
        (self.path/"data").write_bytes(b"fixture")
        return relink.snapshot(self.path)

    def test_move_preserves_first_identity_and_frees_the_name(self):
        parent = relink.directory(self.root)
        initial = self.make()
        relink.move(self.root, parent, initial, Mock())
        self.assertEqual(relink.snapshot(self.saved), initial)
        self.assertFalse(os.path.lexists(self.path))
        another = self.make()
        self.assertNotEqual(initial["root"], another["root"])
        self.assertNotEqual(initial["files"], another["files"])

    def test_wrong_owner_change_or_collision_never_overwrites(self):
        parent = relink.directory(self.root)
        initial = self.make()
        with self.assertRaisesRegex(ValueError, "parent"):
            relink.move(self.root, "a"*64, initial, Mock())
        for link in (False, True):
            if link:
                self.saved.symlink_to("missing")
            else:
                self.saved.mkdir()
            with self.assertRaisesRegex(ValueError, "occupied"):
                relink.move(self.root, parent, initial, Mock())
            self.assertEqual(relink.snapshot(self.path), initial)
            self.saved.unlink() if link else self.saved.rmdir()
        (self.path/"data").write_bytes(b"changed")
        with self.assertRaisesRegex(ValueError, "changed"):
            relink.move(self.root, parent, initial, Mock())
        self.assertFalse(self.saved.exists())

    def test_racing_destination_and_interrupt_after_move(self):
        parent = relink.directory(self.root)
        initial = self.make()
        original = relink.exclusive

        def collide(*args):
            self.saved.mkdir()
            original(*args)

        with patch.object(relink, "exclusive", collide), self.assertRaises(FileExistsError):
            relink.move(self.root, parent, initial, Mock())
        self.assertEqual(relink.snapshot(self.path), initial)
        self.assertFalse(list(self.saved.iterdir()))
        self.saved.rmdir()

        def completed(*args):
            original(*args)
            raise KeyboardInterrupt

        with patch.object(relink, "exclusive", completed), self.assertRaises(KeyboardInterrupt):
            relink.move(self.root, parent, initial, Mock())
        self.assertFalse(self.path.exists())
        self.assertEqual(relink.snapshot(self.saved), initial)

    def test_aliases_and_cross_tree_links_fail(self):
        self.make()
        link = self.path / "alias"
        for value in ("../outside", str(self.path/"data"), "alias", "missing"):
            link.symlink_to(value)
            with self.assertRaises((ValueError, OSError, RuntimeError)):
                relink.snapshot(self.path)
            link.unlink()
        os.link(self.path/"data",link)
        with self.assertRaisesRegex(ValueError, "shared"):
            relink.snapshot(self.path)

    def test_versioned_private_soname_is_not_a_kit_link(self):
        folder = self.path/"prefix/lib"
        folder.mkdir(parents=True)
        version = folder/"libgmp.so.10.5.0"
        version.write_bytes(b"fixture")
        for n in ("libgmp.so", "libgmp.so.10"):
            (folder/n).symlink_to(version.name)
        actual, record = relink.provider(self.path,"linux-arm64")
        self.assertEqual(actual,version)
        self.assertEqual(record["sha256"],archives.digest(version))
        for bad in ("/usr/lib/libgmp.so.10", "../lib/"+version.name, "libgmp.so.9"):
            (folder/"libgmp.so.10").unlink()
            (folder/"libgmp.so.10").symlink_to(bad)
            with self.assertRaises(ValueError):
                relink.provider(self.path,"linux-arm64")

    def test_linux_build_flags_checked_within_provider_receipt(self):
        image = dict(basename="libgmp.so.10.5.0", sha256="1"*64)
        prefix = self.path / "prefix"
        data = (f"run ./configure --prefix={prefix} --enable-shared --disable-static --with-pic "
                "--build=x86_64-pc-linux-gnu --enable-fat\nrun make -j4\nrun make install\n"
                f"library {image['basename']} {image['sha256']}\nrun make -j4\n").encode()
        observed = relink._log(data, self.root, "linux-x64", "relink", image)
        self.assertEqual(observed["lines"], [1,2,3,4])
        for bad in (data.replace(b" --enable-fat", b""), data.replace(b"run make -j4", b"missing", 1),
                    data.replace(b"run make install", b"run make -j4\nrun make install"), data + data):
            with self.assertRaises(ValueError):
                relink._log(bad,self.root,"linux-x64","relink",image)


def store(file, data):
    file.parent.mkdir(parents=True, exist_ok=True)
    file.write_bytes(data)
    return archives.digest(file)


class Pair(unittest.TestCase):
    def setUp(self):
        import hashlib
        import tarfile
        import io
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.root = Path(folder.name).resolve()
        self.tree = self.root / "kit"
        kit = self.tree / "licenses/source"
        self.tools = self.root / "tools"
        self.tools.mkdir()
        store(self.root/"scope.json", b"private")
        name = relink.gmp.SOURCE
        archive = kit/"archives"/name
        archive.parent.mkdir(parents=True)
        self.edits = {}
        with tarfile.open(archive, "w:xz") as tar:
            for i, key in enumerate(relink.EDITS):
                data = str(i).encode()
                self.edits[key] = (hashlib.sha256(data).hexdigest(), hashlib.sha256(data+b"!").hexdigest())
                header = tarfile.TarInfo("gmp-6.3.0/" + key)
                header.size = len(data)
                tar.addfile(header, io.BytesIO(data))
        pins = {name:dict(kind="native", sha256=archives.digest(archive))}
        self.enterContext(patch.object(relink.sources, "lock", return_value=pins))
        self.enterContext(patch.object(relink, "EDITS", self.edits))
        self.enterContext(patch.object(relink.rebuild, "RECIPES", ("rebuild.py",)))
        raw = Path(relink.__file__).with_name("rebuild.py").read_bytes()
        store(kit/"scripts/rebuild.py", raw)
        self.issued = []
        self.owner = Mock()
        self.owner.run.side_effect = self.invoke
        self.mode = "intact"

    def invoke(self, role, argv, cwd, out, env):
        # The recipe is an input to the verifier, never executed by this fixture.
        root = Path(argv[4])
        self.assertEqual(root, self.root / "relink")
        self.assertEqual(cwd, self.root)
        self.assertFalse(os.path.lexists(root))
        self.assertEqual(argv[-1], "--test-marker")
        self.assertEqual(argv[1], "-IB")
        self.assertEqual(sorted(env), ["HOME", "PATH", "TMPDIR"])
        root.mkdir(mode=0o700)
        self.issued.append(argv[3])
        if self.mode == "first-failure" or self.mode == "second-failure" and len(self.issued) == 2:
            raise OSError("fixture failure")
        if self.mode == "interrupted" and len(self.issued) == 2:
            raise KeyboardInterrupt
        for i,key in enumerate(self.edits):
            store(root/"integer/gmp-6.3.0"/key, str(i).encode()+b"!")
        if self.mode == "wrong-edit":
            store(root/"integer/gmp-6.3.0/version.c", b"bad")
        file = Path("archives")/relink.gmp.SOURCE
        store(root/"inputs"/file.name, (self.tree/"licenses/source"/file).read_bytes())
        lib = root/"prefix/lib/libgmp.10.dylib"
        contents = relink.gmp.MARK.encode()
        if self.mode == "other-library" and len(self.issued) == 2:
            contents += b"X"
        h = store(lib, contents)
        (lib.parent/"libgmp.dylib").symlink_to(lib.name)
        if self.mode == "shared" and len(self.issued) == 2:
            lib.unlink()
            os.link(self.root/"substitute/prefix/lib"/lib.name, lib)
        lines = [f"run ./configure --prefix={root}/prefix --enable-shared --disable-static --with-pic "
                 "--build=aarch64-apple-darwin", "run make -j4", "run make install",
                 f"library {lib.name} {h}", argv[3]]
        if self.mode == "bad-log":
            lines.pop(1)
        log = store(out, "\n".join(lines).encode())
        store(out.with_suffix(".log.json"), identity.encode(dict(exit=0, sha256=log)))
        return dict(pid=200+len(self.issued), owner=relink.digest([role,"start"]),
                    completion=relink.digest([role,"complete"]))

    def builds(self):
        return relink.build_pair(self.tree, self.root, self.tools, "macos-arm64", self.owner)

    def test_exact_bytes_from_distinct_fresh_workspaces(self):
        value = self.builds()
        self.assertEqual(self.issued, ["gmp", "relink"])
        x, y = relink.check_pair(self.root, "macos-arm64", value)
        self.assertFalse(x.samefile(y))
        self.assertEqual(x.read_bytes(), y.read_bytes())
        self.assertEqual(value["first"]["built"], value["moved"])
        self.assertNotEqual(value["first"]["scratch"], value["second"]["scratch"])
        self.assertEqual(value["original"], relink.snapshot(self.root/"substitute"))
        y.write_bytes(b"altered")
        with self.assertRaisesRegex(ValueError, "provider marker|changed independent"):
            relink.check_pair(self.root, "macos-arm64", value)

    def test_busy_or_unconfirmed_worker_blocks_move(self):
        self.owner.check.side_effect = [None, None, ValueError("unsettled")]
        with self.assertRaisesRegex(ValueError, "unsettled"):
            self.builds()
        self.assertEqual(self.issued, ["gmp"])
        self.assertFalse((self.root/"substitute").exists())

    def test_first_failure_no_second_action(self):
        self.mode = "first-failure"
        with self.assertRaises(OSError):
            self.builds()
        self.assertEqual(self.issued, ["gmp"])
        self.assertFalse((self.root/"substitute").exists())

    def test_second_interruption_keeps_both_trees(self):
        self.mode = "interrupted"
        with self.assertRaises(KeyboardInterrupt):
            self.builds()
        self.assertEqual(self.issued, ["gmp", "relink"])
        initial = identity.decode((self.root/"before-move.json").read_bytes())
        self.assertEqual(relink.snapshot(self.root/"substitute"),initial["tree"])
        self.assertTrue((self.root/"relink").is_dir())

    def test_wrong_edit(self):
        self.mode = "wrong-edit"
        with self.assertRaisesRegex(ValueError, "marker edit"):
            self.builds()

    def test_changed_log(self):
        self.mode = "bad-log"
        with self.assertRaisesRegex(ValueError, "GMP build command"):
            self.builds()

    def test_differing_provider_refused_before_any_launch(self):
        self.mode = "other-library"
        with self.assertRaisesRegex(ValueError, "different test providers"):
            self.builds()

    def test_shared_provider_refused_before_any_launch(self):
        self.mode = "shared"
        with self.assertRaisesRegex(ValueError, "shared"):
            self.builds()

    def test_replay_with_distinct_roles(self):
        result = self.builds()
        a, b = [result[key]["built"]["provider"] for key in ("first", "second")]
        files = {"licenses/source/archives/" + relink.gmp.SOURCE: dict(sha256=result["reviewed"]["inputs"][relink.gmp.SOURCE]),
                 "licenses/source/scripts/rebuild.py": dict(sha256=result["reviewed"]["recipes"]["rebuild.py"])}
        row = dict(target="macos-arm64", files=files)
        links = dict(binary="a"*64, map="b"*64, plan="c"*64)
        result["consumer"] = dict(**links, installed="d"*64, linked_from=b["identity"], supplied_from=a["identity"])
        end = result["second"]["end"]
        result["after"] = end + 3
        claim = dict(library="e"*64, replacement=a["sha256"], relinked="d"*64,
                     window=dict(scope=result["scope"], begin=end+1,end=end+2),
                     relink_inputs=dict(**links, recipe=result["reviewed"]["recipes"]["rebuild.py"], provider=b["sha256"]),
                     observations={k:dict(inputs=dict(proposed=a["sha256"]), observed=dict(private=a["sha256"]))
                                   for k in ("changed","relinked")})
        meta = dict(image=dict(image_sha256="d"*64), map=dict(sha256="b"*64))
        relink.validate(identity.decode(identity.encode(result)),row,claim,meta)
        for route,bad in (
            (["scope"],"f"*64), (["second","group_clear"],False), (["first","exit"],False),
            (["first","built","provider","identity"],b["identity"]), (["second","built","directory"],a["identity"]),
            (["moved_ns"],end), (["first","built","inputs"],{}),
            (["active_copy_source"],"relink"), (["consumer","supplied_from"],b["identity"]),
            (["consumer","linked_from"],a["identity"]), (["reviewed","recipes"],{}),
            (["second","built","provider","sha256"],"e"*64),
            (["second","log","lines"],[1,2,2,3]), (["after"],end)):
            variant = deepcopy(result)
            x = variant
            for key in route[:-1]:
                x = x[key]
            x[route[-1]] = bad
            with self.subTest(route=route), self.assertRaises(ValueError):
                relink.validate(variant,row,claim,meta)
