"""Small synthetic source, compiler, linker and API records. No native code."""
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import idn


class IdnTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()

    def test_selected_sources_and_change(self):
        source, work = self.root / "source", self.root / "work"
        data = {n: b"fixture\n" for n in idn.INPUTS}
        data["lib/lookup.c"] = b"line\n" * 100
        version = b"keep\n#include <version-etc.h>\t/* version_etc_copyright */\nkeep\n"
        data["lib/version.c"] = version
        data["lib/idn2.h.in"] = b"@VERSION@ @NUMBER_VERSION@ @MAJOR_VERSION@ @MINOR_VERSION@ @PATCH_VERSION@"
        data["lib/idn2.h"] = b"2.3.8 0x02030008 2 3 8"
        data["libidn2.pc.in"] = (b"@prefix@ @exec_prefix@ @includedir@ @libdir@ @PACKAGE_VERSION@ "
                                  b"@LTLIBICONV@ @LTLIBUNISTRING@")
        for name, raw in data.items():
            dest = source / name
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(raw)
        with self.assertRaisesRegex(ValueError, "wrong libidn2 inputs"):
            idn.prepare(source, work, self.root)
        hashes = {n: idn.digest(raw) for n, raw in data.items()}
        changed = (b"keep\n/* Modified for RepoConductor, 2026-12-29. "
                   b"Omit the unused version-etc declaration. */\nkeep\n")
        with patch.multiple(idn, INPUT_DIGEST=idn.digest(json.dumps(hashes, sort_keys=True).encode()),
                            COPIED=idn.digest(b"line\n" * 55), VERSION_BEFORE=idn.digest(version),
                            VERSION_AFTER=idn.digest(changed)):
            idn.prepare(source, work, self.root)
            self.assertEqual((work / "version.c").read_bytes(), changed)
            self.assertEqual((source / "lib/version.c").read_bytes(), version)
            self.assertEqual((work / "idn2.h").read_bytes(), data["lib/idn2.h"])
            self.assertNotIn("version-etc.h", {f.name for f in work.iterdir()})
            self.assertIn(b"HAVE_LIBUNISTRING 1", (work / "config.h").read_bytes())
            proof = json.loads((work / "inputs.json").read_bytes())
            self.assertEqual(proof["sources"], hashes)
            self.assertIn("c_strncasecmp", proof["copied"]["routines"])
            for name in ("lib/lookup.c", "lib/version.c", "lib/idn2.map", "lib/Idna2008.txt",
                         "lib/tr46map_data.c", "lib/idn2.h.in", "lib/data.c"):
                path = source / name
                path.write_bytes(b"changed")
                with self.assertRaisesRegex(ValueError, "wrong libidn2 inputs"):
                    idn.prepare(source, work, self.root)
                path.write_bytes(data[name])

    def test_private_header_records(self):
        work, include = self.root / "work", self.root / "prefix/include"
        work.mkdir()
        (include / "unistring").mkdir(parents=True)
        paths = []
        for header in ("uniconv.h", "unictype.h", "uninorm.h", "unistr.h", "unitypes.h",
                       "unistring/localcharset.h"):
            (include / header).write_bytes(b"fixture")
            paths.append(str(include / header))
        for name in idn.COMPILED + ["config.h"]:
            (work / name).write_bytes(b"file")
        for unit in idn.UNITS:
            deps = f"{unit}.o: {unit}.c ./config.h " + " ".join(paths)
            if unit == "tr46map":
                deps += " tr46map_data.c"
            (work / (unit + ".d")).write_text(deps)
        with patch.object(idn, "LOCALE_HEADER", idn.digest(b"fixture")):
            self.assertEqual(len(idn.check_headers(work, include)), 6)
            (work / "version-etc.h").write_bytes(b"rogue")
            deps = work / "version.d"
            deps.write_text(deps.read_text() + " version-etc.h")
            with self.assertRaisesRegex(ValueError, "unreviewed header"):
                idn.check_headers(work, include)

    def test_map_rejects_unexpected_inclusions(self):
        private = self.root / "libunistring.so.5"
        units = ("idna lookup decode register bidi version error punycode free data "
                 "tr46map tables context").split()
        loads = ["/usr/lib/gcc/x86_64-linux-gnu/13/../../../x86_64-linux-gnu/crti.o",
                 *(s + ".o" for s in units), str(private), "/lib/x86_64-linux-gnu/libc.so.6"]
        text = "Linker script and memory map\n" + "".join("LOAD " + p + "\n" for p in loads)
        self.assertEqual(idn.audit_map(text, private), loads)
        with patch.object(idn, "link_map", return_value=loads):
            with self.assertRaisesRegex(ValueError, "unwanted libgnu contribution accepted"):
                idn.audit_map(text, private)
        for extra in ("LOAD ../gl/.libs/libgnu.a\n", "LOAD version-etc.o\n",
                      "LOAD /usr/lib/libunistring.so.5\n", "LOAD /usr/lib/strverscmp.o\n",
                      "LOAD data.o\n", "   .text 0x100 0x30 version-etc.o\n",
                      "   .text 0x100 0x30 /tmp/other.a(progname.o)\n",
                      "   .text 0x100 0x30 ../gl/.libs/libgnu.a(version-etc.o)\n"):
            with self.subTest(extra=extra), self.assertRaises(ValueError):
                idn.link_map(text + extra, private)
        for missing in ("lookup.o", "context.o", str(private)):
            with self.assertRaisesRegex(ValueError, "incorrect libidn2 object"):
                idn.link_map(text.replace("LOAD " + missing, "SKIP"), private)

    def test_abi(self):
        exports = [f"  9: 000000 12 FUNC GLOBAL DEFAULT 10 {name}@@{version}"
                   for version, functions in idn.VERSIONS.items() for name in functions]
        self.assertEqual(len(exports), 23)
        imports = [f"  5: 000000 0 FUNC GLOBAL DEFAULT UND {name}" for name in (
            "strverscmp@GLIBC_2.2.5", "strchrnul@GLIBC_2.17", "locale_charset", "u8_to_u32", "u32_normalize")]
        text = "\n".join([" (NEEDED) [libunistring.so.5]", " (NEEDED) [libc.so.6]",
                          " (SONAME) [libidn2.so.0]", *exports, *imports])
        self.assertEqual(len(idn.check_abi(text)), 23)
        final = text.replace("libunistring.so.5", "$ORIGIN/libunistring.so.5")
        idn.check_abi(final, bound=True)
        for bad in (text.replace("IDN2_2.3.5", "IDN2_0.0.0"), text.replace("FUNC", "OBJECT", 1),
                    text.replace(exports[0], ""), text.replace("GLOBAL", "WEAK", 1),
                    text.replace("strverscmp", "rpl_strverscmp"), text.replace("locale_charset", "other"),
                    text + "\n (NEEDED) [libother.so]", text + "\n (RUNPATH) [/builder]",
                    text + "\n" + exports[0], final):
            with self.assertRaises(ValueError):
                idn.check_abi(bad)

    def test_kerberos_selection(self):
        flags = ("STRPTIME", "GETOPT", "GETOPT_LONG", "UNISTD_H", "MKSTEMP")
        values = {k: f"#define HAVE_{k} 1" for k in flags}
        config = "\n".join(values.values())
        makefile = "\n".join(f"{key}{suffix}= " for key in ("GETOPT", "GETOPT_LONG", "MKSTEMP")
                             for suffix in ("_OBJ", "_ST_OBJ"))
        links = [f" FUNC GLOBAL DEFAULT UND {name}@GLIBC_2.17"
                 for name in ("strptime", "getopt", "getopt_long", "mkstemp64")]
        args = [config, makefile, "plugins.so bcmp.so", "str_conv.so",
                "str_conv.so.o: str_conv.c ../../../include/autoconf.h", "\n".join(links), links[0]]
        idn.check_kerberos(*args)
        for index, value in (
            *((0, config.replace(line, "")) for line in values.values()),
            (1, makefile.replace("GETOPT_OBJ= ", "GETOPT_OBJ= getopt.o")),
            (2, "plugins.so getopt_long.so"), (2, "plugins.so mkstemp.so"),
            (3, "str_conv.so strptime.so"), (4, args[4] + " strptime.c"),
            (5, args[5].replace("GLOBAL", "WEAK")), (6, args[6] + "\n k5_getopt_long"),
            (6, args[6].replace("strptime", "my_strptime")), (6, ""),
        ):
            with self.subTest(index=index, value=value), self.assertRaises(ValueError):
                idn.check_kerberos(*args[:index], value, *args[index + 1:])

    def test_offline_vectors(self):
        def version(req):
            return None if req == b"2.3.10" else b"2.3.8"

        def convert(kind, data, flags):
            if kind == "idn2_to_unicode_8z8z":
                return 0, "bücher.example".encode()
            if flags == 12:
                return -209, None
            if len(data) == 64:
                return -206, None
            if data.startswith(b"\xcc"):
                return -303, None
            if b"\xc1" in data:
                return -200, None
            if data.startswith(b"fa"):
                return 0, b"fass.example" if flags == 4 else b"xn--fa-hia.example"
            return 0, b"xn--bcher-kva.example"

        self.assertEqual(idn.vectors(version, convert), 10)
        with self.assertRaisesRegex(ValueError, "version comparison"):
            idn.vectors(lambda req: b"2.3.8", convert)
        with self.assertRaisesRegex(ValueError, "lookup fixture"):
            idn.vectors(version, lambda *args: (0, b"example"))


if __name__ == "__main__":
    unittest.main()
