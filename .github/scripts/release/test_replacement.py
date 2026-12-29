"""Small linker metadata controls. The real provider check runs on each native target."""

from pathlib import Path
import tempfile
import unittest

import gmp
import replacement as check


def elf(name="__gmpn_mul", kind="FUNC", bind="GLOBAL", section="UND", version=""):
    return f"  17: 0000000000000000  0 {kind:6s} {bind} DEFAULT {section} {name}{version}"


MUL = "___gmpn_mul"
IMPORT = f"    (undefined) external {MUL} (from libgmp.10)"
EXPORT = f"000000000001c734 (__TEXT,__text) external {MUL}"


class Replacement(unittest.TestCase):
    def test_libtool_checks_the_actual_undefined_flag(self):
        driver = 'archive_cmds="$CC -dynamiclib $allow_undefined_flag"\nallow_undefined_flag=""\n'
        gmp.darwin_flags(driver)
        for flag in ("-flat_namespace", "-undefined suppress", "-undefined dynamic_lookup"):
            with self.assertRaisesRegex(ValueError, "permissive"):
                gmp.darwin_flags(driver.replace('=""', '="' + flag + '"'))
        with self.assertRaises(ValueError):
            gmp.darwin_flags('archive_cmds="from elsewhere"')

    def test_darwin_required_library_abi(self):
        actual = ("Load command 4\n    cmd LC_ID_DYLIB\n    cmdsize 64\n"
                  f"    name {gmp.DARWIN_LINK} (offset 24)\n"
                  "    current version 16.0.0\ncompatibility version 16.0.0\n")
        check.darwin_abi(actual)
        for bad in (actual.replace("16.0.0", "0.0.0", 1), actual.replace("compatibility", "other"),
                    actual + actual, actual.replace("LC_ID_DYLIB", "LC_LOAD_DYLIB"),
                    actual.replace("loader_path", "executable_path")):
            with self.assertRaisesRegex(ValueError, "GMP ABI"):
                check.darwin_abi(bad)

    def test_linux_type_and_owner(self):
        for kind in ("W", "V", "D", "B", "A", "i"):
            with self.subTest(kind=kind), self.assertRaises(ValueError):
                check.linux_symbols(" U __gmpn_mul", f"0001 {kind} __gmpn_mul")
        for library in (elf(section="9", bind="WEAK"), elf(section="9",kind="OBJECT"),
                        elf(section="9",bind="LOCAL"), elf(section="ABS"), elf()):
            with self.subTest(library=library), self.assertRaises(ValueError):
                check.linux_symbols(elf(), library)
        self.assertEqual(check.linux_symbols(elf(),elf(section="9")),["__gmpn_mul"])
        for request in (elf(bind="WEAK"), elf(section="5"), elf(kind="NOTYPE"),
                        elf(kind="OBJECT"), elf(kind="IFUNC")):
            with self.assertRaises(ValueError):
                check.linux_symbols(request, elf(section="5"))

    def test_linux_version_and_data(self):
        requirement = elf(version="@LIB_1 (2)")
        matching = elf(section="14", version="@@LIB_1")
        self.assertEqual(check.linux_symbols(requirement, matching), ["__gmpn_mul@LIB_1"])
        for wrong in [elf(section="2",version="@@LIB_2"), elf(section="2"), elf(version="@LIB_1")]:
            with self.assertRaises(ValueError):
                check.linux_symbols(requirement, wrong)
        with self.assertRaises(ValueError):
            check.linux_symbols(elf(), elf(section="2",version="@LIB_2"))
        data = elf("__gmp_version","OBJECT")
        self.assertEqual(check.linux_symbols(elf()+"\n"+data, matching+"\n"+elf("__gmp_version","OBJECT",section="7")),
                         ["__gmp_version","__gmpn_mul"])
        with self.assertRaises(ValueError):
            check.linux_symbols(elf()+"\n"+data, matching+"\n"+elf("__gmp_version",section="7"))

    def test_darwin_type_and_owner(self):
        self.assertEqual(check.darwin_symbols(IMPORT, EXPORT), [MUL])
        for bad in (EXPORT.replace("__TEXT,__text","__DATA,__data"),
                    EXPORT.replace("external","weak external"), EXPORT.replace("mul","mul_1")):
            with self.assertRaises(ValueError):
                check.darwin_symbols(IMPORT,bad)
        for bad in [IMPORT.replace("undefined","defined"), IMPORT.replace("external","weak external"),
                    IMPORT.replace("libgmp.10","libOther"), IMPORT+"\n"+EXPORT,
                    IMPORT+"\n(undefined) external _other (dynamically looked up)"]:
            with self.assertRaises(ValueError):
                check.darwin_symbols(bad,EXPORT)
        data = "___gmp_version"
        self.assertEqual(check.darwin_symbols(IMPORT+"\n"+IMPORT.replace(MUL,data),
                         EXPORT+"\n"+EXPORT.replace(MUL,data).replace("__TEXT,__text","__DATA_CONST,__const")),
                         [data,MUL])

    def test_darwin_load_kind(self):
        records = "Load command 3\n      cmd LC_LOAD_DYLIB\n    name " + gmp.DARWIN_LINK + " (offset 24)\n"
        check.darwin_loads(records, "MH_MAGIC_64 ARM64 EXECUTE DYLDLINK TWOLEVEL PIE")
        for bad in [records+records, records.replace("LC_LOAD_DYLIB","LC_LOAD_WEAK_DYLIB"),
                    records.replace("LC_LOAD_DYLIB","LC_REEXPORT_DYLIB"),
                    records.replace(gmp.DARWIN_LINK,"/tmp/libgmp.10.dylib")]:
            with self.assertRaises(ValueError):
                check.darwin_loads(bad,"MH_MAGIC_64 ARM64 EXECUTE DYLDLINK TWOLEVEL PIE")
        for bad in ("", "TWOLEVEL FORCE_FLAT", "NOTTWOLEVEL"):
            with self.assertRaises(ValueError):
                check.darwin_loads(records,bad)

    def test_unrelated_data_is_not_an_import(self):
        actual = elf(section="10") + "\n" + elf("__gmpn_cpuvec", "OBJECT", section="9")
        self.assertEqual(check.linux_symbols(elf(), actual), ["__gmpn_mul"])
        with self.assertRaises(ValueError):
            check.linux_symbols(elf("__gmpn_cpuvec", "OBJECT") + "\n" + elf(), actual)

    def test_loader_failures_have_a_specific_cause(self):
        samples = (
            ("linux-arm64", 127, False, "error while loading shared libraries: /tree/lib/libgmp.so.10: "
             "cannot open shared object file: No such file or directory"),
            ("linux-x64", 127, True, "symbol lookup error: /tree/bin/repoconductor: undefined symbol: __gmpn_mul"),
            ("macos-arm64", -6, False, "dyld[19]: Library not loaded: " + gmp.DARWIN_LINK +
             "\n  Reason: tried: '/tree/lib/libgmp.10.dylib' (no such file)"),
            ("macos-arm64", -6, True, "dyld[19]: Symbol not found: ___gmpn_mul\n"
             "  Expected in: /tree/lib/libgmp.10.dylib"),
        )
        for target, code, present, diagnostic in samples:
            check.loader_error(target, code, present, diagnostic)
            for status, error in ((0, diagnostic), (code, "not installed"),
                                   (code, diagnostic.replace("gmp", "other")),
                                   (code, diagnostic + gmp.MARK)):
                with self.subTest(error=error), self.assertRaises(ValueError):
                    check.loader_error(target, status, present, error)

    def test_competing_member(self):
        lib = Path("/private/probe/lib/libgmp.dylib")
        data = b"libHSghc-bignum-1.3-abcd.a(gmp_wrappers.o)\n" + bytes(lib) + b"\n"
        self.assertEqual(check.link_map(data,lib),["gmp_wrappers.o"])
        for bad in (data + b"libHSghc-bignum-1.3-abcd.a(add_n.o)", data + b"libgmp.a(add.o)",
                    data.replace(b"libgmp.dylib",b"libgmp.dylib.other")):
            with self.assertRaises(ValueError):
                check.link_map(bad,lib)



class Ownership(unittest.TestCase):
    def test_owner_and_competition(self):
        library = "lib/libgmp.so.10"
        binary = "bin/repoconductor"
        exports = elf(section="4", version="@@LIB_1") + "\n" + elf("__gmpn_bases", "OBJECT", section="15")
        metadata = ("  0x0010: Version: 1  File: libgmp.so.10  Cnt: 1\n"
                    "  0x0020:   Name: LIB_1 Flags: none  Version: 3\n")
        imports = elf(version="@LIB_1 (3)")
        program = metadata + imports
        edges = {binary: ["libgmp.so.10"], library: ["libc.so.6"], "lib/other": ["libc.so.6"]}

        def verify(app=program, lib=exports, other=""):
            return check.providers({binary: app, library: lib, "lib/other": other}, edges, {})

        self.assertEqual(verify()[binary], ["__gmpn_mul@LIB_1"])
        for bad in (program.replace("(3)", "(2)"), program.replace("libgmp.so.10", "libc.so.6"),
                    program.replace("libgmp.so.10", "/alt/libgmp.so.10"), program + "\n" + imports,
                    program.replace("LIB_1 Flags", "LIB_2 Flags"), program.replace("DEFAULT", "HIDDEN")):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                verify(bad)
        for bad in (elf(section="7"), elf(section="1", bind="WEAK"),
                    elf("__gmpn_bases", "OBJECT", section="15")):
            with self.assertRaises(ValueError):
                verify(other=bad)
        with self.assertRaises(ValueError):
            verify(lib=exports + "\n" + exports)
        with self.assertRaises(ValueError):
            verify(lib=exports.replace("FUNC", "OBJECT"))

    def test_required_abi_on_non_dashboard_consumers(self):
        app, tls, provider = "bin/repoconductor", "lib/tls", "lib/libgmp.so.10"
        paths = {app: [gmp.LINUX_LINK], tls: ["$ORIGIN/libgmp.so.10"], provider: []}
        sources = {app: elf(), tls: elf("__gmpz_init"),
                   provider: elf(section="5") + "\n" + elf("__gmpz_init", section="6")}
        self.assertEqual(check.providers(sources, paths, {})[tls], ["__gmpz_init"])
        for wrong in (elf("__gmpz_init", bind="WEAK"), elf("__gmpz_other")):
            with self.assertRaises(ValueError):
                check.providers(sources | {tls: wrong}, paths, {})
        with self.assertRaises(ValueError):
            check.providers(sources, paths | {tls: []}, {})


if __name__ == "__main__":
    unittest.main()
