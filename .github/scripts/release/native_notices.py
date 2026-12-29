"""Reconcile native notices against authenticated, unmodified source trees.

The inputs include unlinked variants, generators and source-only material.
This records notices and source identities. Determining the actual objects,
modifications, redistribution route and replacement kit is a separate check.
"""

import hashlib
import json
from pathlib import Path
import re
import stat

import targets

LOCK = Path(__file__).with_name("sources.json")
REGISTRY = Path(__file__).with_name("native_components.json")
COMMON = {"git", "gmp", "toybox", "openssh", "openssl", "libcbor", "libfido2"}

# Each tuple names complete notice documents, source directories and further
# source inputs to bind. "." selects only immediate files. Expand directories
# independently of the manifest so a missing entry cannot silently disappear.
RULES = {
    "git": ("COPYING LGPL-2.1 reftable/LICENSE sha1dc/LICENSE.txt contrib/subtree/COPYING "
            "t/unit-tests/clar/COPYING tools/update-unicode/README",
            ". block-sha1 builtin compat compiler-tricks ewah negotiator odb refs reftable sha1 "
            "sha1dc sha256 templates trace2 xdiff",
            "templates/description templates/info/exclude tools/update-unicode/update_unicode.sh "
            "unicode-width.h exec-cmd.c connect.c git-sh-setup.sh git-sh-i18n.sh git-submodule.sh "
            "git-merge-one-file.sh git-merge-octopus.sh git-merge-resolve.sh"),
    "gmp": ("AUTHORS COPYING COPYINGv2 COPYINGv3 COPYING.LESSERv3 README",
            ". mpf mpn mpq mpz printf rand scanf", "mpn/arm64/aors_n.asm mpn/x86_64/aors_n.asm"),
    "toybox": ("LICENSE", ". lib scripts",
               "toys/posix/basename.c toys/posix/cat.c toys/posix/rm.c toys/posix/rmdir.c "
               "toys/posix/sed.c toys/posix/uname.c"),
    "openssh": ("LICENCE CREDITS", ". openbsd-compat",
                "readconf.c ssh.c ssh-sk.c ssh-keysign.c ssh-sk-client.c sshconnect2.c umac128.c"),
    "openssl": ("LICENSE.txt AUTHORS.md ACKNOWLEDGEMENTS.md external/perl/Text-Template-1.56/LICENSE",
                "crypto include providers engines ssl util", "crypto/perlasm/arm-xlate.pl "
                "crypto/perlasm/x86_64-xlate.pl"),
    "libcbor": ("LICENSE.md", "src", "src/cbor.h"),
    "libfido2": ("LICENSE", "src openbsd-compat", ""),
    "curl": ("COPYING docs/THANKS", "lib include", "lib/vtls/vtls.c lib/vtls/gtls.c"),
    "eudev": ("COPYING LICENSES/README.md LICENSES/CC0-1.0.txt LICENSES/BSD-3-Clause.txt "
              "LICENSES/GPL-2.0-or-later.txt LICENSES/LGPL-2.0-or-later.txt "
              "LICENSES/LGPL-2.1-or-later.txt LICENSES/Linux-syscall-note.txt "
              "LICENSES/MIT.txt LICENSES/murmurhash2-public-domain.txt",
              "src/include src/libudev src/shared", "src/libudev/libudev.h src/libudev/libudev-enumerate.c"),
    "expat": ("COPYING AUTHORS", "lib gennmtab", "lib/xmltok.c"),
    "gnutls": ("COPYING COPYING.LESSERv2 AUTHORS THANKS lib/accelerated/x86/license.txt "
               "lib/crau/LICENSE lib/inih/LICENSE.txt doc/examples/tlsproxy/LICENSE",
               "lib gl", "README.md lib/accelerated/aarch64/Makefile.am lib/accelerated/x86/Makefile.am"),
    "keyutils": ("LICENCE.GPL LICENCE.LGPL", ".", "keyutils.h"),
    "krb5": ("NOTICE src/lib/gssapi/LICENSE src/lib/krb5/unicode/UCD-Terms src/plugins/preauth/spake/AUTHORS",
             "src/lib src/include src/util src/plugins",
             "src/lib/krb5/unicode/UnicodeData.txt src/lib/krb5/unicode/CompositionExclusions.txt "
             "src/lib/krb5/unicode/Makefile.in src/lib/krb5/unicode/ucdata/uctable.h "
             "src/lib/krb5/unicode/ucdata/ucgendat.c src/include/k5-queue.h"),
    "libffi": ("LICENSE LICENSE-BUILDTOOLS", "src include",
               "src/aarch64/ffi.c src/x86/ffi64.c src/dlmalloc.c"),
    "libidn2": ("AUTHORS COPYING COPYINGv2 COPYING.LESSERv3 COPYING.unicode",
                "lib gl unistring", "README.md lib/DerivedNormalizationProps.txt "
                "lib/Idna2008.txt lib/IdnaMappingTable.txt lib/Makefile.am lib/gendata.c lib/gentr46map.c "
                "lib/tr46map_data.c gl/progname.c gl/version-etc.c"),
    "libpsl": ("AUTHORS LICENSE src/LICENSE.chromium", "src include", "src/psl-make-dafsa"),
    "libtasn1": ("AUTHORS COPYING COPYING.LESSERv2 THANKS", "lib", "README.md"),
    "libunistring": ("AUTHORS COPYING COPYING.LIB THANKS", "lib",
                     "README tests/uniname/UnicodeData.txt lib/uniname/gen-uninames.lisp"),
    "nettle": ("AUTHORS COPYINGv2 COPYINGv3 COPYING.LESSERv3", ". arm64 x86_64", "nettle.texinfo"),
    "nghttp2": ("AUTHORS COPYING doc/_exts/rubydomain/LICENSE.rubydomain tests/munit/COPYING "
                "third-party/mruby/LICENSE third-party/mruby/AUTHORS "
                "third-party/mruby/mrbgems/mruby-set/LICENSE", "lib", ""),
    "p11-kit": ("AUTHORS COPYING", "common p11-kit subprojects/pkcs11-json",
                "subprojects/pkcs11-json/generated/pkcs11.json subprojects/pkcs11-json/README.md "
                "subprojects/pkcs11-json/meson.build p11-kit/gen-pkcs11-gnu.sh"),
    "psl": ("LICENSE", "", "public_suffix_list.dat"),
    "zlib": ("LICENSE contrib/dotzlib/LICENSE_1_0.txt contrib/minizip/LICENSE.Info-Zip", ".", ""),
}

# Exact inclusive line ranges, including imported blocks away from the head
# of a file and terms stated in upstream manuals rather than source headers.
EXCERPTS = {
    "git": {"compat/obstack.c": [(1, 18)], "compat/obstack.h": [(1, 18)],
            "compat/regex/regcomp.c": [(1, 18)], "ewah/ewah_bitmap.c": [(1, 18)],
            "list.h": [(1, 23)], "sh-i18n--envsubst.c": [(1, 50)], "utf8.c": [(7, 7)],
            "versioncmp.c": [(9, 14)], "xdiff/xdiff.h": [(1, 21)], "xdiff/xhistogram.c": [(1, 42)]},
    "openssh": {"umac.c": [(1, 23)], "libcrux-mlkem-mldsa.c": [(1, 16)],
                "libcrux_internal.h": [(1, 27), *[(i, i + 12) for i in
                    (613, 3997, 8540, 9014, 15740, 15867, 20511, 20684, 20872, 21045)]]},
    "libfido2": {"src/hid_linux.c": [(1, 6)], "src/hid_osx.c": [(1, 6)],
                 "src/nfc_linux.c": [(1, 6)], "openbsd-compat/explicit_bzero.c": [(1, 6)]},
    "eudev": {"src/shared/utf8.c": [(1, 42)], "src/shared/MurmurHash2.c": [(1, 3)],
              "src/shared/siphash24.c": [(1, 16)]},
    "gnutls": {"README.md": [(181, 205)],
               "lib/accelerated/aarch64/elf/sha256-armv8.S": [(1, 54)],
               "lib/accelerated/aarch64/elf/sha512-armv8.S": [(1, 54)]},
    "keyutils": {"keyutils.c": [(1, 10)]},
    "krb5": {"src/lib/krb5/krb/deltat.c": [(1, 35)],
             "src/lib/krb5/krb/strptime.c": [(1, 36)]},
    "libidn2": {"README.md": [(43, 64)], "lib/Idna2008.txt": [(1, 12)],
                "lib/DerivedNormalizationProps.txt": [(1, 8)], "lib/IdnaMappingTable.txt": [(1, 10)]},
    "libpsl": {"src/lookup_string_in_fixed_set.c": [(1, 6)], "src/psl-make-dafsa": [(2, 4)],
               "src/psl.c": [(341, 376), (1661, 1665)]},
    "libtasn1": {"README.md": [(5, 24)], "lib/ASN1.c": [(1, 35)]},
    "libunistring": {"README": [(45, 66)], "lib/uniname/uninames.h": [(1, 29)]},
    "nettle": {"nettle.texinfo": [(186, 200)]},
    "p11-kit": {"common/pkcs11.h": [(1, 13)], "common/base64.c": [(1, 41)],
                "subprojects/pkcs11-json/gen.py": [(3, 5)],
                "p11-kit/gen-wrappers.py": [(3, 5)], "p11-kit/gen-fixed-closures.py": [(3, 5)]},
    "psl": {"public_suffix_list.dat": [(1, 8)]},
}

SUFFIXES = (".c", ".h", ".S", ".s", ".inc", ".asm", ".m4", ".py", ".pl", ".pm",
            ".sh", ".sample", ".lisp", ".l", ".y", ".in", ".am", ".cpp", ".cc", ".hpp")
COMMENTS = re.compile(rb"^[ \t]*/\*.*?\*/|(?:^[ \t]*(?://|(?:#+|C)(?=[ \t\r\n])|dnl\b|;|@ )[^\n]*\n)+",
                      re.M | re.S)
ATTRIBUTION = re.compile(rb"copyright|spdx-|public domain|licen[cs]e|permission to|all rights reserved|"
                         rb"adapted from|derived from|written by|copied from|originally from", re.I)


def _check(ok, error):
    if not ok:
        raise ValueError(error)


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _dir(path):
    _check(isinstance(path, Path) and stat.S_ISDIR(path.lstat().st_mode),
           "expected a real native source or notice directory")
    return path


def _read(root, name):
    *parents, filename = name.split("/")
    for parent in parents:
        root = _dir(root / parent)
    path = root / filename
    info = path.lstat()
    _check(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and info.st_size <= 16 << 20,
           f"invalid native notice input {name}")
    return path.read_bytes()


def _json(path):
    def unique(pairs):
        obj = dict(pairs)
        _check(len(obj) == len(pairs), "duplicate native notice key")
        return obj

    data = json.loads(_read(_dir(path.parent), path.name).decode(), object_pairs_hook=unique)
    _check(type(data) is dict and all(type(v) is dict for v in data.values()), "invalid native registry")
    return data


def _policy():
    lock, reviewed = _json(LOCK), _json(REGISTRY)
    _check(reviewed.keys() == RULES.keys(), "unexpected native component set")
    remaining = {key for key, pin in lock.items() if pin.get("kind") == "native"}
    for name, row in reviewed.items():
        archive = row.get("archive")
        _check(type(archive) is str and archive in remaining and
               (archive == "psl.tar.gz" if name == "psl" else
                re.fullmatch(re.escape(name) + r"-[0-9][0-9.p]*\.tar\.(gz|xz|bz2)", archive)),
               f"unexpected native source for {name}")
        remaining.remove(archive)
        _check(row.get("scope") == ("all" if name in COMMON else "linux") and type(row.get("sha256")) is str
               and re.fullmatch("[a-f0-9]{64}", row["sha256"]) and type(row.get("url")) is str
               and row["url"].startswith("https://")
               and lock[archive] == {"kind": "native", "scope": row["scope"],
                                     "sha256": row["sha256"], "url": row["url"]},
               f"wrong source pin for {name}")
        _check(row.keys() == {"archive", "scope", "sha256", "url", "terms", "source_only",
                              "documents", "selected_sources", "sources_sha256", "attributions_sha256"}
               and type(row.get("terms")) is str and row["terms"].strip()
               and type(row.get("documents")) is dict
               and row["documents"].keys() == set(RULES[name][0].split())
               and type(row.get("selected_sources")) is dict
               and row["selected_sources"].keys() == _selected(name)
               and type(row.get("source_only")) is list
               and all(type(p) is str and p in row["documents"] for p in row["source_only"]),
               f"wrong native notice mapping for {name}")
    _check(not remaining, "unreviewed native component")
    return reviewed


def _selected(name):
    return set(RULES[name][2].split()) | EXCERPTS.get(name, {}).keys()


def _paths(root, name):
    _, trees, additions = RULES[name]
    paths = set(additions.split())

    def visit(directory, recurse):
        for path in _dir(directory).iterdir():
            if recurse and stat.S_ISDIR(path.lstat().st_mode):
                visit(path, True)
            elif path.name.endswith(SUFFIXES):
                paths.add(path.relative_to(root).as_posix())

    for tree in trees.split():
        directory = root
        if tree != ".":
            for part in tree.split("/"):
                directory = _dir(directory / part)
        visit(directory, tree != ".")
    return sorted(paths)


def _inspect(root, name):
    _dir(root)
    outputs = {path: _read(root, path) for path in RULES[name][0].split()}
    documents = {path: _sha(data) for path, data in outputs.items()}
    evidence, blocks = {}, {}
    excerpts = EXCERPTS.get(name, {})
    for path in _paths(root, name):
        data = _read(root, path)
        evidence[path] = _sha(data)
        selected = []
        if path in excerpts:
            lines = data.splitlines(keepends=True)
        for start, end in excerpts.get(path, ()):
            _check(1 <= start <= end <= len(lines), f"missing notice in {name}/{path}")
            block = b"".join(lines[start - 1:end]).rstrip(b"\r\n")
            selected.append(block)
            blocks.setdefault(block, set()).add(f"{path} lines {start}-{end}")
        # Supplement the explicitly reviewed passages with intact comment
        # blocks. This deliberately includes alternate platforms and tools.
        for match in COMMENTS.finditer(data):
            block = match[0].rstrip(b"\r\n")
            if ATTRIBUTION.search(block) and not any(block in part for part in selected):
                blocks.setdefault(block, set()).add(path)
    _check(excerpts.keys() <= evidence.keys(), f"missing attribution sources for {name}")
    index = "".join(f"{digest}  {path}\n" for path, digest in evidence.items()).encode()
    text = b"".join(("\n".join(sorted(paths)) + "\n").encode() + block + b"\n\n"
                    for block, paths in blocks.items())
    _check(index and text, f"empty native source evidence for {name}")
    outputs["SOURCES.sha256"] = index
    outputs["ATTRIBUTIONS.txt"] = text
    proof = {"documents": documents, "selected_sources": {p: evidence[p] for p in sorted(_selected(name))},
             "sources_sha256": _sha(index), "attributions_sha256": _sha(text)}
    return proof, outputs


def _derive(sources, target):
    _check(type(target) is str and target in targets.TARGETS, "unsupported native notice target")
    _dir(sources)
    notices, origins = {}, {}
    for name, row in _policy().items():
        if row["scope"] == "linux" and targets.TARGETS[target].system != "Linux":
            continue
        root = row["archive"].split(".tar.")[0]
        if name == "psl":
            revision = row["url"].rsplit("/", 1)[-1]
            _check(re.fullmatch("[0-9a-f]{40}", revision), "wrong public suffix revision")
            root = "list-" + revision
        proof, outputs = _inspect(sources / root, name)
        _check(all(row.get(k) == v for k, v in proof.items()), f"changed native source or notice for {name}")
        for path, data in outputs.items():
            notices[f"native/{name}/{path}"] = data
        origins[name] = dict(row, root=root)
    metadata = {"components": origins, "coverage": "Upstream sources, including tools and variants. "
                "SOURCES.sha256 identifies the inputs inspected for attribution. "
                "File-level terms and exceptions apply. See the release report for actual linkage."}
    notices["native/ORIGINS.json"] = (json.dumps(metadata, sort_keys=True, indent=2) + "\n").encode()
    return notices


def collect(sources: Path, target: str) -> dict[str, bytes]:
    """Return original documents, source-specific notices and their provenance."""
    return _derive(sources, target)


def verify(sources: Path, target: str, files: Path) -> None:
    """Check all directories and files under licenses/native, including extras."""
    expected = _derive(sources, target)
    _check(any(p.name == "native" for p in _dir(files).iterdir()), "missing native notices")

    def compare(directory, prefix):
        entries = {path[len(prefix):].split("/")[0] for path in expected if path.startswith(prefix)}
        _check({p.name for p in _dir(directory).iterdir()} == entries,
               f"missing or extra native notices in {prefix}")
        for name in sorted(entries):
            path = prefix + name
            if path in expected:
                _check(_read(directory, name) == expected[path], f"wrong packaged notice {path}")
            else:
                compare(directory / name, path + "/")

    compare(files / "native", "native/")
