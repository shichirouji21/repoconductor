"""Compiler and generator observations for private native evidence.

Collect after native_audit, with no executable inputs. Replay with an
independently authenticated pristine source tree. No API in this file
authorizes export. Keep the original private build records separately.
"""

import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import stat

import build_history
import compiler_display
import identity
import native
import native_audit as audit
import record_cc
import sources
import targets
from gmp import need


LIMIT = 32 << 20
TOTAL = 128 << 20
SSL, CBOR, FIDO = audit.SSL, audit.CBOR, audit.FIDO
PACKAGE = {SSL, CBOR, FIDO, audit.GIT, audit.SSH, audit.TOY}
SSL_TARGET = {"macos-arm64": "darwin64-arm64-cc", "linux-arm64": "linux-aarch64", "linux-x64": "linux-x86_64"}
SDK = (r"/(?:Library/Developer/CommandLineTools|Applications/Xcode[_0-9.]*\.app/Contents/Developer)"
       r"/(?:Platforms/MacOSX\.platform/Developer/)?SDKs/MacOSX[0-9.]*\.sdk")


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _root(target):
    need(target in targets.TARGETS, "unsupported evidence target")
    return Path("/private/tmp" if target == audit.MAC else "/tmp") / ("repoconductor-build-" + target)


def _read(path):
    need(path.resolve(strict=True) == path and stat.S_ISREG(path.lstat().st_mode)
         and 0 < path.stat().st_size <= LIMIT, "invalid or oversized compile observation")
    return path.read_bytes()


def _digest(path):
    need(path.resolve(strict=True) == path and stat.S_ISREG(path.lstat().st_mode)
         and path.stat().st_size <= LIMIT, "unsafe compiler material")
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def _exact(value, fields):
    need(type(value) is dict and value.keys() == set(fields), "unknown or missing compile evidence fields")


def _word(text):
    need(type(text) is str and re.fullmatch(r"[a-zA-Z0-9_+./-]{1,1024}", text)
         and not re.search(r"(?:^|/)(?:Users|home|root|credentials|secrets?)(?:/|$)", text)
         and not any(p.startswith(".") and p not in (".", "..", ".deps", ".depend", ".libs", ".config")
                     for p in text.split("/")), "unsafe compile path")
    return text


def _relative(text):
    path = Path(_word(text))
    need(not path.is_absolute() and ".." not in path.parts and str(path) == text and path.parts,
         "unsafe evidence path")
    return path


def _package(text, target):
    path = _relative(text)
    owner = path.parts[0]
    need(owner in PACKAGE or (target != audit.MAC and owner in audit.LINUX.values()),
         "unreviewed compile package")
    return owner


def _platform(path, target):
    if target == audit.MAC:
        return re.fullmatch(SDK + r"/(?:usr/include|System/Library/Frameworks)/[\w+./-]+", path) or re.fullmatch(
            r"/(?:Library/Developer/CommandLineTools|Applications/Xcode[_0-9.]*\.app/Contents/Developer/"
            r"Toolchains/XcodeDefault\.xctoolchain)/usr/lib/clang/[0-9.]+/include/[\w+./-]+", path)
    return re.fullmatch(r"/usr/(?:include|lib/gcc/(?:aarch64|x86_64)-linux-gnu/[0-9.]+/include)/[\w+./-]+", path)


def _location(root, cwd, word, target):
    """Classify a lexical path. Never resolve a producer's absolute path locally."""
    if Path(_word(word)).is_absolute():
        need(Path(word).is_relative_to(root) or _platform(word, target), "unapproved absolute compile path")
    path = Path(os.path.normpath(cwd / word))
    if path.is_relative_to(root):
        relative = str(path.relative_to(root))
        category, _, name = relative.partition("/")
        if category == "native":
            _package(name, target)
        else:
            need(category in ("crypto", "cbor", "fido2", "prefix") and name.startswith(("include/", "lib/")),
                 "unsupported private compile directory")
        return relative
    need(_platform(str(path), target), "unapproved external compiler input")
    return str(path)


# The only string-valued preprocessor definitions in reviewed commands.
LITERALS = {
    audit.LINUX["libkeyutils.so.1"]: {
        'APIVERSION="libkeyutils-1.10"',
        'PKGVERSION="keyutils-1.6.3"',
    },
    audit.GIT: {
        'BINDIR="bin"',
        'DEFAULT_GIT_TEMPLATE_DIR="share/git-core/templates"',
        'ETC_GITATTRIBUTES="/etc/gitattributes"',
        'ETC_GITCONFIG="/etc/gitconfig"',
        'FALLBACK_RUNTIME_PREFIX="/repoconductor-private"',
        'GIT_EXEC_PATH="libexec/git-core"',
        'GIT_HTML_PATH="share/doc/git-doc"',
        'GIT_INFO_PATH="share/info"',
        'GIT_LOCALE_PATH="share/locale"',
        'GIT_MAN_PATH="share/man"',
        'PAGER_ENV="LESS=FRX LV=-c"',
        'SHA1DC_CUSTOM_INCLUDE_SHA1_C="git-compat-util.h"',
        'SHA1DC_CUSTOM_INCLUDE_UBC_CHECK_C="git-compat-util.h"',
        'SHELL_PATH="/bin/sh"',
    },
    SSL: {
        'ENGINESDIR="/usr/lib/engines-3"',
        'MODULESDIR="/usr/lib/ossl-modules"',
        'OPENSSLDIR="/etc/ssl"',
    },
    audit.SSH: {
        'SSHDIR="/etc/ssh"',
        '_PATH_PRIVSEP_CHROOT_DIR="/var/empty"',
        '_PATH_SFTP_SERVER="/usr/libexec/sftp-server"',
        '_PATH_SSHD_AUTH="/usr/libexec/sshd-auth"',
        '_PATH_SSHD_SESSION="/usr/libexec/sshd-session"',
        '_PATH_SSH_ASKPASS_DEFAULT="/usr/libexec/ssh-askpass"',
        '_PATH_SSH_KEY_SIGN="/usr/libexec/ssh-keysign"',
        '_PATH_SSH_PIDDIR="/var/run"',
        '_PATH_SSH_PKCS11_HELPER="/usr/libexec/ssh-pkcs11-helper"',
        '_PATH_SSH_PROGRAM="/usr/bin/ssh"',
        '_PATH_SSH_SK_HELPER="/usr/libexec/ssh-sk-helper"',
    },
    FIDO: {
        'TLS=__thread',
    },
}
DARWIN_DEFINES = {
    audit.GIT: set("""
APPLE_COMMON_CRYPTO FREAD_READS_DIRECTORIES HAVE_ARC4RANDOM HAVE_BSD_SYSCTL HAVE_DEV_TTY
HAVE_FSMONITOR_DAEMON_BACKEND HAVE_FSMONITOR_OS_SETTINGS HAVE_GETDELIM HAVE_NS_GET_EXECUTABLE_PATH
ICONV_RESTART_RESET NO_GETTEXT NO_MEMMEM NO_OPENSSL OPEN_RETURNS_EINTR PRECOMPOSE_UNICODE
PROTECT_HFS_DEFAULT=1 RUNTIME_PREFIX SHA1DC_INIT_SAFE_HASH_DEFAULT=0 SHA1DC_NO_STANDARD_INCLUDES SHA1_DC
SHA256_BLK SUPPORTS_SIMPLE_IPC USE_CURL_FOR_IMAP_SEND USE_ENHANCED_BASIC_REGULAR_EXPRESSIONS USE_ST_TIMESPEC
""".split()),
    audit.SSH: set("""
HAVE_CONFIG_H OPENSSL_API_COMPAT=0x10100000L
""".split()),
    CBOR: set("""
CBOR_HAS_BUILTIN_UNREACHABLE CBOR_HAS_NODISCARD_ATTRIBUTE NDEBUG
""".split()),
    FIDO: set("""
HAVE_ARC4RANDOM_BUF HAVE_ASPRINTF HAVE_CLOCK_GETTIME HAVE_DEV_URANDOM HAVE_ERR_H HAVE_GETLINE HAVE_GETOPT
HAVE_MEMSET_S HAVE_READPASSPHRASE HAVE_SIGNAL_H HAVE_STRLCAT HAVE_STRLCPY HAVE_STRSEP HAVE_SYSCONF
HAVE_SYS_RANDOM_H HAVE_TIMINGSAFE_BCMP HAVE_UNISTD_H NDEBUG OPENSSL_API_COMPAT=0x10100000L _BSD_SOURCE
_DARWIN_C_SOURCE _FIDO_INTERNAL _FIDO_MAJOR=1 _FIDO_MINOR=17 _FIDO_PATCH=0 _FORTIFY_SOURCE=2
_POSIX_C_SOURCE=200809L __STDC_WANT_LIB_EXT1__=1
""".split()),
    SSL: set("""
BSAES_ASM ECP_NISTZ256_ASM ECP_SM2P256_ASM KECCAK1600_ASM L_ENDIAN MD5_ASM NDEBUG OPENSSL_BN_ASM_MONT
OPENSSL_BUILDING_OPENSSL OPENSSL_CPUID_OBJ OPENSSL_PIC OPENSSL_SM3_ASM POLY1305_ASM SHA1_ASM SHA256_ASM
SHA512_ASM SM4_ASM STATIC_LEGACY VPAES_ASM VPSM4_ASM _REENTRANT
""".split()),
}
DARWIN_FLAGS = set("""
MD MF MMD MP MQ MT O2 O3 Os Qunused-arguments Wall Wbad-function-cast Wbitwise-instead-of-logical
Wcast-qual Wconversion Werror Werror=implicit-function-declaration Wextra Wformat-security
Wframe-larger-than=2047 Wimplicit-fallthrough Wmisleading-indentation Wmissing-prototypes
Wno-char-subscripts Wno-deprecated-declarations Wno-error=format-truncation
Wno-incompatible-pointer-types-discards-qualifiers Wno-invalid-source-encoding Wno-pointer-sign
Wno-string-plus-int Wno-unused-parameter Wno-unused-result Wpointer-arith Wshadow Wshorten-64-to-32
Wsign-compare Wsign-conversion Wsizeof-pointer-memaccess Wundef Wuninitialized Wunknown-warning-option
Wwrite-strings arch c dynamic fPIC fPIE fdata-sections ffunction-sections fno-asynchronous-unwind-tables
fno-builtin-memset fno-common fno-strict-aliasing framework fstack-protector-all fstack-protector-strong
ftrapv ftrivial-auto-var-init=zero funsigned-char fzero-call-used-regs=used isysroot mretpoline o
pedantic pedantic-errors pie pipe std=c2x std=c99 I L lcbor lcrypto lcurl lexpat lfido2 liconv
lkrb5 lm lopenbsd-compat lresolv lssh lutil lz
""".split())


TOY_VERSION = '-DTOYBOX_VERSION="0.8.15"'


def _toybox_argv(argv, folder):
    """The build script supplies a C string as the last common option."""
    if folder != audit.TOY:
        need(not any("TOYBOX_VERSION" in a for a in argv), "wrong Toybox definition owner")
        return
    need([a for a in argv if a.startswith(("-D", "-U", "-Wp,", "-Xpreprocessor"))
          or "TOYBOX_VERSION" in a] == [TOY_VERSION], "missing or conflicting Toybox definition")
    i = argv.index(TOY_VERSION)
    need(i > 0 and argv[i-1] not in ("-o", "-I", "-L", "-MF", "-MT", "-isystem", "-isysroot", "-arch")
         and argv.count("-o") == 1 and argv[-2] == "-o", "ambiguous Toybox option position")
    args = argv[i+1:-2]
    obj = r"generated/unstripped/obj/[a-zA-Z0-9_+-]+\.o"
    if "-c" in argv:
        need(len(args) == 2 and args[0] == "-c" and args[1].endswith(".c")
             and argv.count("-c") == 1 and re.fullmatch(obj, argv[-1]), "wrong Toybox object purpose")
    else:
        need(args and re.fullmatch(obj, args[0]) and argv[-1] == "generated/unstripped/toybox",
             "wrong Toybox link purpose")


def _argv(argv, target, folder):
    need(type(argv) is list and 0 < len(argv) <= 8192, "missing or excessive compiler arguments")
    root = _root(target)
    cwd = root / "native" / _relative(folder)
    _package(folder, target)
    need(all(type(arg) is str for arg in argv), "invalid compiler argument")
    _toybox_argv(argv, folder)
    package = folder.partition("/")[0]
    seen = set()
    for pos, arg in enumerate(argv):
        if arg.startswith(("-D", "-U")):
            key = arg[2:].partition("=")[0]
            need(key not in seen and key and not arg.startswith("-U") and
                 not (pos and argv[pos - 1] in ("-o", "-MF", "-MT", "-MQ", "-I", "-L", "-arch",
                                               "-framework", "-isystem", "-isysroot")),
                 "ineffective or conflicting compiler definition")
            seen.add(key)
        need(type(arg) is str and 0 < len(arg) <= 2048 and arg.isascii() and arg.isprintable()
             and not re.search(r"[`$;&|<>@{}\\]|(?:password|private_key|secret|access_token|authorization|token)="
                               r"|^(?:-fplugin|-specs|-wrapper|-Wl,-(?:audit|plugin|dynamic-linker))",
                               arg, re.I), "forbidden compiler argument")
        if folder == audit.TOY and arg == TOY_VERSION:
            continue
        if arg.startswith("-D"):
            macro = arg[2:]
            linux = target != audit.MAC and (
                re.fullmatch(r"[A-Z_][A-Z_0-9]{0,80}(?:=(?:\d{1,9}|0x[0-9a-fA-F]{1,8})L?)?", macro)
                or package == audit.LINUX["libkeyutils.so.1"] and re.fullmatch(r'PKGBUILD="\d{4}-\d\d-\d\d"', macro))
            need(macro in LITERALS.get(package, ()) or macro in DARWIN_DEFINES.get(package, ()) or linux
                 or package == audit.GIT and macro == f'GIT_HOST_CPU="{targets.TARGETS[target].machine}"',
                 "unsupported compiler definition")
        elif arg.startswith("-Wl,"):
            need(target != audit.MAC or arg[4:] in ("-dead_strip", "-no_warn_duplicate_libraries",
                 "-search_paths_first"), "unsupported Darwin linker switch")
            for item in arg[4:].split(","):
                if item.startswith(("-Map=", "--version-script=")):
                    item = item.partition("=")[2]
                if "/" in item:
                    _flag_path(root, cwd, item, target)
                else:
                    need(re.fullmatch(r"[-a-zA-Z0-9._+=/]+", item) and ".." not in Path(item).parts
                         and not re.search(r"plugin|audit|dynamic-linker", item), "unsafe linker option")
        elif arg == f"-ffile-prefix-map={root}=.":
            continue
        elif arg.startswith(("-I", "-L")) and len(arg) > 2:
            _flag_path(root, cwd, arg[2:], target)
        elif arg.startswith("-"):
            need(target != audit.MAC or arg[1:] in DARWIN_FLAGS, "unsupported Darwin compiler switch")
            need(re.fullmatch(r"-(?:c|o|I|L|M(?:D|MD|F|Q|P|T)|framework|isysroot|isystem|arch|dynamic|pie|pipe|"
                              r"shared|pthread|pedantic(?:-errors)?|nostdlib|rdynamic|O[0-3sg]|std=[\w+]+|"
                              r"(?:[WfmglUQ])[-a-zA-Z0-9_.=+]+)", arg), "unsupported compiler switch")
        else:
            _flag_path(root, cwd, arg, target)


def _flag_path(root, cwd, path, target):
    if path in ("cc", "/usr/bin/cc", "arm64", "IOKit", "CoreFoundation", "CoreServices", "Kerberos"):
        return
    if target == audit.MAC and re.fullmatch(SDK + r"(?:/usr/include)?", path):
        return
    if re.fullmatch(re.escape(str(root)) + r"/maps/(?:cc/tmp[a-z0-9_]{8}/(?:inputs\.d|link\.map)|[\w-]+\.map)", path):
        return
    if str(Path(os.path.normpath(cwd / path))) in (str(root / name) for name in (
            "crypto/include", "cbor/include", "fido2/include", "prefix/include", "crypto/lib",
            "cbor/lib", "fido2/lib", "prefix/lib")):
        _word(path)
        return
    need(path.startswith(("/", ".")) or "/" in path or
         re.fullmatch(r"[a-zA-Z0-9_+.-]+\.(?:a|s|S|asm|h|c|cpp|o|os|obj|lo|map|d|so(?:\.\d+)*)", path)
         or path in {*audit.OWNERS, "include", "crypto", "lib", "src", "gl", "build", "openbsd-compat"},
         "unknown compiler operand")
    _location(root, cwd, path, target)


def _dep(raw, root, cwd, target, obj):
    """Accept only a single rule and its optional -MP repetitions."""
    need(type(raw) is str and raw.isascii() and len(raw) <= LIMIT and
         not re.search(r"[^\x20-\x7e\n\t]", raw), "invalid dependency text")
    lines = raw.replace("\\\n", " ").splitlines()
    need(lines and ": " in lines[0], "missing dependency rule")
    dest, body = lines[0].split(": ", 1)
    # CMake passes -MT relative to its output directory, one level above src.
    origin = cwd.parent if obj.partition("/")[0] in (FIDO, CBOR) else cwd
    _location(root, origin, dest, target)
    expected = os.path.relpath(root / "native" / obj, origin)
    need(dest == expected or (obj.partition("/")[0] in audit.LINUX.values()
                              and dest == str(Path(expected).with_suffix(".lo"))),
         "dependency for a different object")
    words = body.split()
    allowed = {word + ":" for word in words}
    need(words and all(not row.strip() or row.strip() in allowed for row in lines[1:])
         and all(Path(name).suffix in (".h", ".H", ".inc", ".c", ".S", ".cc", ".cpp", ".s", ".def",
                                      ".in", ".asm", ".tbl", ".x", ".t", ".ver", ".ipp", ".list", ".txt")
                 or Path(name).name in ("Makefile", "config", "config.status") for name in words),
         "unrelated dependency record")
    return [_location(root, cwd, word, target) for word in words]


def _parts(line):
    need(line.isascii() and line.isprintable() and not re.search(r"[`$;&|<>#]", line),
         "unsafe command syntax")
    return shlex.split(line)


def _configdata(data):
    """Select only typed compiler and Configure fields. Never run Perl."""
    text = data.decode()
    settings = text.split("our %config = (", 1)[1].split("\n);", 1)[0].split('    "perlenv" =>', 1)
    fields = {}
    for key in ("CC", "CFLAGS", "CPPFLAGS", "ASFLAGS", "LDFLAGS", "lib_defines", "options", "perlargv"):
        matched = re.findall(r'^    "' + key + r'" => (\[[^]]*\]|"[^"]+")', settings[0], re.M)
        need(len(matched) == 1, "ambiguous OpenSSL configuration")
        fields[key] = json.loads(matched[0])
    pairs = re.findall(r'^        "([^"]+)" => \[\n            "([^"]+)"', text, re.M)
    sources = {k: v for k, v in pairs if k.endswith(".o") and v.endswith((".c", ".S", ".s"))}
    generators = {k: v for k, v in pairs if v.endswith((".in", ".pl"))}
    return fields, sources, generators


def _settings(values, target):
    _exact(values, ("openssl", "ssh", "toybox", "toybox_limits"))
    openssl = values["openssl"]
    _exact(openssl, ("CC", "CFLAGS", "CPPFLAGS", "ASFLAGS", "LDFLAGS", "lib_defines", "options", "perlargv"))
    expected = [SSL_TARGET[target], "no-shared", "no-module", "no-tests", "--prefix=/usr",
                "--openssldir=/etc/ssl", "--libdir=lib"]
    need(openssl["CC"] == "cc" and openssl["perlargv"] == expected, "unreviewed OpenSSL compiler or options")
    need(openssl["CFLAGS"], "missing OpenSSL compiler settings")
    for key in ("CFLAGS", "CPPFLAGS", "ASFLAGS", "LDFLAGS"):
        need(type(openssl[key]) is list, "invalid OpenSSL compiler settings")
        for field in openssl[key]:
            _argv(_parts(field), target, SSL)
    need(openssl["lib_defines"] == ["OPENSSL_PIC"] and
         set(expected[1:]) <= set(openssl["options"].split()) and
         all(word in expected or re.fullmatch(r"no-[a-zA-Z0-9_+-]+", word) for word in openssl["options"].split()),
         "unsupported OpenSSL build settings")
    ssh = values["ssh"]
    need(all(ssh.get(key) in ("1", "/**/") for key in
             ("GSSAPI", "ENABLE_SK_INTERNAL", "ENABLE_SK", "ENABLE_PKCS11")), "missing SSH configuration")
    for key, value in ssh.items():
        need(re.fullmatch(r"[a-zA-Z0-9_]{1,120}", key) and (value in ("0", "1", "/**/") or
             key.startswith("SIZEOF_") and value in ("2", "4", "8", "16") or
             key == "SPT_TYPE" and value in ("SPT_REUSEARGV", "SPT_BUILTIN") or
             key == "SNPRINTF_CONST" and value == "/* not const */" or
             key.startswith(("PACKAGE_", "USER_PATH", "SSH_PRIVSEP_USER", "_PATH_")) and value in (
                 '"openssh-unix-dev@mindrot.org"', '"OpenSSH"', '"OpenSSH Portable"', '"openssh"', '""',
                 '"Portable"', '"sshd"', '"/usr/bin:/bin:/usr/sbin:/sbin"', '"/usr/bin/passwd"', '"/var/run"')),
             "unsupported OpenSSH setting")
    toys = values["toybox"]
    need(type(toys) is list and len(set(toys)) == len(toys)
         and {t for t in toys if not t.startswith("toybox_")} == audit.APPLETS | {"toybox"}
         and all(re.fullmatch("[a-z0-9_]+", t) for t in toys), "unexpected Toybox applet selection")
    need(values["toybox_limits"] == {"TOYBOX_UID_SYS": 100, "TOYBOX_UID_USR": 500},
         "unexpected Toybox limits")


def _generator(argv, target, out, recipe):
    """Only the fixed Perl recipe forms emitted by the selected OpenSSL build."""
    need(type(argv) is list and argv and argv[-1] == out, "incorrect generator output")
    if out.endswith((".S", ".s")):
        need(argv[:3] == ["CC=cc", "/usr/bin/perl", recipe] and argv[3] in
             ("ios64", "linux64", "elf", "linux64-armx"), "unexpected assembly generator")
        _argv(argv[4:-1], target, SSL)
    elif out == "crypto/buildinf.h":
        need(len(argv) == 6 and argv[:2] == ["/usr/bin/perl", "util/mkbuildinf.pl"]
             and argv[3:5] == [SSL_TARGET[target], ">"], "incorrect OpenSSL build information")
        _argv(_parts(argv[2]), target, SSL)
    else:
        need(argv[0] == "/usr/bin/perl" and argv[-5:-1] == ["util/dofile.pl", "-oMakefile", recipe, ">"]
             and all(arg in ("-I.", "-Iutil/perl", "-Iproviders/common/der", "-Mconfigdata",
                             "-MOpenSSL::paramnames", "-Moids_to_c") for arg in argv[1:-5]),
             "unexpected OpenSSL template generator")


def _history(data, stage, target, generated):
    """Unrelated diagnostics, environment dumps and script bodies never leave this reader."""
    commands, recipes = {}, {}
    root = _root(target)
    for number, line in enumerate(data.splitlines(), 1):
        if stage == "crypto" and line == b"Created include/openssl/configuration.h":
            key = "include/openssl/configuration.h"
            if key in generated:
                need(key not in recipes, "duplicate Configure output")
                recipes[key] = dict(line=number, sha256=_sha(line), argv=["Configure"])
            continue
        if stage == "crypto" and line.startswith((b'CC="cc" /usr/bin/perl ', b"/usr/bin/perl ")):
            name = line.split()[-1].decode("ascii")
            if name in generated:
                args = shlex.split(line.decode("ascii"))
                _generator(args, target, name, generated[name])
                need(name not in recipes, "duplicate OpenSSL generation")
                recipes[name] = dict(line=number, sha256=_sha(line), argv=args)
            continue
        if stage == "crypto" and line.startswith(b"cc ") and b" -c " in line:
            cwd, argv = root / "native" / SSL, _parts(line.decode("ascii"))
        elif stage == "fido" and line.startswith(b"cd ") and b" && " in line and b" -c " in line:
            directory, invocation = line[3:].split(b" && ", 1)
            cwd = Path(_word(directory.decode("ascii")))
            need(cwd in (root / "native" / p / "out/src" for p in (CBOR, FIDO)), "foreign CMake invocation")
            argv = _parts(invocation.decode("ascii"))
        else:
            continue
        folder = str(cwd.relative_to(root / "native"))
        _argv(argv, target, folder)
        need(argv[0] in ("cc", "/usr/bin/cc") and argv.count("-o") == argv.count("-c") == 1,
             "ambiguous compiler invocation")
        obj = _location(root, cwd, argv[argv.index("-o") + 1], target)
        need(obj.startswith("native/") and obj[7:] not in commands, "duplicate compilation output")
        commands[obj[7:]] = dict(line=number, sha256=_sha(line), argv=argv)
    need(commands and recipes.keys() == generated.keys(), "missing compiler or generator execution")
    return {"size": len(data), "sha256": _sha(data), "compiled": commands, "generated": recipes}


def _cc(raw, target):
    item = json.loads(raw, object_pairs_hook=identity._object)
    need(json.dumps(item, sort_keys=True).encode() == raw, "compiler record not reproducible")
    fields = {"argv", "cwd", "extra", "kind", "output", "sha256", "source", "status", "target"}
    if item["kind"] == "object":
        fields.add("inputs")
        if not item["source"].endswith((".s", ".asm")):
            fields.add("inputs.d")
    else:
        fields.add("link.map")
    _exact(item, fields)
    need(item["target"] == target and type(item["status"]) is int and item["status"] == 0,
         "failed or foreign compiler command")
    owner = item["cwd"]
    _argv(item["argv"], target, owner)
    _package(owner, target)
    plan = record_cc.classify(item["argv"], owner, target == audit.MAC)
    need(plan and plan == (item["kind"], item["output"], item["source"]), "unbound compiler invocation")
    root = _root(target)
    cwd = root / "native" / owner
    out = _location(root, cwd, plan[1], target)
    need(out.startswith("native/"), "non-native compiler output")
    extra = item["extra"]
    if plan[0] == "object":
        _location(root, cwd, plan[2], target)
        if owner == audit.GIT:
            features = {"NO_OPENSSL", "RUNTIME_PREFIX", "NO_GETTEXT", "SHA1_DC", "SHA256_BLK"}
            need({"-D" + key for key in features} <= set(item["argv"]), "Git feature selection changed")
        if owner.partition("/")[0] == audit.SSH:
            need("-DHAVE_CONFIG_H" in item["argv"], "missing SSH configure selection")
        if "-MF" in item["argv"] or "-MD" in item["argv"] or "-MMD" in item["argv"] or "inputs.d" not in item:
            need(extra == [], "changed explicit dependency options")
        else:
            need(len(extra) == 3 and extra[:2] == ["-MMD", "-MF"] and re.fullmatch(
                 re.escape(str(root)) + r"/maps/cc/tmp[a-z0-9_]{8}/inputs\.d", extra[2]),
                 "wrong private depfile")
        for path, digest in item["inputs"].items():
            need(_location(root, root, path, target) == path and not path.startswith("/"), "invalid input key")
            identity._hex(digest)
    else:
        flag = "-Wl,-map," if target == audit.MAC else "-Wl,-Map="
        if plan[0] == "program":
            need(extra == [flag + str(root / "maps" / (Path(out).name + ".map"))], "wrong program map")
        elif owner == "rc-idn":
            need(extra == [] and any(s.endswith(",-Map=link.map") for s in item["argv"]), "wrong IDN map")
        else:
            need(len(extra) == 1 and re.fullmatch(re.escape(flag + str(root)) +
                 r"/maps/cc/tmp[a-z0-9_]{8}/link\.map", extra[0]), "wrong shared map")
    for key in ("sha256", "inputs.d", "link.map"):
        if key in item:
            identity._hex(item[key])
    return item, out[7:]


def _cmake(rows, pkg, target, records, digest):
    # CMake's database omits Make's -MD, -MT and -MF. Verify the only
    # difference against each independently emitted verbose compile line.
    root = _root(target)
    out = root / "native" / pkg / "out"
    schema = ("directory", "command", "file", "output")
    db, found = [], {}
    for row in rows:
        _exact(row, schema)
        db.append(json.dumps({key: row[key] for key in schema}, indent=2))
        cwd = out / "src"
        need(row["directory"] == str(cwd), "wrong CMake source directory")
        path = _location(root, out, row["output"], target)
        obj = path.removeprefix("native/")
        need(path.startswith("native/" + pkg + "/out/src/") and obj not in found, "foreign CMake object")
        source = _location(root, cwd, row["file"], target)
        need(source.startswith("native/" + pkg + "/"), "foreign CMake input")
        argv = _parts(row["command"])
        _argv(argv, target, pkg + "/out/src")
        need("-DNDEBUG" in argv and (pkg != FIDO or
             {"-D_FIDO_MAJOR=1", "-D_FIDO_MINOR=17", "-D_FIDO_PATCH=0", "-D_FIDO_INTERNAL"} <= set(argv)),
             "changed CMake release definitions")
        need(argv[-2:] == ["-c", row["file"]] and argv[-4] == "-o" and
             _location(root, cwd, argv[-3], target) == path, "wrong CMake compile arguments")
        actual = records[obj]["argv"]
        injected = ["-MD", "-MT", row["output"], "-MF", argv[-3] + ".d"]
        need(actual == argv[:-4] + injected + argv[-4:], "CMake execution differs from compilation database")
        found[obj] = (cwd, source[7:], _sha(identity.encode(row)))
    need(found and _sha(("[\n" + ",\n".join(db) + "\n]").encode()) == digest, "CMake database digest mismatch")
    return found


def _archive(data):
    # Labels in linker maps can coincide across archives or within one.
    # Preserve the physical order, qualified by the containing archive.
    return {"sha256": _sha(data), "size": len(data), "members": [list(x) for x in audit._members(data)]}


def _archives(values, report, target, objects):
    _exact(values, report["archives"])
    providers = {}
    for path, obj in objects.items():
        key = _owner(path, target), Path(path).name, obj["sha256"]
        providers.setdefault(key, []).append(path)
    for name, row in values.items():
        path = _relative(name)
        if name not in audit.ARCHIVES:
            need(target != audit.MAC and path.parts[0] == "native" and path.parts[1] in audit.LINUX.values()
                 and name.endswith(".a"), "unknown static archive")
        _exact(row, ("sha256", "size", "members"))
        need(row["sha256"] == report["archives"][name] and 0 < row["size"] <= LIMIT and row["members"],
             "unbound static archive")
        identity._hex(row["sha256"])
        for index, (ordinal, member, digest) in enumerate(row["members"], 1):
            need(index == ordinal and re.fullmatch(r"[a-zA-Z0-9_.+-]+\.(?:o|os|obj|so)", member),
                 "invalid static member projection")
            identity._hex(digest)
            owner = audit.ARCHIVES.get(name, path.parts[1])
            need(len(providers.get((owner, member, digest), ())) == 1, "unqualified archive contribution")
    selected = set()
    for collection in (report["programs"], report["libraries"]):
        for name, image in collection.items():
            for key, info in image["objects"].items():
                archive, ordinal = info["archive"], info["member"]
                owner = _package(key, target)
                expected = audit.OWNERS[name] if name in audit.OWNERS else audit.LINUX[Path(name).name]
                if archive is None:
                    need(ordinal is None and owner == expected, "foreign direct object")
                    continue
                member_owner = audit.ARCHIVES.get(archive, _relative(archive).parts[1])
                audit._allowed(name, expected, member_owner)
                need(archive in values and owner == member_owner and type(ordinal) is int and ordinal > 0,
                     "wrong static owner")
                members = values[archive]["members"]
                need(ordinal <= len(members) and members[ordinal - 1] ==
                     [ordinal, Path(key).name, report["units"][key]["sha256"]], "wrong selected static member")
                selected.add(archive)
    need(selected == values.keys(), "orphan archive projection")


def _recipes(target, sdk):
    """Only literal, known build-driver commands can cross the log boundary."""
    root = _root(target)
    mac = target == audit.MAC
    sources = root / "native"
    need(bool(re.fullmatch(SDK, sdk)) if mac else sdk == "", "wrong compiler SDK")
    modules = [f"libpkgconf/{m}.c" for m in "argvsplit audit bsdstubs buffer cache client dependency fileio "
               "fragment parser path personality pkg queue tuple".split()] + ["cli/getopt_long.c", "cli/main.c"]
    declarations = ["STRLCPY", "STRLCAT", "STRNDUP"] + ([] if mac else ["REALLOCARRAY"])
    stages = {
        "tools": [["pkgconf-pkgconf-2.5.1", "make", "-j1", "-f", "Makefile.lite", "SYSTEM_LIBDIR=/usr/lib",
                   "SYSTEM_INCLUDEDIR=/usr/include", f"PKG_DEFAULT_PATH={root}/prefix/lib/pkgconfig",
                   "CPPFLAGS=" + " ".join("-DHAVE_DECL_" + d + "=1" for d in declarations), "SRCS=" + " ".join(modules)],
                  ["pkgconf-pkgconf-2.5.1", "pkg-config", "--version"]],
        "git": [[audit.GIT, "make", "-j4", *native.git_options(target, root), *native.GIT_FILES],
                [audit.GIT, "make", "-j4", "-C", "templates"]],
        "toybox": [[audit.TOY, "scripts/genconfig.sh", "-n"], [audit.TOY, "make", "-j4", "V=1", "toybox"]],
        "ssh": [[audit.SSH, "./configure", "--prefix=/usr", "--sysconfdir=/etc/ssh", "--libexecdir=/usr/libexec",
                 "--without-rpath", f"--with-ssl-dir={root}/crypto",
                 "--with-kerberos5=" + ("/usr" if mac else str(root / "prefix")), "--with-security-key-builtin"],
                [audit.SSH, "make", "-j4", "CC=record-cc", "LD=record-cc", "ssh", "ssh-sk-helper"]],
        "crypto": [[SSL, "/usr/bin/perl", "Configure", SSL_TARGET[target], "no-shared", "no-module", "no-tests",
                    "--prefix=/usr", "--openssldir=/etc/ssl", "--libdir=lib"],
                   [SSL, "make", "-j4", "V=1", "build_generated"], [SSL, "make", "-j4", "V=1", "libcrypto.a"]],
        "fido": [],
    }
    if not mac:
        stages["linux"] = [["", "/bin/bash", str(root / "recipes/linux_libs.sh"),
                            str(sources), str(root / "prefix"), "4"]]
    cmake = sources / ("cmake-4.5.1-macos-universal/CMake.app/Contents/bin/cmake" if mac
                       else f"cmake-4.5.1-linux-{targets.TARGETS[target].machine}/bin/cmake")
    for package, install, extra in (
            (CBOR, "cbor", ["-DWITH_EXAMPLES=OFF", "-DWITH_TESTS=OFF", "-DCMAKE_INTERPROCEDURAL_OPTIMIZATION_RELEASE=OFF"]),
            (FIDO, "fido2", ["-DBUILD_STATIC_LIBS=ON", "-DBUILD_MANPAGES=OFF", "-DBUILD_TOOLS=OFF", "-DBUILD_TESTS=OFF",
                             "-DBUILD_EXAMPLES=OFF", "-DUSE_HIDAPI=OFF", f"-DPKG_CONFIG_EXECUTABLE={root}/tools/bin/pkg-config"])):
        platform = ([f"-DCMAKE_OSX_SYSROOT={sdk}", "-DCMAKE_OSX_ARCHITECTURES=arm64"] if mac
                    else [f"-DCMAKE_PREFIX_PATH={root}/prefix"])
        stages["fido"].append([package, str(cmake), "-S", ".", "-B", "out", "-G", "Unix Makefiles",
                               "-DCMAKE_MAKE_PROGRAM=/usr/bin/make", "-DCMAKE_BUILD_TYPE=Release",
                               f"-DCMAKE_INSTALL_PREFIX={root}/{install}", "-DCMAKE_INSTALL_LIBDIR=lib",
                               "-DCMAKE_EXPORT_COMPILE_COMMANDS=ON", f"-DCMAKE_C_FLAGS=-ffile-prefix-map={root}=.",
                               "-DCMAKE_IGNORE_PREFIX_PATH=/opt/homebrew;/usr/local;/opt/local;/sw",
                               "-DBUILD_SHARED_LIBS=OFF", *platform, *extra])
    return {stage: [[str(sources / package if package else root), *args] for package, *args in commands]
            for stage, commands in stages.items()}


def _generator_lines(stage, root):
    """Known recipe lines only. The rest of the combined log stays private."""
    git = root / "native" / audit.GIT
    if stage == "git":
        rows = ["/bin/sh ./tools/generate-hooklist.sh . hook-list.h",
                "/bin/sh ./tools/generate-configlist.sh . config-list.h .depend/config-list.h.d",
                "/bin/sh ./tools/generate-cmdlist.sh " + chr(92) + "\n\t\t " + chr(92) + "\n\t\t. command-list.h",
                'GIT_BUILT_FROM_COMMIT="" GIT_DATE="" GIT_USER_AGENT="git/2.56.1" GIT_VERSION="" '
                f'/bin/sh ""{git}"/GIT-VERSION-GEN" ""{git}"" "version-def.h.in" "version-def.h"']
        return rows + [f'./tools/generate-script.sh "{key}.sh" "{key}+" ./GIT-BUILD-OPTIONS && ' + chr(92)
                       + f"\n\tmv {key}+ {key}"
                       for key in sorted(audit.SCRIPTS)]
    if stage == "toybox":
        return ["scripts/make.sh", "cc scripts/mkflags.c -o generated/unstripped/mkflags",
                "generated/unstripped/mkflags", "cc scripts/kconfig.c -o generated/unstripped/kconfig",
                "generated/unstripped/kconfig -h"]
    if stage == "ssh":
        return ["config.status: creating config.h"]
    return []


def _recorded(commands, stage):
    return {key: command for key, command in commands.items()
            if command["cwd"].split("/")[0] == {"git":audit.GIT,"ssh":audit.SSH,"toybox":audit.TOY}[stage]}


def _line_words(stage, obj, argv, target):
    if stage != "fido":
        return argv
    cwd = _root(target) / "native" / _package(obj, target) / "out/src"
    return ["cd", str(cwd), "&&", *argv]


TOY_FILES = {
    "scripts/make.sh": "d0c779d3ad09786e0ff7bdef0e2076bb0e71566e96c3ead923cae50511edca6c",
    "main.c": "f8d61644f041345a894aff73e68806e2bda599e2add2c22c221028f355a3566a",
    "toys.h": "97f5ebb48bbbf426680821b35a6d1af34d67d4ece8d010360bb4364b937fde6e",
}


def _toybox(commands, target, pristine, build_files, build=None):
    """Match the version supplied by scripts/make.sh to every compiled object and the link."""
    records = _recorded(commands, "toybox")
    if audit.TOY not in audit.OWNERS.values():
        need(not records, "orphan Toybox commands")
        return {}
    pin = sources.lock(target)[audit.TOY + ".tar.gz"]
    need(pin["sha256"] == "52452b68a6cf50f9a9728b0f844b03c4dd1f70463675b202e6cf0475bda3934f"
         and pin["kind"] == "native", "wrong Toybox input")
    for key, digest in TOY_FILES.items():
        need(_digest(pristine / audit.TOY / key) == digest, "changed Toybox source declaration")
    links = [row for row in records.values() if row["kind"] == "program"]
    need(len(links) == 1, "wrong Toybox program count")
    argv = links[0]["argv"]
    _toybox_argv(argv, audit.TOY)
    pos = argv.index(TOY_VERSION)
    common = argv[:pos+1]
    required = {str(f.relative_to(pristine / audit.TOY)) for f in (pristine / audit.TOY / "lib").glob("*.c")}
    need(required, "missing Toybox library sources")
    required.update({"main.c", *("toys/posix/" + name + ".c" for name in audit.APPLETS)})
    objects = set()
    for row in records.values():
        need(row["cwd"] == audit.TOY and row["argv"][:pos+1] == common, "different Toybox compile flags")
        if row["kind"] == "object":
            file = row["source"]
            need(file in required, "unknown or duplicate Toybox translation unit")
            required.remove(file)
            name = ("lib_" if file.startswith("lib/") else "") + Path(file).stem + ".o"
            output = "generated/unstripped/obj/" + name
            need(row["output"] == output and output not in objects and
                 row["argv"][pos+1:] == ["-c", file, "-o", output], "unbound Toybox compilation")
            objects.add(output)
    start = pos + 1
    need(not required, "missing Toybox translation unit")

    def order(path):
        name = Path(path).name
        return (0 if name.startswith("lib_") else 1 if name == "main.o" else 2, name)

    ordered = sorted(objects, key=order)
    need("generated/unstripped/obj/main.o" in objects and argv[start:start+len(objects)] == ordered
         and all(arg.startswith(("-Wl,", "-l", "-L")) for arg in argv[start+len(objects):-2]),
         "Toybox link inputs differ from compiled objects")
    expansion = r"""'"${VERSION:+-DTOYBOX_VERSION=\"0.8.15\"}" #d"""
    lines = ["VERSION='0.8.15'", "BUILD='record-cc  " + " ".join(common[:-1]) + " " + expansion]
    recipe = audit.TOY + "/generated/build.sh"
    if build is not None:
        raw = _read(build / recipe)
        need(_sha(raw) == build_files[recipe] and
             [line for line in raw.decode().splitlines() if line.startswith(("VERSION=", "BUILD="))] == lines,
             "changed Toybox version recipe")
    return dict(archive=pin["sha256"], files=dict(TOY_FILES), objects=ordered, version=TOY_VERSION,
                recipe=build_files[recipe], lines=[_sha(line.encode()) for line in lines])


def _stages(root, target, sdk, generated, commands):
    result = {}
    for stage, expected in _recipes(target, sdk).items():
        data = _read(root / "build-history" / (stage + ".log"))
        row = dict(size=len(data), sha256=_sha(data))
        if stage in ("crypto", "fido"):
            row = _history(data, stage, target, generated if stage == "crypto" else {})
        lines = data.splitlines()
        if stage in ("crypto", "fido"):
            for name, item in (row["compiled"] | row["generated"]).items():
                if item["argv"] != ["Configure"]:
                    words = _line_words(stage, name, item["argv"], target)
                    item["display"] = compiler_display.capture(lines[item["line"] - 1], words)
        if stage in ("git", "ssh", "toybox"):
            row["recorded"] = compiler_display.recorded(data, stage, _recorded(commands, stage))
        observed = []
        for argv in expected:
            literal = ("run " + " ".join(argv)).encode()
            need(lines.count(literal) == 1, f"missing or repeated {stage} invocation")
            observed.append(dict(line=lines.index(literal) + 1, argv=argv, sha256=_sha(literal)))
        markers = []
        for marker in _generator_lines(stage, root):
            parts = marker.encode().splitlines()
            need(lines.count(parts[0]) == 1, f"missing {stage} generation event")
            start = lines.index(parts[0])
            need(lines[start:start+len(parts)] == parts, "changed generator continuation")
            markers.append(dict(line=start + 1, physical=len(parts), sha256=_sha(marker.encode())))
        receipt = identity.decode(_read(root / "build-history" / (stage + ".json")))
        result[stage] = dict(row, invocations=observed, markers=markers, receipt=receipt)
        result[stage]["projection_sha256"] = _sha(identity.encode(result[stage]))
    return result


def _observed(values, target, config, sdk, generated, commands):
    recipes = _recipes(target, sdk)
    _exact(values, recipes)
    ordered = [stage for stage in build_history.BUILD if stage in values]
    build_history.validate([values[stage]["receipt"] for stage in ordered], ordered)
    compiles = {}
    for stage, expected in recipes.items():
        info = values[stage]
        extra = ["compiled", "generated"] if stage in ("crypto", "fido") else []
        displays = ["recorded"] if stage in ("git", "ssh", "toybox") else []
        _exact(info, ["size", "sha256", "invocations", "markers", "receipt", "projection_sha256", *extra, *displays])
        need(0 < info["size"] <= LIMIT, "oversized compiler history")
        identity._hex(info["sha256"])
        need(info["size"] == info["receipt"]["size"] and info["sha256"] == info["receipt"]["log"]
             and info["projection_sha256"] == _sha(identity.encode(
                 {k: v for k, v in info.items() if k != "projection_sha256"})), "changed build log projection")
        if displays:
            compiler_display.reconcile(stage, info, _recorded(commands, stage))
        seen = set()

        for marker, literal in zip(info["markers"], _generator_lines(stage, _root(target)), strict=True):
            _exact(marker, ("line", "physical", "sha256"))
            need(type(marker["line"]) is int and 0 < marker["line"] <= info["size"]
                 and type(marker["physical"]) is int and marker["physical"] == len(literal.splitlines())
                 and marker["sha256"] == _sha(literal.encode()), "unexpected generation record")
            region = set(range(marker["line"], marker["line"] + marker["physical"]))
            need(seen.isdisjoint(region), "overlapping generation records")
            seen.update(region)

        def line(item, command=None):
            _exact(item, ["line", "argv", "sha256"] + ([] if command is None else ["display"]))
            if command is not None:
                words = _line_words(stage, command, item["argv"], target)
                body = compiler_display.replay(item["display"], words)
                need(_sha(body) == item["sha256"], "compiler display hash changed")
            identity._hex(item["sha256"])
            need(type(item["line"]) is int and 0 < item["line"] <= info["size"] and item["line"] not in seen,
                 "bad compiler history line")
            seen.add(item["line"])
            return item["argv"]

        for row, command in zip(info["invocations"], expected, strict=True):
            need(line(row) == command and row["sha256"] == _sha(("run " + " ".join(command)).encode()),
                 "build invocation drift")
        if not extra:
            continue
        _exact(info["generated"], generated if stage == "crypto" else {})
        for key, row in info["generated"].items():
            argv = line(row, None if key == "include/openssl/configuration.h" else key)
            if key == "include/openssl/configuration.h":
                need(argv == ["Configure"] and row["sha256"] == _sha(("Created " + key).encode()),
                     "unbound configuration header")
            else:
                _generator(argv, target, key, generated[key])
        for obj, row in info["compiled"].items():
            argv = line(row, obj)
            pkg = _package(obj, target)
            need(pkg in ((SSL,) if stage == "crypto" else (CBOR, FIDO)), "foreign compiler log entry")
            folder = pkg if pkg == SSL else pkg + "/out/src"
            _argv(argv, target, folder)
            need(obj not in compiles and argv[0] in ("cc", "/usr/bin/cc") and
                 argv.count("-o") == argv.count("-c") == 1 and
                 _location(_root(target), _root(target) / "native" / folder,
                           argv[argv.index("-o")+1], target) == "native/" + obj, "wrong logged object")
            if pkg == SSL:
                need(argv[0] == config and {"-DOPENSSL_BUILDING_OPENSSL", "-DOPENSSL_PIC", "-fPIC"} <= set(argv),
                     "wrong crypto compiler flags")
            compiles[obj] = row
    return compiles


def _owner(key, target):
    pkg = _package(key, target)
    need(len(Path(key).parts) > 1, "compiler input missing basename")
    return pkg


def _private(materials, key):
    return materials / _relative(key)


def _facts(report, target):
    need(report["target"] == target and report["programs"].keys() == audit.OWNERS.keys(),
         "incomplete native program report")
    expected = set() if target == audit.MAC else {
        audit.linux_loader.SPAKE if k == "spake.so" else "lib/" + k for k in audit.LINUX}
    _exact(report["libraries"], expected)
    images = report["programs"] | report["libraries"]
    linked = {obj for image in images.values() for obj in image["objects"]}
    live = {obj for image in images.values() for obj, row in image["objects"].items() if row["live"]}
    need(linked == report["units"].keys() and len(set(report["not_live"])) == len(report["not_live"]),
         "unaccounted native objects")
    compiled = live | set(report["not_live"])
    need(linked <= compiled and live.isdisjoint(report["not_live"]), "ambiguous compilation membership")
    for path in compiled:
        _owner(path, target)
    return images, compiled


def _recipes_for_headers(report, target):
    generated = {}
    for key, info in report["sources"].items():
        if _owner(key, target) == SSL and "generator" in info:
            need(_owner(info["generator"], target) == SSL, "foreign OpenSSL generator")
            generated[key.split("/", 1)[1]] = info["generator"].split("/", 1)[1]
    return generated


def _records(value, target, report):
    """Reconstruct cwd, input, output and depfile independently of native_audit."""
    root = _root(target)
    images, compiled = _facts(report, target)
    _settings(value["settings"], target)
    actual = _observed(value["history"], target, value["settings"]["openssl"]["CC"], value["sdk"],
                       value["openssl_generators"], value["commands"])
    _exact(value["cmake"], (CBOR, FIDO))
    units = {}
    for pkg, rows in value["cmake"].items():
        units.update(_cmake(rows, pkg, target, actual, report["build_files"][pkg + "/out/compile_commands.json"]))
    openssl = value["openssl_sources"]
    _exact(openssl, (obj for obj in actual if obj.startswith(SSL + "/")))
    for obj, source in openssl.items():
        need(_owner(source, target) == SSL and source.endswith((".c", ".s", ".S")),
             "unexpected OpenSSL translation unit")
        cwd = root / "native" / SSL
        args = actual[obj]["argv"]
        need(_location(root, cwd, args[-1], target) == "native/" + source, "OpenSSL source mapping drift")
        units[obj] = cwd, source, report["build_files"][SSL + "/configdata.pm"]
    need(units.keys() == actual.keys(), "missing crypto or CMake compile evidence")
    links = {image["linker_command"]: name for name, image in images.items()}
    need(len(links) == len(images), "ambiguous link identity")
    for digest, row in value["commands"].items():
        raw = json.dumps(row, sort_keys=True).encode()
        need(len(raw) <= LIMIT and _sha(raw) == digest, "changed compiler command")
        command, obj = _cc(raw, target)
        if command["kind"] == "object":
            cwd = root / "native" / command["cwd"]
            src = _location(root, cwd, command["source"], target)
            need(obj not in units and src.startswith("native/") and
                 _owner(src[7:], target) == _owner(obj, target), "duplicate or foreign compilation")
            units[obj] = cwd, src[7:], digest
        else:
            need(digest in links, "unselected final link")
            name = links.pop(digest)
            image = images[name]
            need(command["link.map"] == image["link_map"] and
                 command["sha256"] == image.get("linked", image.get("built")), "stale linker evidence")
            if name in audit.OWNERS:
                need(command["kind"] == "program" and Path(obj).name == name and
                     _owner(obj, target) == audit.OWNERS[name], "wrong program link target")
            else:
                need(command["kind"] == "shared" and _owner(obj, target) == audit.LINUX[Path(name).name],
                     "wrong shared object owner")
    need(not links and units.keys() == compiled, "incomplete compiler or link observation set")
    return units


def _kerberos(key, original):
    """Reconstruct only the three dated changes from approved materials."""
    if key.endswith("plugins.c"):
        recipe = _read(Path(__file__).with_name("linux_libs.sh"))
        start = b'replace("util/support/plugins.c", before, b' + b"'" * 3
        fragment = recipe.split(start)[1].split(b"'" * 3 + b" + before)")[0]
        marker = b"    if (!err) {\n        err = krb5int_plugin_file_handle_array_init (&h);"
        changed = original.replace(marker, fragment + marker)
    else:
        folder = b"libkrb5" if key.endswith("locate_kdc.c") else b"authdata"
        changed = original.replace(b'LIBDIR "/krb5/plugins/' + folder + b'"',
                                   b'"$ORIGIN/krb5/plugins/' + folder + b'"')
    audit._krb_change(key, original, changed)
    return _sha(changed)


def _sources(value, target, report, pristine):
    """Reconcile observed compiler inputs against independent source bytes.

    An emitted file is identified by its digest and rule inputs. A receipt
    for generated code is not a second compilation of that code.
    """
    changes = native.changes()
    observed = {}
    sizes = {}
    generated_keys = set()
    for key, info in value["inputs"].items():
        if key.startswith("/"):
            continue
        origin = info["origin"]
        source = origin[7:] if origin.startswith("native/") else value["headers"][key]
        if key.startswith("native/") and key != origin:
            need(not _private(pristine, key[7:]).is_file() or _private(pristine, key[7:]).is_symlink(),
                 "redirected upstream compiler input")
        need(observed.setdefault(source, info["sha256"]) == info["sha256"], "conflicting header identities")
        need(sizes.setdefault(source, info["size"]) == info["size"], "conflicting header sizes")
        if not (pristine / source).exists():
            generated_keys.add(source)
    generated_keys.update(SSL + "/" + key for key in value["openssl_generators"])
    need(value["generated"].keys() == generated_keys, "missing or surplus generated file")
    for key, info in value["generated"].items():
        _exact(info, ("size", "sha256"))
        identity._hex(info["sha256"])
        need(_owner(key, target) in PACKAGE | set(audit.LINUX.values()) and not (pristine / key).exists()
             and type(info["size"]) is int and 0 <= info["size"] <= LIMIT, "invalid generated observation")
        need(observed.setdefault(key, info["sha256"]) == info["sha256"], "inconsistent generator output")
        need(sizes.setdefault(key, info["size"]) == info["size"], "inconsistent generated size")
    need(report["sources"].keys() <= observed.keys(), "missing observed native source")
    expected = _recipes_for_headers(report, target)
    need(expected.items() <= value["openssl_generators"].items(), "missing OpenSSL generator identity")
    for output, rule in value["openssl_generators"].items():
        need(output.endswith((".S", ".s", ".c", ".h")) and rule.endswith((".in", ".pl")),
             "unsupported OpenSSL generator")
        _relative(output)
        need(SSL + "/" + output in value["generated"], "missing generated OpenSSL output")
        need(_digest(_private(pristine / SSL, rule)) == value["generators"][SSL + "/" + rule],
             "wrong OpenSSL generator material")
    for key, sha in observed.items():
        owner = _owner(key, target)
        rel = key.split("/", 1)[1]
        file = _private(pristine, key)
        reported = report["sources"].get(key)
        if reported:
            need(reported["sha256"] == sha, "wrong selected source identity")
        if file.is_file():
            before = _digest(file)
            if reported:
                need(reported.get("pristine") == before, "wrong pristine source")
            if key in changes:
                changed = native.adjust(_read(file), changes[key])
                need(_sha(changed) == sha and len(changed) == sizes[key], "unreviewed source change")
            elif before != sha:
                # Kerberos is patched in linux_libs.sh. Preserve the exact
                # reviewed added block's identifier, not arbitrary changed C.
                need(target != audit.MAC and owner == "krb5-1.22.3", "unexpected changed source")
                need(value["kerberos"].get(key) == [before, sha] and _kerberos(key, _read(file)) == sha,
                     "missing Kerberos transformation record")
            else:
                need(file.stat().st_size == sizes[key], "pristine header size changed")
        else:
            need(key in value["generated"], "unrecorded generated input")
            generator = (value["openssl_generators"].get(rel) if owner == SSL else
                         audit.GENERATORS.get(owner, {}).get(rel))
            if generator:
                path = owner + "/" + generator
                original = _digest(_private(pristine, path))
                need(value["generators"].get(path) == original, "missing generator input")
                if reported:
                    need(reported.get("generator") == path and reported.get("generator_sha256") == original,
                         "wrong generator attribution")
            elif owner == "rc-idn":
                import idn
                if rel == "config.h":
                    need(_sha(idn.CONFIG) == sha, "wrong IDN configuration")
                else:
                    raw = _read(_private(pristine / "libidn2-2.3.8/lib", rel))
                    need(_sha(idn.version_change(raw) if rel == "version.c" else raw) == sha,
                         "unverified IDN input")
            else:
                need(target != audit.MAC and owner in audit.LINUX.values()
                     and key in value["linux_rules"], "unknown generated input")
                if reported:
                    need(reported.get("rules") == value["linux_rules"][key], "changed Linux generator rules")
    for key, info in report["sources"].items():
        if "translator" in info:
            path = SSL + "/" + info["translator"]
            need(path in value["generators"] and value["generators"][path] == info["translator_sha256"],
                 "wrong assembly translator")
    expected = {SSL + "/" + rule for rule in value["openssl_generators"].values()}
    for key in generated_keys:
        pkg, rel = key.split("/", 1)
        if rule := audit.GENERATORS.get(pkg, {}).get(rel):
            expected.add(pkg + "/" + rule)
    expected.update(SSL + "/" + row["translator"] for row in report["sources"].values() if "translator" in row)
    need(value["generators"].keys() == expected, "missing or surplus generator material")
    need(value["kerberos"].keys() <= observed.keys(), "unreferenced Kerberos modification")
    _exact(value["linux_rules"], [key for key in generated_keys if key.split("/", 1)[0] in
                                  set(audit.LINUX.values()) - {"rc-idn"}])


def _script_inputs(report, pristine):
    updates = native.changes()
    result = {}
    for name in sorted(audit.SCRIPTS | audit.TEMPLATES):
        helper = name in audit.SCRIPTS
        path = (identity.CORE if helper else "share/git-core/templates/") + name
        source = audit.GIT + "/" + (name + ".sh" if helper else "templates/" + name)
        raw = _read(_private(pristine, source))
        after = _sha(native.adjust(raw, updates[source]) if source in updates else raw)
        generator = "tools/generate-script.sh" if helper else "templates/Makefile"
        result[path] = dict(source=source, before=_sha(raw), transformed=after, generator=generator,
                            generator_sha256=_digest(pristine / audit.GIT / generator),
                            sha256=audit.GENERATED_GIT.get(name, after))
    need(result == report["scripts"], "script or template observations disagree with upstream inputs")
    return result


def _validate(value, target, report, pristine):
    raw = identity.encode(value)
    need(len(raw) <= TOTAL, "compile evidence exceeds budget")
    # Additional rejection after the per-record vocabularies. The CMake
    # ignore list names excluded directories, never a selected input.
    checked = raw.replace(str(_root(target)).encode(), b"BUILD")
    checked = checked.replace(b"-DCMAKE_IGNORE_PREFIX_PATH=/opt/homebrew;/usr/local;/opt/local;/sw", b"")
    need(not re.search(rb"gh[pousr]_[a-zA-Z0-9]{20,}|github_pat_|authorization\s*:|"
                       rb"/(?:Users|home|root|opt|nix/store|private/var|var/folders|private/tmp|tmp)/|"
                       rb"(?:password|access_token|private.key)\s*[=:]|://|::(?:error|warning|set-|add-)",
                       checked, re.I), "forbidden content in compilation evidence")
    _exact(value, ("schema", "target", "sdk", "history", "settings", "objects", "commands", "depfiles",
                   "cmake", "archives", "inputs", "build_files", "openssl_generators", "openssl_sources",
                   "generators", "generated", "headers", "linux_rules", "kerberos", "scripts", "recipes", "toybox"))
    need(type(value["schema"]) is int and value["schema"] == 1 and value["target"] == target,
         "invalid compilation evidence schema or target")
    need(pristine.is_absolute() and pristine.resolve(strict=True) == pristine and pristine.is_dir(),
         "absolute authenticated source tree required")
    need(value["build_files"] == report["build_files"], "changed build inputs")
    expected = {} if target == audit.MAC else {name: _digest(Path(__file__).resolve().with_name(name))
                                               for name in ("idn.py", "linux_libs.sh")}
    need(value["recipes"] == expected, "different Linux build tooling")
    _exact(value["build_files"], (audit.GIT + "/GIT-BUILD-OPTIONS", audit.GIT + "/GIT-CFLAGS",
           audit.GIT + "/Makefile", audit.TOY + "/.config", audit.TOY + "/generated/build.sh",
           audit.SSH + "/Makefile", audit.SSH + "/config.h", SSL + "/configdata.pm", SSL + "/Makefile",
           CBOR + "/out/compile_commands.json", FIDO + "/out/compile_commands.json"))
    for digest in value["build_files"].values():
        identity._hex(digest)
    for key, digest in value["generators"].items():
        need(_owner(key, target) in PACKAGE and _digest(_private(pristine, key)) == digest,
             "generator differs from authenticated source")
    for key, rules in value["linux_rules"].items():
        need(target != audit.MAC and _owner(key, target) in audit.LINUX.values() and rules
             and rules.keys() <= {"Makefile", "config.status", "build/build.ninja", "src/config.status"},
             "unknown generated Linux record")
        for digest in rules.values():
            identity._hex(digest)
    for key, pair in value["kerberos"].items():
        need(target != audit.MAC and key in {"krb5-1.22.3/src/lib/krb5/os/locate_kdc.c",
             "krb5-1.22.3/src/lib/krb5/krb/authdata.c", "krb5-1.22.3/src/util/support/plugins.c"}
             and type(pair) is list and len(pair) == 2, "wrong Kerberos change")
        for digest in pair:
            identity._hex(digest)
    _inputs(value, target, report)
    need(value["toybox"] == _toybox(value["commands"], target, pristine, value["build_files"]),
         "changed Toybox command proof")
    _sources(value, target, report, pristine)
    _archives(value["archives"], report, target, value["objects"])
    need(value["scripts"] == _script_inputs(report, pristine), "changed installed script evidence")


def validate(value, target, report, pristine):
    """Offline replay. The consumer supplies independent, authenticated materials."""
    try:
        _validate(value, target, report, pristine)
    except (AttributeError, IndexError, KeyError, TypeError, RecursionError, UnicodeError) as error:
        raise ValueError("invalid or incomplete compile evidence") from error


def _configuration(build, target, report):
    settings, sources, generators = _configdata(_read(build / SSL / "configdata.pm"))
    ssh = _read(build / audit.SSH / "config.h").decode().splitlines()
    native.ssh_features(ssh)
    # Record the configure definitions, not surrounding comments or the
    # indented, conditional WORDS_BIGENDIAN branch in the upstream template.
    selected = {}
    for line in ssh:
        if line.startswith("#define "):
            _, key, value = line.split(maxsplit=2)
            need(key not in selected, "duplicate OpenSSH configuration")
            selected[key] = value
    toys = _read(build / audit.TOY / ".config").decode().splitlines()
    active = sorted(line[7:-2].lower() for line in toys if line.startswith("CONFIG_") and line.endswith("=y"))
    limits = {}
    for line in toys:
        if line.startswith("CONFIG_") and not line.endswith("=y"):
            key, number = line[7:].split("=", 1)
            need(number.isdigit() and key not in limits, "unexpected Toybox setting")
            limits[key] = int(number)
    compiled = _facts(report, target)[1]
    outputs = {key: SSL + "/" + sources[key.split("/", 1)[1]]
               for key in compiled if key.startswith(SSL + "/")}
    generated = {}
    for path, generator in generators.items():
        if path.endswith((".S", ".s", ".c", ".h")) and _private(build / SSL, path).is_file():
            if not (build.parent / "pristine" / SSL / path).exists():
                generated[path] = generator
    return dict(openssl=settings, ssh=selected, toybox=active, toybox_limits=limits), outputs, generated


def collect(root: Path, target: str, report: dict) -> dict:
    """Retain primary observations for a completed private native_audit.verify."""
    need(root == _root(target) and root.resolve(strict=True) == root and root.is_dir(), "unexpected build root")
    images, compiled = _facts(report, target)
    work, pristine = root / "native", root / "pristine"
    settings, openssl, generated = _configuration(work, target, report)
    cmake = {}
    for pkg in (FIDO, CBOR):
        data = _read(work / pkg / "out/compile_commands.json")
        cmake[pkg] = json.loads(data, object_pairs_hook=identity._object)
    sdk = ""
    if target == audit.MAC:
        argv = _parts(cmake[CBOR][0]["command"])
        sdk = argv[argv.index("-isysroot")+1]
    files = {path: _digest(_private(work, path)) for path in report["build_files"]}
    archives = {key: _archive(_read(_private(root, key))) for key in report["archives"]}
    value = dict(schema=1, target=target, settings=settings, cmake=cmake, sdk=sdk,
                 build_files=files, commands={}, openssl_sources=openssl, openssl_generators=generated,
                 objects={}, archives=archives, depfiles={}, inputs={}, headers={}, generators={}, generated={}, kerberos={},
                 linux_rules={}, scripts=_script_inputs(report, pristine),
                 recipes={} if target == audit.MAC else {name: _digest(root / "recipes" / name)
                                                          for name in ("idn.py", "linux_libs.sh")})
    links = {image["linker_command"] for image in images.values()}
    deps = {}
    for entry in (root / "maps/cc").iterdir():
        need(re.fullmatch("tmp[a-z0-9_]{8}", entry.name), "unrecognized compiler record directory")
        raw = _read(entry / "command.json")
        digest = _sha(raw)
        command = json.loads(raw, object_pairs_hook=identity._object)
        if command["status"] or (command["kind"] != "object" and digest not in links):
            continue
        command, obj = _cc(raw, target)
        if command["kind"] == "object":
            if obj not in compiled or (obj in report["units"] and report["units"][obj]["command"] != digest):
                continue
            deps[obj] = entry / "inputs.d" if "inputs.d" in command else None
        value["commands"][digest] = command
    value["toybox"] = _toybox(value["commands"], target, pristine, files, work)
    value["history"] = _stages(root, target, sdk, generated, value["commands"])
    for key in compiled:
        path = _private(work, key)
        if key.startswith(SSL + "/"):
            dep = path.with_suffix(".d")
            dep = dep if dep.is_file() else None
        elif key.startswith((CBOR + "/", FIDO + "/")):
            dep = Path(str(path) + ".d")
        else:
            dep = deps[key]
        digest = None
        if dep:
            data = _read(dep)
            digest = _sha(data)
            value["depfiles"][digest] = data.decode("ascii")
        value["objects"][key] = dict(sha256=_digest(path), size=path.stat().st_size, depfile=digest)
    _inputs(value, target, report, collect_root=root)
    generator_keys = {SSL + "/" + rule for rule in generated.values()}
    keys = {row["origin"][7:] for row in value["inputs"].values() if row["origin"].startswith("native/")}
    keys.update(value["headers"].values())
    keys.update(SSL + "/" + name for name in generated)
    for key in keys:
        pkg, rel = key.split("/", 1)
        generator = audit.GENERATORS.get(pkg, {}).get(rel)
        if generator:
            generator_keys.add(pkg + "/" + generator)
        if not (pristine / key).exists():
            path = _private(work, key)
            value["generated"][key] = dict(sha256=_digest(path), size=path.stat().st_size)
        if pkg == "krb5-1.22.3" and (pristine / key).is_file():
            before = _digest(pristine / key)
            after = _digest(work / key)
            if before != after:
                audit._krb_change(key, _read(pristine / key), _read(work / key))
                value["kerberos"][key] = [before, after]
        if pkg in audit.LINUX.values() and pkg != "rc-idn" and not (pristine / key).exists():
            rules = {name: _digest(work / pkg / name) for name in (
                "config.status", "Makefile", "src/config.status", "build/build.ninja")
                if (work / pkg / name).is_file()}
            need(any(Path(key).name.encode() in _read(work / pkg / name) for name in rules),
                 "missing generated input rule")
            value["linux_rules"][key] = rules
    for row in report["sources"].values():
        if "generator" in row:
            generator_keys.add(row["generator"])
        if "translator" in row:
            generator_keys.add(SSL + "/" + row["translator"])
    value["generators"] = {name: _digest(_private(work, name)) for name in sorted(generator_keys)}
    validate(value, target, report, pristine)
    return value


def _inputs(value, target, report, *, collect_root=None):
    root = _root(target)
    units = _records(value, target, report)
    _exact(value["objects"], units)
    paths = value["inputs"]
    seen, seen_deps = set(), set()
    installed = value["headers"]

    def observe(token):
        private = not token.startswith("/")
        if collect_root and token not in paths:
            path = root / token
            actual = path.resolve(strict=True)
            if private:
                need(actual.is_relative_to(root), "private input escaped the build")
                origin = str(actual.relative_to(root))
            else:
                need(_platform(str(actual), target), "system header escaped the reviewed SDK")
                origin = str(actual)
            paths[token] = dict(origin=origin, size=actual.stat().st_size, sha256=_digest(actual))
        record = paths[token]
        _exact(record, ("origin", "sha256", "size"))
        identity._hex(record["sha256"])
        need(type(record["size"]) is int and 0 <= record["size"] <= LIMIT, "invalid header size")
        origin = record["origin"]
        seen.add(token)
        if not private:
            need(_platform(str(_word(origin)), target) and str(_relative(origin[1:])) == origin[1:],
                 "foreign system header")
            return token
        need(_location(root, root, origin, target) == origin and not origin.startswith("/"),
             "foreign private header")
        if token.startswith("native/"):
            need(origin.startswith("native/") and _owner(origin[7:], target) == _owner(token[7:], target),
                 "cross-package header substitution")
            return origin[7:]
        if collect_root and token not in installed:
            provider, kind, rel = token.split("/", 2)
            need(kind == "include", "unqualified header")
            package = {"cbor": CBOR, "fido2": FIDO, "crypto": SSL}.get(provider)
            build = root / "native"
            if package:
                options = (build / package / p / rel for p in ("include", "src", "out", "out/src"))
            else:
                need(target != audit.MAC and provider == "prefix", "unexpected headers")
                options = (p for pkg in set(audit.LINUX.values())
                           for p in (build / pkg).rglob(Path(rel).name))
            matching = {p.resolve() for p in options if p.is_file() and p.resolve().is_relative_to(build)
                        and _digest(p.resolve()) == record["sha256"]}
            need(len(matching) == 1, "missing or ambiguous copied header")
            installed[token] = str(matching.pop().relative_to(build))
        need(origin == token and token in installed, "unknown installed header")
        key = installed[token]
        owner = _owner(key, target)
        package = {"cbor": CBOR, "fido2": FIDO, "crypto": SSL}.get(token.partition("/")[0])
        need((owner == package or (token.startswith("prefix/include/") and owner in audit.LINUX.values()))
             and Path(token).name == Path(key).name, "wrong installed header owner")
        return key

    for obj, (cwd, source, digest) in units.items():
        physical = value["objects"][obj]
        _exact(physical, ("sha256", "size", "depfile"))
        identity._hex(physical["sha256"])
        need(type(physical["size"]) is int and 0 < physical["size"] <= LIMIT, "invalid object length")
        dep = physical["depfile"]
        if dep:
            raw = value["depfiles"][dep]
            need(_sha(raw.encode()) == dep, "dependency digest changed")
            seen_deps.add(dep)
            tokens = set(_dep(raw, root, cwd, target, obj))
        else:
            need(dep is None and source.endswith((".s", ".S", ".asm")), "lost dependency file")
            tokens = {"native/" + source}
        need("native/" + source in tokens, "depfile omits primary source")
        origins = {token: observe(token) for token in tokens}
        if digest in value["commands"]:
            cmd = value["commands"][digest]
            need(cmd["sha256"] == physical["sha256"] and cmd.get("inputs.d") == dep and cmd["inputs"] ==
                 {k: paths[k]["sha256"] for k in tokens if not k.startswith("/")}, "changed compiler input or output")
        if obj in report["units"]:
            unit = report["units"][obj]
            need(unit["command"] == digest and unit["sha256"] == physical["sha256"] and unit["depfile"] == dep
                 and unit["source"] == origins.pop("native/" + source)
                 and unit["dependencies"] == sorted(set(origins.values())), "compilation does not match link evidence")
    need(seen == paths.keys() and seen_deps == value["depfiles"].keys()
         and installed.keys() == {k for k in seen if not k.startswith(("/", "native/"))}
         and report["installed_headers"].items() <= installed.items(),
         "orphan or missing header evidence")
    return units
