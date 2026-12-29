"""Source boundary for the Unix umbrella and process handle interfaces.

These observations characterize the reviewed sources. Actual selection
requires the independent compiler, object and installed-image evidence.
The GHC source archive is a build input and stays outside the release.
"""

import hashlib
from pathlib import Path
import tarfile

import archives
from gmp import need
import identity
import provenance
from rebuild import RECIPES
import sources


HERE = Path(__file__).resolve().parent
BOOT = "ghc-9.10.3-src.tar.xz"
BASE = "ghc-9.10.3/libraries/"
# Reviewed independently from the packaged metadata. The first digest
# covers app/, test/ and repoconductor.cabal. The second covers the kit
# recipes. Both use canonical JSON mapping relative paths to SHA-256.
PROJECT = "19e8c99969668b6911181624bb69d79bedefc66e7df860203893eeebb58d52c1"
SCRIPTS = "0fa92ecb805148cadb0334d4d812471dbbbb1c743575ba0483e32ad6c242505d"
ANCHORS = {
    "process/System/Process/CommunicationHandle.hs": "0cc87635362ebc180e5e303c503b610d5dd2a4971d535f0af13f4f4e254d9ba6",
    "process/System/Process/CommunicationHandle/Internal.hsc": "74f524bbd01dce798eecd7f6fbc6505b410124962e283047f5ec0fc1bf110ae1",
    "process/cbits/posix/common.h": "f9b6818cf89d2c016c5d421caa9e2558826387468e61521e5e934bf8c2e12b28",
    "process/cbits/posix/find_executable.c": "23ea1febdc92cd063c1618fc97d330fbcfe07691d7eeffb59b89b0b5f711d682",
    "process/cbits/posix/fork_exec.c": "64688ee70196295e89c75ab6cc76ad0e4c6ede888493a0c346f807ed73079c5c",
    "process/cbits/posix/posix_spawn.c": "468a6da70028d8aecc88ffbf386cc770e7aecb46ab856c30aecdd9f6c1e206e3",
    "process/cbits/posix/runProcess.c": "21ac404c9ee3b9bab87ffffce8ced594daaec013118baf5496d21664b358c9a1",
    "process/cbits/win32/runProcess.c": "e314c17c94cffade6b3842a8af992a3d3da830116f7cbfb66235f7d4f8f47a5d",
    "process/configure.ac": "d5fe2d7a9dcd47c075ecafbade722516f286ca20379103855e587746c2a1239a",
    "process/include/HsProcessConfig.h.in": "67bd43f3e9b9330e96b9a65be65acc491939114b0f3bc8a055627a8d9b236a6b",
    "process/include/processFlags.h": "29bf332c06f209b84d3bfe7bbcd9a128c07337a270cbda3b5d0507dc178537ee",
    "process/include/runProcess.h": "f1be23a4103faf98be3914be2bffbf687a5d9a25531e8bdb06bc2f15cfcc8376",
    "process/process.cabal": "6def2e07c317f52f4d30c43e92f97b7bc5f7c27cb1270d386b15dce429e1180f",
    "unix/System/Posix.hs": "ddd30a9de67a059341eb29e63104b3c1f4355abf18ddd417efcb163aaecfab29",
    "unix/System/Posix/ByteString.hs": "ce81d3d5e78c493035d5b34b84f2a9b5677a7e490761cf33000538e010ec0a01",
    "unix/System/Posix/DynamicLinker.hsc": "4112dfce46e33cc5a663a5a8c963aa74b1ada515f45a88092025e82f9b4f0f1f",
    "unix/System/Posix/DynamicLinker/ByteString.hsc": "39a9065890e8e2e21ec826dd196fe79d7e9d14c4728c6e85059b15321a8f6151",
    "unix/System/Posix/DynamicLinker/Common.hsc": "9b3674ddba4ab48e513595034fac259262e36abec1ae7729d915593d28f77adb",
    "unix/System/Posix/DynamicLinker/Module.hsc": "0b0d16a25a63a043ca1a41e1498599145f8826dca284fc538628a98d36815300",
    "unix/System/Posix/DynamicLinker/Module/ByteString.hsc": "ef60f8f48860382f779effe5623bd66a51fe9d0c229ddb1c0d8940dc70fad7a3",
    "unix/System/Posix/DynamicLinker/Prim.hsc": "ad66d3be4581f062bff7ea5131aa02793cf94d6f7593a361c57c208b3d52a5ca",
    "unix/System/Posix/PosixString.hs": "3097a52669279c9525820efc4f09c77a7ad3ccc34e2e2ccd3d6470d93213497e",
    "unix/System/Posix/Resource.hsc": "3668d83381ac80ffef330fe6d86c6a312e31204a99f112b3fdc7cfedcb604a86",
    "unix/cbits/HsUnix.c": "0b856ee981c7ec62586a9031dd39e9b4ca99413765b7989944a3d1bd2da7a877",
    "unix/cbits/execvpe.c": "bdbe5efed3ad95e78e3056548232fb7aa66beb6fed8a3bfffe7ae76366feb5ec",
    "unix/configure.ac": "82e733197ec2802a720a068983237db807d0bc2b47f65ab32e0e5b608019e152",
    "unix/include/HsUnix.h": "b60568bd3644f329f145d485b0e6a98e0397ef89023f6eb5d6d7a423316f96cc",
    "unix/include/HsUnixConfig.h.in": "260b30bd9aa28bd9d29167281cb596b2020b323a92d62e5a3b7c14df82a93764",
    "unix/include/execvpe.h": "4b0a0699ee949e741fa3588f1253a00cddf91ca79a8eca3c46443988e8475040",
    "unix/unix.cabal": "1f5f3cf31be1a052ab2d7caebc5185888adeca0c6606c6bc7e45223d09cca9f0",
}

# Each fact names the line range and identifiers in an exact, pinned file.
# Keep the C definitions separate from conditional Haskell foreign imports.
DYNAMIC = "System.Posix.DynamicLinker"
POSIX = "unix/System/Posix/"
HANDLE = "process/System/Process/CommunicationHandle"
FACTS = {
    "unix/unix.cabal": [
        (2, 3, "package", "unix 2.8.7.0"),
        (90, 92, "exposed", "System.Posix System.Posix.ByteString System.Posix.PosixString"),
        (115, 119, "exposed", " ".join(DYNAMIC + tail for tail in
                                      (".Module", ".Module.ByteString", ".Prim", ".ByteString", ""))),
        (150, 150, "other-module", DYNAMIC + ".Common"),
        (165, 168, "native-c", "javascript cbits/HsUnix.c cbits/execvpe.c")],
    "process/process.cabal": [
        (2, 3, "package", "process 1.6.26.1"),
        (62, 63, "exposed", "System.Process.CommunicationHandle System.Process.CommunicationHandle.Internal"),
        (67, 69, "windows-only", "windows cbits/win32/runProcess.c"),
        (77, 88, "posix-only", "unix javascript cbits/posix/runProcess.c cbits/posix/fork_exec.c "
                               "cbits/posix/posix_spawn.c cbits/posix/find_executable.c System.Process.Posix")],
    "unix/System/Posix.hs": [
        (33, 33, "reexport", DYNAMIC), (35, 35, "comment", DYNAMIC + ".Module"),
        (54, 54, "import-hiding", DYNAMIC + " Default"), (55, 55, "comment", DYNAMIC + ".Module"),
        (57, 84, "block-comment", "dlfcn.h " + DYNAMIC)],
    POSIX + "ByteString.hs": [
        (46, 46, "reexport", DYNAMIC + ".ByteString"), (48, 48, "comment", DYNAMIC + ".Module.ByteString"),
        (68, 68, "import-hiding", DYNAMIC + ".ByteString Default"),
        (69, 69, "comment", DYNAMIC + ".Module.ByteString")],
    POSIX + "PosixString.hs": [
        (46, 46, "comment", DYNAMIC + ".ByteString"), (48, 48, "comment", DYNAMIC + ".Module.ByteString"),
        (69, 69, "comment", DYNAMIC + ".ByteString"), (70, 70, "comment", DYNAMIC + ".Module.ByteString")],
    POSIX + "Resource.hsc": [(163, 197, "block-comment", "System.Posix")],
    HANDLE + ".hs": [(23, 23, "import", "System.Process.CommunicationHandle.Internal")],
    HANDLE + "/Internal.hsc": [
        (17, 43, "cpp-else", "mingw32_HOST_OS"),
        (59, 62, "posix-import-list", "System.Posix Fd(..) FdOption(..) setFdOption"),
        (248, 248, "cpp-not", "mingw32_HOST_OS"),
        (263, 266, "posix-use", "createPipeFd setFdOption Fd CloseOnExec")],
    POSIX + "DynamicLinker.hsc": [
        (17, 17, "reexport", DYNAMIC + ".Prim"),
        (49, 50, "import", DYNAMIC + ".Common " + DYNAMIC + ".Prim")],
    POSIX + "DynamicLinker/ByteString.hsc": [
        (18, 18, "reexport", DYNAMIC + ".Prim"),
        (50, 51, "import", DYNAMIC + ".Common " + DYNAMIC + ".Prim")],
    POSIX + "DynamicLinker/Common.hsc": [
        (17, 17, "reexport", DYNAMIC + ".Prim"), (51, 51, "import", DYNAMIC + ".Prim")],
    POSIX + "DynamicLinker/Module.hsc": [
        (13, 13, "origin-comment", "GModule.chs c2hs"),
        (60, 61, "import", DYNAMIC + " " + DYNAMIC + ".Common")],
    POSIX + "DynamicLinker/Module/ByteString.hsc": [
        (14, 14, "origin-comment", "GModule.chs c2hs"),
        (60, 60, "import-hiding", DYNAMIC + ".Module moduleOpen"),
        (61, 62, "import", DYNAMIC + ".Prim " + DYNAMIC + ".Common")],
    POSIX + "DynamicLinker/Prim.hsc": [
        (16, 16, "origin-comment", "GModule.chs c2hs"),
        (63, 65, "conditional-ffi", "HAVE_RTLDNEXT __hsunix_rtldNext"),
        (70, 71, "conditional-ffi", "HAVE_RTLDDEFAULT __hsunix_rtldDefault"),
        (88, 92, "conditional-capi", "HAVE_DLFCN_H c_dlopen c_dlsym c_dlerror c_dlclose"),
        (93, 98, "fallback-ccall", "c_dlopen c_dlsym c_dlerror c_dlclose")],
    "unix/configure.ac": [(291, 300, "probe", "RTLD_NEXT HAVE_RTLDNEXT"),
                          (305, 314, "probe", "RTLD_DEFAULT HAVE_RTLDDEFAULT")],
    "unix/include/HsUnixConfig.h.in": [(313, 317, "template", "HAVE_RTLDDEFAULT HAVE_RTLDNEXT")],
    "unix/include/HsUnix.h": [(103, 105, "declaration", "HAVE_RTLDNEXT __hsunix_rtldNext"),
                              (107, 109, "declaration", "HAVE_RTLDDEFAULT __hsunix_rtldDefault")],
    "unix/cbits/HsUnix.c": [(11, 11, "definition", "__hsunix_get_environ"),
                            (13, 15, "conditional-definition", "HAVE_RTLDNEXT __hsunix_rtldNext RTLD_NEXT"),
                            (17, 19, "conditional-definition", "HAVE_RTLDDEFAULT __hsunix_rtldDefault RTLD_DEFAULT"),
                            (22, 29, "definition", "__hsunix_push_module I_PUSH")],
    "unix/cbits/execvpe.c": [(70, 74, "definition", "__hsunix_execvpe HAVE_EXECVPE")],
    "process/cbits/posix/runProcess.c": [(130, 130, "definition", "runInteractiveProcess")],
    "process/cbits/posix/fork_exec.c": [(125, 125, "definition", "do_spawn_fork")],
    "process/cbits/posix/posix_spawn.c": [(16, 18, "fallback", "USE_POSIX_SPAWN do_spawn_posix"),
                                         (100, 100, "definition", "do_spawn_posix")],
    "process/cbits/posix/find_executable.c": [(121, 121, "definition", "find_executable")],
}


def _boot(pin, path=None):
    files = {BASE + name: sha for name, sha in ANCHORS.items()}
    if path is not None:
        raw, _ = provenance.inspect_source(path, pin, set(files))
        for name, digest in files.items():
            need(provenance.sha(raw[name]) == digest, "changed boot source")
        for name, spans in FACTS.items():
            lines = raw[BASE + name].splitlines()
            for start, end, kind, words in spans:
                body = b"\n".join(lines[start-1:end]).strip()
                need(1 <= start <= end <= len(lines) and all(t.encode() in body for t in words.split()),
                     "unmatched boot source observation")
                if kind in ("comment", "origin-comment"):
                    need(body.startswith(b"--"), "active declaration instead of source comment")
                if kind == "block-comment":
                    need(body.startswith(b"{-"), "missing source comment opening")
    facts = {BASE + name: [dict(first=a, last=b, kind=k, names=s.split()) for a, b, k, s in rows]
             for name, rows in FACTS.items()}
    return dict(archive=BOOT, sha256=pin, files=files, facts=facts)


# Only these exact, reviewed attribution and origin records may cite the
# sensitive modules. The generated JSON differs by platform and scope.
def _credits(target):
    origins = {
        "macos-arm64": "1b5b8efdd0c513fd0006d4f56da88f40a04430f6cd2cc4c581bcc3958b146228",
        "linux-arm64": "08bc5242c45a1d968757de5652cff03f05eab69aecf08df4b2e6c6172ceb4449",
        "linux-x64": "e0dc8ca1a6ba1038afa8bda7cfdbc6943e7a6299d26b3bc62b6964ec2db051f4",
    }
    refs = ("c1eeb82fa510c096864186b3f571e3bdc59c984ac2e24b6853185716b626e259" if target == "macos-arm64"
            else "fe40ef20198ebead35bc084d1671a71f7b9750312c1f566de329a9dd89b2e94e")
    return {
        "credits.json": provenance.CREDIT_DIGEST,
        "embedded.json": "6328eb516cee6d487d330bfdf983991a06cc99adae5958cfff4f42e4c81f5caa",
        "references.json": "1088ae8de858cb36dc2bcbdc386d12f29248b106a07c3eec5d1a9734b596571b",
        "embedded/ORIGINS.json": origins[target],
        "references/ORIGINS.json": refs,
        "embedded/unix/ATTRIBUTIONS.txt": "ab596b0babc7d37c046302f1bd78117255d4f8da2c0b63e15c43d0174cee7011",
    }


# Additional content checks, including files with unrelated names and
# templates copied into other sources. Exact kit and upstream identities
# are mandatory independently of these recognizable identifiers.
MARKERS = (b"GModule.chs", b"System.Posix.DynamicLinker", b"System/Posix/DynamicLinker",
           b"SystemziPosixziDynamicLinker", b"System.Process.CommunicationHandle",
           b"module System.Posix (", b"module System.Posix.ByteString (",
           b"__hsunix_rtld", b"packRTLDFlag", b"throwDLErrorIf", b"haveRtldNext")


def _screen(name, data):
    need(not any(key in name or key in data for key in MARKERS), "sensitive source in delivered material")
    digest = provenance.sha(data)
    need(digest not in ANCHORS.values(), "copied boot source in delivered material")
    return digest


def _survey(path, pin):
    """Cover even nonbuilt regular members, as data, without following links."""
    need(archives.digest(path) == pin, "changed delivered source archive")
    ordered = hashlib.sha256()
    count = total = 0
    with tarfile.open(path, "r|*") as archive:
        for record in archive:
            count += 1
            total += record.size
            need(count <= 250000 and total <= 8 << 30 and 0 <= record.size <= 256 << 20
                 and not record.sparse, "unexpected source archive extent")
            name = record.name.encode()
            if record.isfile():
                with archive.extractfile(record) as stream:
                    data = stream.read()
                need(len(data) == record.size, "short source archive member")
            else:
                need(record.isdir() or record.issym() or record.islnk(), "unexpected source archive member")
                data = record.linkname.encode()
            digest = _screen(name, data)
            ordered.update(identity.encode([record.name, record.type.hex(), record.size, digest]))
    need(count and total, "empty source archive")
    return dict(sha256=pin, ordered_members=ordered.hexdigest(), count=count, size=total)


def _delivery(files, target, inventory, pins):
    def group(prefix):
        return {key[len(prefix):]: sha for key, sha in inventory.items() if key.startswith(prefix)}

    credits = _credits(target)
    need(credits.items() <= inventory.items(), "unrecognized credit for compiler source")
    project = group("source/project/")
    need({"LICENSE", "CHANGELOG.md"} <= project.keys(), "missing project declarations")
    code = {k: v for k, v in project.items() if k not in ("LICENSE", "CHANGELOG.md")}
    need(provenance.sha(identity.encode(code)) == PROJECT, "wrong project source boundary")
    scripts = group("source/scripts/")
    need(scripts.keys() == set(RECIPES) and provenance.sha(identity.encode(scripts)) == SCRIPTS
         and all(archives.digest(HERE / name) == digest for name, digest in scripts.items()),
         "unreviewed or mixed recipe tools")
    expected = {k: v["sha256"] for k, v in pins.items() if v["kind"] in ("native", "haskell")}
    need(group("source/archives/") == expected, "wrong source archive set or digest")
    need({k.split("/")[0] for k in group("source/")} == {"project", "scripts", "archives", "build.json"},
         "unexpected source kit member")
    for name, digest in inventory.items():
        if name in credits or name.startswith("source/archives/"):
            continue
        path = files / name
        need(not name.lower().endswith((".tar", ".gz", ".xz", ".bz2", ".zip", ".a", ".o", ".hi", "_hi"))
             and path.stat().st_size <= 32 << 20, "unexpected archive or object in materials")
        need(_screen(name.encode(), path.read_bytes()) == digest, "changed material during inspection")
    survey = {key: _survey(files / "source/archives" / key, pin) for key, pin in expected.items()}
    return dict(archives=survey, credits=credits, project=code, recipes=scripts,
                materials=provenance.sha(identity.encode(inventory)))


def _record(tree, path=None):
    need(isinstance(tree, Path) and tree.resolve(strict=True) == tree and tree.is_dir(),
         "expected physical release tree")
    files = tree / "licenses"
    need(files.resolve(strict=True) == files and files.is_dir(), "expected physical material tree")
    inventory = provenance._tree(files)
    need("source/build.json" in inventory, "missing source kit")
    build = identity.decode((files / "source/build.json").read_bytes())
    identity._fields(build, ("target", "tag", "epoch"), "source kit")
    identity._number(build["epoch"], "source epoch", 2**32-1)
    target = build["target"]
    pins = sources.lock(target)
    need(pins[BOOT]["kind"] == "boot", "wrong compiler source scope")
    return dict(schema=1, target=target, ghc=_boot(pins[BOOT]["sha256"], path),
                delivery=_delivery(files, target, inventory, pins))


def collect(ghc_tar_path, tree):
    """Read pinned GHC sources and the actual extracted materials in the builder."""
    need(isinstance(ghc_tar_path, Path) and ghc_tar_path.name == BOOT
         and ghc_tar_path.resolve(strict=True) == ghc_tar_path, "wrong compiler source path")
    return _record(tree, ghc_tar_path)


def validate(value, tree):
    """Recheck the shipped files and all reviewed source facts after expiry.

    The caller independently binds the original observation and must match
    the returned target to its expected native job. No network or rebuild.
    """
    try:
        need(type(value) is dict and identity.encode(value) == identity.encode(_record(tree)),
             "changed or incomplete source evidence")
        return value["target"]
    except (TypeError, RecursionError, UnicodeError) as error:
        raise ValueError("invalid compiler source evidence") from error
