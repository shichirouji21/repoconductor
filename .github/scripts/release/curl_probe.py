"""Offline CA option and backend evidence after loader and source review.

The packaged Git answers configuration queries and capabilities requests.
A separate control executes the selected pinned Git statements on a fresh
easy handle. It observes arguments and return codes without tracing or
changing the installed Git or libcurl.
"""
import hashlib
import os
from pathlib import Path
import re
import subprocess
from types import SimpleNamespace

import archives
import identity
import targets
from runtime_probe import require
from transport_probe import CAPABILITIES, PROXIES, check_reply, invoke

GIT = "git-2.56.1/"
MAC = "macos-arm64"
URL = "https://fixture.invalid/repo/"
BUNDLE = "/etc/ssl/certs/ca-certificates.crt"
APPLE = "/etc/ssl/cert.pem"
PINS = {
    "http.c": "75e8d36a171c111704c4b5f2e122b6bd0ba278a7f32358bea8cb3790ce8475b3",
    "remote-curl.c": "6fbb100e3ae0617b203880bd1359414c4b21d2769b3e8523dbd0b484923a8624",
    "urlmatch.c": "a2e11d4e8ee2db43409cbb65a90b3f11ceb63aa5e2d186efed1ead0dd8cd5d97",
    "config.c": "eb3fa62bc57b07d9cbc5622d5d7c8fe04cc4efa96bd9d5abdcce1dcd7db3cb26",
    "builtin/config.c": "9360f89a1ab3a451cc0be20c2eaa520dbcb5ef10345fada3fdc05c0c169765ad",
    "git-curl-compat.h": "8791a116f8c673b5be28c11f4640493a9459b83d67d33b686d646188c66f9b23",
}


def _subset(source):
    require(hashlib.sha256(source).hexdigest() == PINS["http.c"], "unreviewed HTTP source")
    lines = source.splitlines(keepends=True)

    def excerpt(first, last):
        return b"".join(lines[first-1:last])

    # remote-curl.c:1592 calls http_init before the command loop. In http.c
    # urlmatch_config_entry dispatches to http_options (415-418, 1394-1403).
    # Environment overrides follow and get_curl_handle runs at line 1513.
    return b"".join([
        excerpt(46, 46), excerpt(67, 67), excerpt(69, 70), excerpt(79, 79),
        excerpt(152, 152), excerpt(165, 165), excerpt(1358, 1365),
        b"static void apply_git_options(CURL *result)\n{\n",
        excerpt(1472, 1473), excerpt(1480, 1481),
        b"\tif (curl_ssl_verify != 1) { exit(23); }\n\t{\n",
        excerpt(1130, 1133), b"\t}\n", excerpt(1203, 1216), b"}\n",
    ])


def _attest(root, tree, target):
    """Match the exact source and live object records behind both entry points."""
    evidence = identity.decode(identity._read(root / "runtime-link.json"))
    require(evidence["target"] == target, "wrong target for curl evidence")
    programs, units = evidence["programs"], evidence["units"]
    result = {}
    for rel, expected in PINS.items():
        name = GIT + rel
        source = evidence["sources"][name]
        require(source["pristine"] == source["sha256"] == archives.digest(root / "pristine" / name)
                == archives.digest(root / "native" / name) == expected, "changed Git HTTP input")
    for program, installed, required in (
            ("git", "git", ("builtin/config.c", "config.c", "urlmatch.c")),
            ("git-remote-http", "git-remote-https", ("remote-curl.c", "http.c", "config.c", "urlmatch.c"))):
        item = programs[program]
        key = identity.CORE + installed
        require(item["installed"][key] == archives.digest(tree / key) and
                item["link_map"] == archives.digest(root / "maps" / (program + ".map")),
                "unexpected HTTP helper or map")
        selected = {}
        for rel in required:
            obj = GIT + rel.removesuffix(".c") + ".o"
            unit = units[obj]
            require(item["objects"][obj]["live"] is True and unit["source"] == GIT + rel and
                    unit["sha256"] == archives.digest(root / "native" / obj), "missing live Git HTTP object")
            if rel == "http.c":
                require(GIT + "git-curl-compat.h" in unit["dependencies"], "missing Git curl header")
            selected[rel] = unit["sha256"]
        result[installed] = dict(sha256=item["installed"][key], link_map=item["link_map"], objects=selected)
    helper = (tree / identity.CORE / "git-remote-https").read_bytes()
    require(all(token + b"\0" in helper for token in (
        b"curl_easy_setopt", b"curl_global_sslset", b"GIT_SSL_CAINFO", b"GIT_SSL_CAPATH",
        b"GIT_SSL_NO_VERIFY")), "missing compiled Git curl options")
    return dict(sources=PINS, programs=result)


def _compile(root, tree, work, target):
    source = Path(__file__).with_suffix(".c").resolve(strict=True)
    include = work / "git-settings.inc"
    include.write_bytes(_subset((root / "native" / GIT / "http.c").read_bytes()))
    binary = work / "metadata"
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Werror", "-I", work]
    env = dict(HOME=str(work), TMPDIR=str(work), PATH="/usr/bin:/bin", LC_ALL="C",
               CLANG_MODULE_CACHE_PATH=str(work / "clang"))

    def run(*args):
        process = subprocess.run(args, cwd=work, env=env, stdin=subprocess.DEVNULL,
                                 capture_output=True, timeout=60)
        with (work / "compile.log").open("ab") as log:
            log.write(process.stdout + process.stderr)
        require(process.returncode == 0, "could not build private curl control")
        return process.stdout

    if target == MAC:
        sdk = Path(os.fsdecode(run("/usr/bin/xcrun", "--sdk", "macosx", "--show-sdk-path").strip()))
        require(sdk.is_absolute() and sdk.is_dir(), "missing Darwin SDK")
        header = sdk / "usr/include/curl/curl.h"
        flags += ["-arch", "arm64", "-isysroot", sdk]
        provider = Path("/usr/lib/libcurl.4.dylib")
    else:
        header = root / "prefix/include/curl/curl.h"
        require(archives.digest(header) == archives.digest(root / "pristine/curl-8.24.0/include/curl/curl.h"),
                "unexpected private libcurl header")
        flags += ["-I", root / "prefix/include", "-ldl"]
        provider = tree / "lib/libcurl.so.4"
        require(provider.resolve(strict=True) == provider, "unbound private libcurl")
    run("/usr/bin/cc", source, *flags, "-o", binary)
    targets.check_header(binary, target)
    return binary, provider, dict(control=archives.digest(source), subset=archives.digest(include),
                                  header=archives.digest(header.resolve(strict=True)), binary=archives.digest(binary),
                                  provider=str(provider) if target == MAC else archives.digest(provider))


def _metadata(reply, target, backend, expected):
    code, out, err = reply
    require(code == 0 and not err and out.endswith(b"\n"), "curl metadata probe failed")
    rows = [line.split("\t") for line in os.fsdecode(out).splitlines()]
    require(len(rows) >= 3 and len(rows[0]) == 5 and rows[0][0] == "defaults", "missing curl defaults")
    _, version, tls, file, directory = rows[0]
    require(re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+", version) and directory == "-"
            and file == (APPLE if target == MAC else BUNDLE), "unexpected curl trust defaults")
    if target == MAC:
        # In multi-SSL strings libcurl parenthesizes inactive backends.
        require(re.fullmatch(r"(?:\(SecureTransport\) )?(?:LibreSSL|OpenSSL)/[a-zA-Z0-9.]+|"
                             r"SecureTransport(?: \((?:LibreSSL|OpenSSL)/[a-zA-Z0-9.]+\))?", tls),
                "invalid Darwin TLS metadata")
        active = re.sub(r"\([^()]*\)", "", tls).strip()
        require(active == "SecureTransport" or re.fullmatch(r"(?:LibreSSL|OpenSSL)/[\w.]+", active),
                "unknown active Darwin TLS backend")
        selected = "secure-transport" if active == "SecureTransport" else "openssl"
    else:
        require(version == "8.24.0" and tls == "GnuTLS/3.8.14", "wrong Linux libcurl or GnuTLS")
        selected = "gnutls"
    require(not backend or selected == backend, "wrong active TLS backend")
    require(rows[1:3] == [["peer", "0", "1"], ["host", "0", "2"]], "certificate checks not enabled")
    # The per-handle setters are observed separately from CURLINFO_CA*.
    options = [(key, value) for key, value in zip(("dir", "file"), reversed(expected)) if value]
    require(len(rows) == len(options) + 3, "missing or extra CA options")
    returns = {}
    for row, (key, value) in zip(rows[3:], options, strict=True):
        require(len(row) == 3 and row[0] == key and row[2] == value, "wrong selected CA value")
        # SecureTransport does not document CAPATH support. Record an explicit
        # NOT_BUILT_IN or UNKNOWN_OPTION as well as a successful setter.
        allowed = {"0", "4", "48"} if key == "dir" and selected == "secure-transport" else {"0"}
        require(row[1] in allowed, "libcurl rejected a required CA option")
        returns[key] = int(row[1])
    return dict(version=version, tls=tls, active=selected, cainfo=file, capath=None, setters=returns)


def _settings(work):
    names = {}
    for label in ("general", "scoped", "environment"):
        file = work / (label + " cert.pem")
        directory = work / (label + " certificate directory")
        file.write_text("synthetic option value only\n")
        directory.mkdir()
        names[label] = (str(file), str(directory))
    general, scoped, env = (names[k] for k in ("general", "scoped", "environment"))

    def pair(scope, values):
        return [f"http.{scope}sslCAInfo={values[0]}", f"http.{scope}sslCAPath={values[1]}"]

    plain = pair("", general)
    matched = pair(URL + ".", scoped) + plain
    unmatched = pair("https://fixture.invalid/other/.", scoped)
    overrides = dict(GIT_SSL_CAINFO=env[0], GIT_SSL_CAPATH=env[1])
    absent = ("", "")
    return [
        ("defaults", [], {}, absent, absent),
        ("general", plain, {}, general, general),
        ("nonmatching", unmatched, {}, absent, absent),
        ("scoped", matched, {}, scoped, scoped),
        ("file-env", matched, {"GIT_SSL_CAINFO": env[0]}, scoped, (env[0], scoped[1])),
        ("dir-env", matched, {"GIT_SSL_CAPATH": env[1]}, scoped, (scoped[0], env[1])),
        ("both-env", matched, overrides, scoped, env),
    ]


def _exercise(f, git, binary, provider, target):
    backends = ("openssl", "secure-transport") if target == MAC else ("gnutls",)
    code, out, err = invoke(f, binary, provider, "fixture-unknown", "", "")
    require(code == 18 and not err and sorted(out.lower().splitlines()) ==
            sorted(b"available\t" + b.encode() for b in backends), "unexpected TLS backend inventory")
    observations = {}
    cases = _settings(f.box)
    for label, settings, overrides, configured, expected in cases:
        args = [word for value in settings for word in ("-c", value)]
        actual = []
        for key, value in zip(("http.sslCAInfo", "http.sslCAPath"), configured, strict=True):
            query = invoke(f, git, *args, "config", "get", "--url=" + URL, key, settings=overrides)
            require(query == ((0, os.fsencode(value) + b"\n", b"") if value else (1, b"", b"")),
                    "wrong URL-scoped Git configuration")
            actual.append(os.fsdecode(query[1].removesuffix(b"\n")))
        # An unset choice observes the library's real default. Explicit
        # Git choices must survive an opposite environment preference.
        choices = [("", "")]
        if label in ("defaults", "both-env"):
            choices.extend((b, "openssl" if b != "openssl" else "secure-transport") for b in backends)
        if label == "defaults":
            choices.extend(("", b) for b in (*backends, "fixture-unknown"))
        for choice, preference in choices:
            option = ["-c", "http.sslBackend=" + choice] if choice else []
            env = dict(overrides)
            if preference:
                env["CURL_SSL_BACKEND"] = preference
            reply = invoke(f, git, *args, *option, "remote-https", "probe", URL,
                           data=CAPABILITIES, settings=env)
            check_reply(reply, None, backends)
            metadata = invoke(f, binary, provider, choice, *actual, settings=env)
            selected = choice or (preference if preference in backends else "")
            observation = _metadata(metadata, target, selected, expected)
            for name, pair in (("configured", actual), ("selected", expected)):
                observation[name] = {key: Path(path).name.partition(" ")[0] if path else "default"
                                     for key, path in zip(("file", "dir"), pair, strict=True)}
            observation["preference"] = env.get("CURL_SSL_BACKEND")
            mode = choice or ("preference-" + preference if preference else "auto")
            observations[label + "/" + mode] = observation

    # In the actual helper an invalid matching pathname setting is rejected
    # before the environment override. An unrelated scope must not affect it.
    both = next(item[2] for item in cases if item[0] == "both-env")
    for key in ("sslCAInfo", "sslCAPath"):
        for scope in (URL, "https://other.invalid/repo/"):
            var = f"http.{scope}.{key}"
            reply = invoke(f, git, "-c", var, "remote-https", "probe", URL,
                           data=CAPABILITIES, settings=both)
            if scope == URL:
                code, out, err = reply
                require(code == 128 and not out and
                        f"missing value for 'http.{key.lower()}'".encode() in err and
                        b"command-line config" in err, "wrong CA rejection")
            else:
                check_reply(reply, None, backends)
    return dict(backends=list(backends), observations=observations, rejected_ca_settings=2)


def verify(root: Path, tree: Path, target: str, work: Path) -> dict:
    targets.check_host(target)
    require(all(p.resolve(strict=True) == p and p.is_dir() for p in (root, tree, work))
            and not any(work.iterdir()) and not work.is_relative_to(tree) and not tree.is_relative_to(work),
            "expected isolated curl probe paths")
    evidence = _attest(root, tree, target)
    binary, provider, control = _compile(root, tree, work, target)
    empty = work / "empty"
    empty.mkdir()
    f = SimpleNamespace(box=work, env=dict(
        HOME=str(empty), XDG_CONFIG_HOME=str(empty), TMPDIR=str(work), PATH=str(empty), LC_ALL="C",
        GIT_CEILING_DIRECTORIES=str(work.parent), GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null",
        GIT_ATTR_NOSYSTEM="1", GIT_TERMINAL_PROMPT="0", GIT_ALLOW_PROTOCOL="https",
        SSH_ASKPASS_REQUIRE="never", **PROXIES))
    core = tree / identity.CORE
    git = core / "git"
    require(invoke(f, git, "--exec-path") == (0, os.fsencode(core) + b"\n", b""),
            "unexpected HTTP helper directory")
    result = _exercise(f, git, binary, provider, target)
    store = Path(APPLE if target == MAC else BUNDLE)
    require(store.is_file() and store.stat().st_size > 0 and os.access(store, os.R_OK),
            "unavailable platform CA file")
    return dict(target=target, evidence=evidence, control=control, **result,
                limits="No transfer, certificate parsing or trust decision. Setter evidence comes from "
                       "the pinned Git subset, not a trace of a live connection. "
                       "Setter acceptance cannot prove backend support for a certificate directory.")
