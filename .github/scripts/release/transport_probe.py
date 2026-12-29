"""Offline transport checks for a verified native archive.

Only parse SSH configurations and ask the HTTP-family helpers for capabilities.
No connection, authentication, provider loading or TLS handshake is tested.
"""

import os
import time
from pathlib import Path
import shlex
import shutil
import subprocess
import tempfile

from runtime_probe import Fixture, GIT_CHILD, reap, require, script, observation
import targets


HOST = "fixture.invalid"
CAPABILITIES = b"capabilities\n\n"
# Even an accidental transfer would have an invalid proxy port and no
# inherited no_proxy exceptions. There are no transfer commands in the input.
PROXIES = {key: "http://127.0.0.1:65536" for key in ("http_proxy", "https_proxy", "ftp_proxy", "all_proxy")}


def invoke(f, *argv, data=b"", settings=None):
    started = time.monotonic_ns()
    child = subprocess.Popen(argv, cwd=f.box, env=f.env | (settings or {}), start_new_session=True,
                             stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    try:
        out, err = child.communicate(data, timeout=10)
        observation(started, argv, child.returncode, out, err)
        return child.returncode, out, err
    except subprocess.TimeoutExpired:
        raise ValueError("transport probe timed out") from None
    finally:
        reap(child)
        child.stdin.close()
        child.stdout.close()
        child.stderr.close()


def jump_arguments(debug, exe, config):
    # OpenSSH's debug log escapes backslashes. Check the template *before*
    # expansion, so one unescaped percent in a literal path cannot pass.
    prefix = b"Setting implicit ProxyCommand from ProxyJump: "
    lines = [line.partition(prefix)[2] for line in debug.splitlines() if prefix in line]
    require(len(lines) == 1, "missing or ambiguous ProxyJump command")
    command = os.fsdecode(lines[0]).replace("\\\\", "\\")
    expected = [str(exe).replace("%", "%%"), "-F", str(config).replace("%", "%%"),
                "-v", "-W", "[%h]:%p", "jump.invalid"]
    require(shlex.split(command) == expected, "incorrect private ProxyJump quoting")


def ssh_settings(f):
    exe = f.prefix / "libexec/ssh/ssh"
    config = f.box / "user's 50% ssh config"
    base = ("Host *\n User fixture\n CanonicalizeHostname no\n BatchMode yes\n"
            " IdentityFile none\n UserKnownHostsFile none\n GlobalKnownHostsFile none\n")
    counts = {"ssh_configs": 0, "ssh_rejections": 0}
    defaults = dict(user="fixture", batchmode="yes", securitykeyprovider="internal",
                    gssapiauthentication="no", gssapidelegatecredentials="no",
                    hostbasedauthentication="no", enablesshkeysign="no")

    def parse(lines="", *, env=None, invalid=None, debug=False, **expected):
        config.write_text(base + lines + "\n", encoding="utf-8")
        flags = ["-v"] if debug else []
        code, out, err = invoke(f, exe, *flags, "-G", "-T", "-F", config, HOST, settings=env)
        if invalid:
            require(code == 255 and not out and invalid in err.lower(), "wrong SSH configuration error")
            counts["ssh_rejections"] += 1
            return
        require(code == 0 and (debug or not err) and b"unsupported option" not in err.lower(),
                "private SSH rejected or ignored a setting")
        for key, value in (defaults | expected).items():
            prefix = key.encode() + b" "
            values = [line[len(prefix):] for line in out.splitlines() if line.startswith(prefix)]
            require(values == [os.fsencode(value)], f"wrong SSH setting {key}")
        if debug:
            jump_arguments(err, exe, config)
        counts["ssh_configs"] += 1

    bare = {"SSH_SK_PROVIDER": str(f.box / "unused-provider")}
    parse()
    parse(env=bare)
    for choice in ("internal", str(f.box / "explicit-provider"), "$SSH_SK_PROVIDER"):
        parse(f'SecurityKeyProvider "{choice}"', env=bare, securitykeyprovider=choice)
    parse("GSSAPIAuthentication yes", gssapiauthentication="yes")
    for auth, delegate in (("yes", "yes"), ("yes", "no"), ("no", "no")):
        parse(f"GSSAPIAuthentication {auth}\nGSSAPIDelegateCredentials {delegate}",
              gssapiauthentication=auth, gssapidelegatecredentials=delegate)
    agent, pkcs = str(f.box / "unused-agent"), str(f.box / "unused-pkcs")
    parse(f'IdentityAgent "{agent}"\nPKCS11Provider "{pkcs}"\nHostbasedAuthentication yes\n'
          'EnableSSHKeysign yes\nProxyCommand disabled-proxy', identityagent=agent, pkcs11provider=pkcs,
          hostbasedauthentication="yes", enablesshkeysign="yes", proxycommand="disabled-proxy")
    parse("UseKeychain yes", invalid=b"bad configuration option: usekeychain")
    parse("InvalidDirective yes", invalid=b"bad configuration option: invaliddirective")
    parse("GSSAPIAuthentication invalid", invalid=b'unsupported option "invalid"')
    parse("ProxyJump jump.invalid", debug=True)
    return counts


def check_reply(reply, denied, supported):
    code, out, err = reply
    if denied is None:
        require(code == 0 and not err and out.endswith(b"\n\n")
                and {b"option", b"fetch", b"push"} <= set(out.splitlines()),
                "missing remote helper capabilities")
    else:
        lines = err.splitlines()
        first = f"fatal: Unsupported SSL backend '{denied}'. Supported SSL backends:".encode()
        require(code == 128 and not out and lines[:1] == [first]
                and len(lines) == 1 + len(supported)
                and {line.strip().lower() for line in lines[1:]} == {s.encode() for s in supported},
                "wrong SSL backend failure or supported backend list")


def capabilities(f, target):
    mac = target == "macos-arm64"
    supported = ("openssl", "secure-transport") if mac else ("gnutls",)
    unavailable = "gnutls" if mac else "openssl"
    counts = {"helper_capabilities": 0, "backend_rejections": 0}

    def check(protocol="https", *, setting=None, pref=None, denied=None):
        opts = ["-c", setting] if setting else []
        env = PROXIES | {"GIT_ALLOW_PROTOCOL": protocol}
        if pref:
            env["CURL_SSL_BACKEND"] = pref
        reply = invoke(f, f.core / "git", *opts, "remote-" + protocol, "probe",
                       f"{protocol}://{HOST}/repo", settings=env, data=CAPABILITIES)
        check_reply(reply, denied, supported)
        counts["helper_capabilities" if denied is None else "backend_rejections"] += 1

    for protocol in ("https", "http", "ftp", "ftps"):
        check(protocol)
    for backend in ("openssl", "secure-transport", "gnutls", "fixture-unknown", "securetransport", "libressl"):
        check(setting="http.sslBackend=" + backend, denied=None if backend in supported else backend)
    # An environment preference alone need not fail on an unavailable backend.
    for preference in (unavailable, "fixture-unknown"):
        check(pref=preference)
    check(setting="http.sslBackend=" + supported[0], pref=unavailable)
    check(setting="http.sslBackend=" + unavailable, pref=supported[0], denied=unavailable)
    check(setting=f"http.https://{HOST}/.sslBackend={unavailable}", pref=supported[0], denied=unavailable)
    check(setting="http.https://other.invalid/.sslBackend=" + unavailable, pref=supported[0])
    return counts


def credentials(f):
    # Both helpers are scripts made here. Clear the complete helper list
    # before naming one. Only fill is used, with a synthetic protocol record.
    named = f.tools / "git-credential-offline"
    absolute = f.box / "explicit helper/git-credential-offline"
    for path, label in ((named, "named"), (absolute, "absolute")):
        script(path, GIT_CHILD + '''
test "$#" = 1 && test "$1" = get || exit 81
protocol= host=
while IFS= read -r field; do
    case "$field" in
        protocol=https) protocol=yes;;
        host=fixture.invalid) host=yes;;
        "") break;;
    esac
done
test "$protocol" = yes && test "$host" = yes || exit 82
printf '%s\\n' ''' + label + ''' "$GIT_EXEC_PATH" >> "$BOX/helper"
printf 'username=fixture\\npassword=offline-only\\n\\n' ''')
    request = b"protocol=https\nhost=fixture.invalid\n\n"
    expected = [b"host=fixture.invalid", b"password=offline-only", b"protocol=https", b"username=fixture"]
    # Git recognizes an absolute command by its first slash, before shell parsing.
    for helper in ("offline", "/" + shlex.quote(str(absolute)[1:])):
        code, out, err = invoke(f, f.core / "git", "-c", "credential.helper=", "-c",
                                "credential.helper=" + helper, "credential", "fill", data=request,
                                settings={"GIT_ASKPASS": "", "SSH_ASKPASS_REQUIRE": "never"})
        require(code == 0 and not err and sorted(out.rstrip(b"\n").splitlines()) == expected,
                "synthetic credential helper failed")
    require((f.box / "helper").read_text(encoding="utf-8").splitlines()
            == ["named", str(f.core), "absolute", str(f.core)], "wrong credential helper selected")


def local_diagnostic(f):
    # Switch branches in a repository with no remotes. Its local hook requests
    # capabilities only. The rejected backend must surface in the dashboard.
    repo = f.home / "local"
    f.git(f.box, "init", "-q", "-b", "main", repo)
    f.commit(repo, "initial")
    f.git(repo, "branch", "side")
    require(not f.git(repo, "remote"), "diagnostic fixture has a remote")
    script(repo / ".git/hooks/post-checkout", GIT_CHILD + '''
printf '%s\\n' "$GIT_EXEC_PATH" >> "$BOX/hook"
printf 'capabilities\\n\\n' | GIT_ALLOW_PROTOCOL=https git -c http.sslBackend=fixture-unknown \\
    remote-https probe https://fixture.invalid/repo''')
    with f.dashboard(repo, **PROXIES) as term:
        require(b"main" in term.step(), "missing initial branch")
        term.action(b"s", b"Branch:")
        term.step(b"side\r")
        details = term.step(b"d")
        require(b"Switch | err" in details and b"Unsupported SSL backend 'fixture-unknown'" in details,
                "dashboard hid the local hook's SSL backend error")
    require(f.git(repo, "branch", "--show-current") == b"side" and not f.git(repo, "remote")
            and (f.box / "hook").read_text(encoding="utf-8").splitlines() == [str(f.core)],
            "unexpected local hook or checkout")


def exercise(tree: Path, workspace: Path, target: str) -> dict:
    require(type(target) is str and target in targets.TARGETS, "unknown transport target")
    require(not workspace.is_symlink() and not any(workspace.iterdir()), "need an empty workspace")
    tree, workspace = tree.resolve(strict=True), workspace.resolve(strict=True)
    require(not workspace.is_relative_to(tree) and not tree.is_relative_to(workspace), "overlapping roots")
    with tempfile.TemporaryDirectory(dir=workspace) as path:
        root = Path(path)
        prefix = shutil.copytree(tree, root / "transport user's 75% location")
        f = Fixture(root / "offline", prefix)
        require("GIT_EXEC_PATH" not in f.env and f.git(f.box, "--exec-path") == os.fsencode(f.core),
                "unexpected Git helper path")
        result = ssh_settings(f) | capabilities(f, target)
        if target == "macos-arm64":
            # The vendor client is an optional user command. Never start it.
            value = f.git(f.box, "-c", "core.sshCommand=/usr/bin/ssh", "config", "--get", "core.sshCommand")
            require(value == b"/usr/bin/ssh", "custom SSH command changed")
            result["apple_command_config"] = True
        credentials(f)
        local_diagnostic(f)
        f.check_host()
    return result | {"synthetic_helpers": 2, "local_hook_diagnostic": True}
