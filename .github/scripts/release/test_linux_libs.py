"""Exercise the Linux recipe with local command recorders and inert source trees."""

from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


SCRIPT = Path(__file__).with_name("linux_libs.sh").resolve()
LIST = "list-5859c65f0bb9644f1e1c885281644491d08fd776/public_suffix_list.dat"
JSON = "subprojects/pkcs11-json/generated/pkcs11.json"
KRB = "krb5-1.22.3/src/"
CONFIGURES = (
    "zlib-1.4", "expat-2.11.0", "gmp-6.3.0", "libffi-3.8.3", "nettle-3.10.2",
    "libtasn1-4.21.0", "libunistring-1.4.2", "nghttp2-1.71.0",
    "krb5-1.22.3/src", "gnutls-3.8.14", "curl-8.24.0",
)
# Closed PATH. The tool stubs only write to the test's own disposable tree.
STUB = r'''#!/bin/bash
set -eu
name=${0##*/}
src=${PWD##*/}
lib=$out/lib
case $name in
    python3)
        if [[ ${2##*/} != idn.py ]]; then exec "$real_python" "$@"; fi
        [[ $1 == -IB && $5 == "$out" ]]
        echo "$name $*" >> "$trace"
        case $3 in
            build) [[ $4 == */libidn2-2.3.8 ]]; echo shared > "$lib/libidn2.so" ;;
            kerberos) [[ $4 == */krb5-1.22.3/src ]] ;;
            *) exit 99 ;;
        esac
        exit ;;
    uname) if [[ $1 == -m ]]; then echo "$arch"; else echo "$kernel"; fi; exit ;;
    date) [[ $* == "-u -d @$SOURCE_DATE_EPOCH +%F" ]]; echo 2026-12-29; exit ;;
    sha256sum)
        [[ $* == "--check -" ]]
        read -r digest file
        [[ $digest == "$list_hash" || $digest == "$json_hash" ]]
        [[ $(<"$file") == fixture ]]
        exit ;;
esac
echo "$src $name $*" >> "$trace"
[[ $LD_LIBRARY_PATH == "$lib" && $PKG_CONFIG_LIBDIR == "$lib/pkgconfig" ]]
[[ $PKG_CONFIG_PATH == "$PKG_CONFIG_LIBDIR" && $CPPFLAGS == "-I$out/include "* ]]
[[ $LDFLAGS == "-L$lib -Wl,-rpath-link,$lib "* ]]
[[ ${MAKEFLAGS-unset} == unset && ${DESTDIR-unset} == unset ]]
library() {
    for l; do
        if [[ $l != "$omit" ]]; then echo shared > "$lib/lib$l.so"; fi
    done
}
case $name in
    autoreconf) cp "$stub" configure ;;
    configure)
        [[ $* == "--prefix=$out --libdir=$lib"* ]]
        if [[ $src != zlib-* ]]; then
            [[ $* == *"--enable-option-checking=fatal --enable-shared --disable-static"* ]]
        fi ;;
    cc) while [[ $1 != -o ]]; do shift; done; echo object > "$2" ;;
    meson)
        if [[ $1 == install ]]; then
            [[ $src == libpsl-* ]]
            library psl
        else
            [[ $* == *"--wrap-mode=nodownload"* && $* == *"--prefix=$out --libdir=lib"* ]]
            mkdir -p build/{src,p11-kit,meson-private}
            echo "$json_input" > build/build.ninja
            printf '#define WITH_FFI 1\n#define P11_ENV_OVERRIDE_PATHS 1\n' > build/config.h
        fi ;;
    ninja)
        if [[ $src == libpsl-* ]]; then
            echo 'static const char _psl_filename[] = "";' > build/src/suffixes_dafsa.h
            echo 'static const char _psl_sha1_checksum[] = "cc06b2fa2651d7db0acf5e0ebc5ce37dadea1ce9";' >> build/src/suffixes_dafsa.h
        else
            [[ $* == *"p11-kit/libp11-kit.so.0.4.11" ]]
            echo shared > build/p11-kit/libp11-kit.so.0.4.11
            echo header > build/p11-kit/version.h
            echo metadata > build/meson-private/p11-kit-1.pc
            cp "$json_input" build/p11-kit/pkcs11.json
            if [[ $omit == json ]]; then echo changed > build/p11-kit/pkcs11.json; fi
        fi ;;
    make)
        if [[ $src == src ]]; then
            case "$*" in
                *osconf.h*)
                    cp include/osconf.hin include/osconf.h
                    for flag in USE_KEYRING_CCACHE HAVE_PERSISTENT_KEYRING TLS_IMPL_NONE DISABLE_PKINIT USE_DLOPEN \
                        HAVE_UNISTD_H HAVE_STRPTIME HAVE_GETOPT HAVE_GETOPT_LONG HAVE_MKSTEMP; do
                        if [[ $flag != "$omit" ]]; then echo "#define $flag 1"; fi
                    done > include/autoconf.h ;;
                "-C util/support install-libs") library krb5support ;;
                "-C util/et install-libs") library com_err ;;
                "-C lib/crypto install-libs") library k5crypto ;;
                "-C lib/krb5 install-libs") library krb5 ;;
                "-C lib/gssapi install") library gssapi_krb5 ;;
                "-C plugins/preauth/spake install-libs")
                    if [[ $omit != spake ]]; then echo module > "$lib/krb5/plugins/preauth/spake.so"; fi ;;
            esac
        elif [[ $* == *" install" ]]; then
            case $src in
                zlib-*) mkdir -p "$lib/pkgconfig" "$out/include"; library z ;;
                expat-*) library expat ;;
                gmp-*) library gmp ;;
                libffi-*) library ffi ;;
                nettle-*) library nettle hogweed ;;
                libtasn1-*) library tasn1 ;;
                libunistring-*) library unistring ;;
                nghttp2-*) library nghttp2 ;;
                eudev-*) [[ $* == "-C src/libudev V=1 install" ]]; library udev ;;
                gnutls-*)
                    library gnutls
                    echo '#define DEFAULT_TRUST_STORE_FILE "/etc/ssl/certs/ca-certificates.crt"' > config.h
                    for flag in HAVE_LIBIDN2 ENABLE_PKCS11 HAVE_ZLIB; do
                        if [[ $flag != "$omit" ]]; then echo "#define $flag 1" >> config.h; fi
                    done ;;
                curl-*)
                    library curl
                    mkdir -p lib
                    for flag in USE_GNUTLS USE_LIBPSL USE_NGHTTP2 HAVE_GSSAPI HAVE_LIBIDN2 CURL_HAVE_ZLIB; do
                        echo "#define $flag 1"
                    done > lib/curl_config.h
                    if [[ $omit == extra_ca ]]; then echo '#define CURL_CA_PATH "/builder"' >> lib/curl_config.h; fi
                    cp "$stub" "$out/bin/curl-config" ;;
                *) exit 99 ;;
            esac
        fi ;;
    curl-config)
        case $1 in
            --ssl-backends) echo "$tls" ;;
            --ca) echo "$bundle" ;;
            --features|--protocols)
                flags="SSL HTTPS-proxy HTTP2 GSS-API Kerberos SPNEGO PSL IDN libz"
                if [[ $1 == --protocols ]]; then flags="HTTP HTTPS FTP FTPS"; fi
                for flag in $flags; do
                    if [[ $flag != "$omit" ]]; then echo "$flag"; fi
                done ;;
            *) exit 99 ;;
        esac ;;
    *) exit 99 ;;
esac
'''


class LinuxLibraries(unittest.TestCase):
    def tree(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name).resolve()
        self.sources = self.root / "src"
        self.prefix = self.root / "prefix"
        self.prefix.mkdir()
        self.trace = self.root / "calls"
        tools = self.root / "tools"
        tools.mkdir()
        for name in "cp mkdir readlink grep chmod ln".split():
            path = Path("/usr/bin") / name
            (tools / name).symlink_to(path if path.is_file() else Path("/bin") / name)
        for name in "make meson ninja autoreconf gperf uname cc date pkg-config sha256sum python3".split():
            (tools / name).write_text(STUB)
            (tools / name).chmod(0o700)

        def put(name, data="fixture"):
            file = self.sources / name
            file.parent.mkdir(exist_ok=True, parents=True)
            file.write_text(data)
            return file

        for name in CONFIGURES:
            put(name + "/configure", STUB).chmod(0o700)
        for name in ("version.c", "lookup.c", "idn2.map"):
            put("libidn2-2.3.8/lib/" + name)
        put(LIST)
        put("libpsl-0.23.3/meson.build")
        put("libpsl-0.23.3/src/lookup_string_in_fixed_set.c")
        put("libpsl-0.23.3/src/psl-make-dafsa", "name = os.path.basename(psl_input_file)")
        put("eudev-3.3.2/configure.ac")
        for name in ("keyutils.c", "keyutils.h", "version.lds"):
            put("keyutils-1.6.3/" + name)
        for name in ("meson.build", JSON, "common/pkcs11.h", "common/pkcs11x.h"):
            put("p11-kit-0.26.5/" + name)
        for name in ("deprecated", "iter", "p11-kit", "pin", "remote", "uri"):
            put(f"p11-kit-0.26.5/p11-kit/{name}.h")
        for name in ("mit-krb5", "mit-krb5-gssapi", "krb5", "krb5-gssapi"):
            put(KRB + f"build-tools/{name}.pc")
        put(KRB + "build-tools/krb5-config")
        put(KRB + "util/et/com_err.h")
        put(KRB + "include/osconf.hin", '#define DEFAULT_PLUGIN_BASE_DIR "@LIBDIR/krb5/plugins"\n')
        put(KRB + "lib/krb5/os/locate_kdc.c", 'LIBDIR "/krb5/plugins/libkrb5"\n' * 2)
        put(KRB + "lib/krb5/krb/authdata.c", 'LIBDIR "/krb5/plugins/authdata"\n')
        put(KRB + "util/support/plugins.c", "    if (!err) {\n        err = krb5int_plugin_file_handle_array_init (&h);")
        self.env = dict(
            HOME=str(self.root), PATH=str(tools), TMPDIR=str(self.root), stub=str(tools / "make"),
            trace=str(self.trace), out=str(self.prefix), SOURCE_DATE_EPOCH="1798588800",
            CFLAGS="-O2", LDFLAGS="", arch="x86_64", kernel="Linux", omit="", tls="GnuTLS",
            bundle="/etc/ssl/certs/ca-certificates.crt", MAKEFLAGS="-j100", DESTDIR="/invalid",
            list_hash="306d4416c19d9f60677dbb10152738424cab881367f7b99aab1e22684aa024e3",
            json_hash="e56519da4348994ad2a62d5c5e6ade4a34ecc8827a0cf56ba8e26114f7670a62",
            json_input=JSON, real_python=sys.executable,
        )

    def recipe(self, jobs="3", prefix=None, **changes):
        return subprocess.run(
            ["/bin/bash", SCRIPT, self.sources, prefix or self.prefix, jobs],
            cwd=self.root, env={**self.env, **changes}, capture_output=True, text=True, timeout=20,
        )

    def test_invalid_inputs_before_build(self):
        self.tree()
        for jobs in ("0", "5", "01", " 2", "+2", "1\n", "$(exit)"):
            with self.subTest(jobs=jobs):
                self.assertIn("JOBS must", self.recipe(jobs).stderr)
        for opts, expected in (
            ({"kernel": "Darwin"}, "Linux is required"), ({"arch": "i686"}, "architecture"),
            ({"SOURCE_DATE_EPOCH": "-1"}, "epoch"), ({"CFLAGS": ""}, "compiler"),
            ({"prefix": "prefix"}, "private absolute"),
        ):
            self.assertIn(expected, self.recipe(**opts).stderr)
        link = self.root / "alias"
        link.symlink_to(self.prefix)
        self.assertIn("private absolute", self.recipe(prefix=link).stderr)
        hidden = self.prefix / ".old"
        hidden.touch()
        self.assertIn("empty PREFIX", self.recipe().stderr)
        hidden.unlink()
        (self.sources / "curl-8.24.0/configure").unlink()
        self.assertIn("missing or linked curl", self.recipe().stderr)
        self.assertFalse(self.trace.exists())

    def test_generator_inputs_before_build(self):
        self.tree()
        xml = self.root / "tools/castxml"
        xml.symlink_to(self.env["stub"])
        self.assertIn("castxml", self.recipe().stderr)
        xml.unlink()
        for file in (self.sources / LIST, self.sources / "p11-kit-0.26.5" / JSON):
            file.write_text("changed")
            self.assertNotEqual(self.recipe().returncode, 0)
            file.write_text("fixture")
        self.assertFalse(self.trace.exists())

    def test_private_recipe(self):
        for arch, jobs in (("x86_64", "4"), ("aarch64", "1")):
            with self.subTest(arch=arch):
                self.tree()
                result = self.recipe(jobs, arch=arch)
                self.assertEqual(result.returncode, 0, result.stderr)
                calls = self.trace.read_text()
                for arg in (
                    f"zlib-1.4 make -j{jobs} LDCONFIG=: install", f"--build={arch}-",
                    "--enable-lib-only", "--disable-programs", "--with-keyutils",
                    "--with-crypto-impl=builtin", "--without-krb5-config", "--without-tls-impl",
                    "--disable-pkinit", "--without-spake-openssl", "-Denv_override_paths=enabled",
                    f"-Dmodule_path=/usr/lib/{arch}-linux-gnu/pkcs11", "--with-p11-kit",
                    "--without-tpm --without-tpm2", "--with-zlib=link", "--without-ca-path",
                    f"--with-gssapi={self.prefix}", f"--with-gnutls={self.prefix}",
                    f"--with-libpsl={self.prefix}", f"--with-nghttp2={self.prefix}",
                    f"-Dpsl_distfile= -Dpsl_file={self.sources / LIST}",
                    f"/idn.py build {self.sources}/libidn2-2.3.8 {self.prefix}",
                    f"/idn.py kerberos {self.sources}/krb5-1.22.3/src {self.prefix}",
                    f"CPPFLAGS=-I{self.prefix}/include  -MD",
                ):
                    self.assertIn(arg, calls)
                self.assertIn("name = ''", (self.sources / "libpsl-0.23.3/src/psl-make-dafsa").read_text())
                self.assertIn("dladdr", (self.sources / KRB / "util/support/plugins.c").read_text())
                self.assertTrue((self.prefix / "lib/krb5/plugins/preauth/spake.so").is_file())

    def _reject(self, expected, **opts):
        self.tree()
        result = self.recipe(**opts)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(expected, result.stderr)

    def test_reject_hogweed(self):
        self._reject("libhogweed.so", omit="hogweed")

    def test_reject_pkcs11_input(self):
        self._reject("PKCS#11 generator input", omit="json")

    def test_reject_keyring(self):
        self._reject("USE_KEYRING_CCACHE", omit="USE_KEYRING_CCACHE")

    def test_reject_spake(self):
        self._reject("SPAKE", omit="spake")

    def test_reject_getopt_long(self):
        self._reject("HAVE_GETOPT_LONG", omit="HAVE_GETOPT_LONG")

    def test_reject_pkcs11(self):
        self._reject("ENABLE_PKCS11", omit="ENABLE_PKCS11")

    def test_reject_tls_backend(self):
        self._reject("TLS backend", tls="GnuTLS OpenSSL")

    def test_reject_ca_bundle(self):
        self._reject("CA bundle", bundle="/builder/ca")

    def test_reject_spnego(self):
        self._reject("curl missing SPNEGO", omit="SPNEGO")

    def test_reject_trust(self):
        self._reject("unexpected curl trust", omit="extra_ca")

    def test_reject_ftps(self):
        self._reject("curl missing FTPS", omit="FTPS")


if __name__ == "__main__":
    unittest.main()
