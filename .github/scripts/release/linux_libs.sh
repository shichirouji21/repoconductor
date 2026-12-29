#!/bin/bash
# Build in fresh, verified sources. PREFIX is private build input for the
# next stages, never the tree to distribute. The caller supplies a clean
# environment, native tools, compiler flags and the release epoch.
set -euo pipefail
export LC_ALL=C
unset CDPATH DESTDIR MAKEFLAGS MFLAGS LD_RUN_PATH

fail() {
    printf 'linux_libs: %s\n' "$*" >&2
    exit 1
}

[[ $# == 3 ]] || fail 'usage: bash linux_libs.sh SOURCES PREFIX JOBS'
sources=$1
prefix=$2
jobs=$3
recipe=$(readlink -f "${BASH_SOURCE[0]}")
idn=${recipe%/*}/idn.py
[[ -s $idn && -f $idn && ! -L $idn ]] || fail 'missing IDN build recipe'
[[ $jobs == [1-4] ]] || fail 'JOBS must be 1, 2, 3 or 4'
[[ ${SOURCE_DATE_EPOCH:-} =~ ^[0-9]+$ ]] || fail 'missing or invalid release epoch'
[[ -n ${CFLAGS:-} && ${LDFLAGS+x} ]] || fail 'missing compiler or linker flags'

# The upstream makefiles and configure scripts also interpret these paths.
for dir in "$sources" "$prefix"; do
    [[ $dir =~ ^/[A-Za-z0-9_./-]+$ && -d $dir && -O $dir && -w $dir &&
       $(cd "$dir" && pwd -P) == "$dir" ]] || fail 'expected a private absolute build directory'
done
[[ $prefix/ != "$sources/"* ]] || fail 'PREFIX overlaps sources'
shopt -s dotglob nullglob
contents=("$prefix"/*)
[[ ${#contents[@]} == 0 ]] || fail 'expected an empty PREFIX'
shopt -u dotglob nullglob

[[ $(uname -s) == Linux ]] || fail 'Linux is required'
cpu=$(uname -m)
case $cpu in
    x86_64) gmp_cpu=(--build=x86_64-pc-linux-gnu --enable-fat) ;;
    aarch64) gmp_cpu=(--build=aarch64-unknown-linux-gnu) ;;
    *) fail 'unsupported Linux architecture' ;;
esac
os_lib=/usr/lib/$cpu-linux-gnu

psl=list-5859c65f0bb9644f1e1c885281644491d08fd776/public_suffix_list.dat
p11_json=subprojects/pkcs11-json/generated/pkcs11.json
for input in zlib-1.4/configure expat-2.11.0/configure gmp-6.3.0/configure \
             libffi-3.8.3/configure nettle-3.10.2/configure libtasn1-4.21.0/configure \
             libunistring-1.4.2/configure libidn2-2.3.8/lib/{version.c,lookup.c,idn2.map} "$psl" \
             libpsl-0.23.3/{meson.build,src/psl-make-dafsa,src/lookup_string_in_fixed_set.c} \
             nghttp2-1.71.0/configure eudev-3.3.2/configure.ac \
             keyutils-1.6.3/{keyutils.c,keyutils.h,version.lds} \
             p11-kit-0.26.5/{meson.build,"$p11_json"} \
             krb5-1.22.3/src/{configure,include/osconf.hin,util/support/plugins.c} \
             krb5-1.22.3/src/lib/krb5/{os/locate_kdc.c,krb/authdata.c} \
             gnutls-3.8.14/configure curl-8.24.0/configure; do
    path="$sources/$input"
    [[ -s $path && -f $path && $(readlink -f "$path") == "$path" ]] || fail "missing or linked $input"
    [[ $input != */configure || -x $path ]] || fail "non-executable $input"
done
for tool in make pkg-config autoreconf gperf meson ninja python3 sha256sum; do
    command -v "$tool" >/dev/null || fail "missing $tool"
done
# The pkcs11-json subproject regenerates its input if castxml is in PATH.
if command -v castxml >/dev/null; then fail 'castxml would replace the pinned PKCS#11 input'; fi
cd "$sources"
printf '%s  %s\n' 306d4416c19d9f60677dbb10152738424cab881367f7b99aab1e22684aa024e3 "$psl" |
    sha256sum --check -
printf '%s  %s\n' e56519da4348994ad2a62d5c5e6ade4a34ecc8827a0cf56ba8e26114f7670a62 \
    "p11-kit-0.26.5/$p11_json" | sha256sum --check -

lib=$prefix/lib
export CONFIG_SITE=/dev/null
export PKG_CONFIG_PATH="$lib/pkgconfig" PKG_CONFIG_LIBDIR="$lib/pkgconfig"
export CPPFLAGS="-I$prefix/include ${CPPFLAGS:-}"
export LDFLAGS="-L$lib -Wl,-rpath-link,$lib $LDFLAGS"
# For configure's native link-and-run checks in this build subprocess only.
export LD_LIBRARY_PATH="$lib"
common=("--prefix=$prefix" "--libdir=$lib")
shared=("${common[@]}" --enable-option-checking=fatal --enable-shared --disable-static)
meson_args=(--wrap-mode=nodownload --buildtype=plain --default-library=shared --prefix="$prefix" --libdir=lib)

require_defines() {
    local header=$1 option
    shift
    for option; do
        grep -Fxq "#define $option 1" "$header" || fail "missing $option in $header"
    done
}

libraries() {
    local name file
    for name; do
        file="$lib/lib$name.so"
        [[ -s $file && -f $file && $(readlink -f "$file") == "$lib/"* ]] ||
            fail "missing private lib$name.so"
    done
}

build_shared() {
    cd "$sources/$1"
    shift
    ./configure "${shared[@]}" "$@"
    make -j"$jobs" V=1
    make V=1 install
}

cd "$sources/zlib-1.4"
./configure "${common[@]}"
# zlib's install target would otherwise run ldconfig without a directory.
make -j"$jobs" LDCONFIG=: install
libraries z
build_shared expat-2.11.0 --without-xmlwf --without-examples --without-tests --without-docbook
libraries expat
build_shared gmp-6.3.0 "${gmp_cpu[@]}"
libraries gmp
build_shared libffi-3.8.3 --disable-multi-os-directory --disable-docs --enable-portable-binary
libraries ffi
build_shared nettle-3.10.2 --enable-fat --enable-public-key --disable-mini-gmp \
    --disable-openssl --disable-documentation
libraries nettle hogweed
build_shared libtasn1-4.21.0 --disable-doc
libraries tasn1
build_shared libunistring-1.4.2 --disable-rpath
libraries unistring
python3 -IB "$idn" build "$sources/libidn2-2.3.8" "$prefix"
libraries idn2

cd "$sources/libpsl-0.23.3"
# RepoConductor modification, 2026-12-29. curl calls psl_latest(NULL).
# With the upstream generated basename, a newer
# file in a repository could replace the embedded rules. Leave both filenames
# empty. Preserve the list's authenticated tar mtime in the generated metadata.
python3 -IB - "$sources/$psl" <<'PY'
import os
from pathlib import Path
import sys

os.utime(sys.argv[1], (1796125705, 1796125705))
generator = Path("src/psl-make-dafsa")
code = generator.read_bytes()
old = b"os.path.basename(psl_input_file)"
if code.count(old) != 1:
    raise SystemExit("unexpected libpsl generator")
generator.write_bytes(code.replace(old, b"''"))
PY
meson setup build "${meson_args[@]}" -Dtests=false -Ddocs=false -Druntime=libidn2 \
    -Dbuiltin=true -Dpsl_distfile= -Dpsl_file="$sources/$psl"
ninja -C build -j"$jobs" -v
grep -Fxq 'static const char _psl_filename[] = "";' build/src/suffixes_dafsa.h ||
    fail 'unexpected external PSL path'
grep -Fxq 'static const char _psl_sha1_checksum[] = "cc06b2fa2651d7db0acf5e0ebc5ce37dadea1ce9";' \
    build/src/suffixes_dafsa.h || fail 'unexpected embedded PSL'
meson install -C build --no-rebuild
libraries psl

build_shared nghttp2-1.71.0 --enable-lib-only --without-openssl --without-wolfssl
libraries nghttp2

cd "$sources/eudev-3.3.2"
autoreconf -fi
./configure "${shared[@]}" --sysconfdir=/etc --with-rootlibexecdir=/usr/lib/udev \
    --disable-programs --disable-hwdb --disable-blkid --disable-selinux --disable-kmod
make -C src -j"$jobs" V=1
make -C src/libudev V=1 install
libraries udev

# Only the shared object target from keyutils' Makefile. Avoid its global
# installation paths, keyctl, request-key, RPM queries and wall-clock date.
cd "$sources/keyutils-1.6.3"
read -r -a compiler <<< "${CC:-cc}"
read -r -a compile_flags <<< "$CPPFLAGS $CFLAGS"
read -r -a link_flags <<< "$LDFLAGS"
build_date=$(date -u -d "@$SOURCE_DATE_EPOCH" +%F)
"${compiler[@]}" -I. "${compile_flags[@]}" -fPIC -DPKGBUILD="\"$build_date\"" \
    '-DPKGVERSION="keyutils-1.6.3"' '-DAPIVERSION="libkeyutils-1.10"' -c keyutils.c -o keyutils.os
"${compiler[@]}" "${link_flags[@]}" -shared -Wl,-soname,libkeyutils.so.1 \
    -Wl,--version-script,version.lds -o libkeyutils.so.1.10 keyutils.os
cp libkeyutils.so.1.10 "$lib/"
ln -s libkeyutils.so.1.10 "$lib/libkeyutils.so.1"
ln -s libkeyutils.so.1 "$lib/libkeyutils.so"
cp keyutils.h "$prefix/include/"
libraries keyutils

# Providers are external registrations. Keep the system, user and package
# declarations and environment overrides, including ordinary relative names.
# Build only the library. Do not install the service or a second trust store.
cd "$sources/p11-kit-0.26.5"
meson setup build "${meson_args[@]}" --sysconfdir=/etc --bindir=/usr/bin --libexecdir=/usr/libexec \
    -Dmodule_config=/usr/share/p11-kit/modules -Dmodule_path="$os_lib/pkcs11" \
    -Denv_override_paths=enabled -Dlibffi=enabled -Dhash_impl=internal -Dtrust_module=disabled \
    -Dsystemd=disabled -Dnls=false -Dtest=false -Dbash_completion=disabled -Dzsh_completion=disabled
require_defines build/config.h WITH_FFI P11_ENV_OVERRIDE_PATHS
grep -Fq "$p11_json" build/build.ninja || fail 'unverified PKCS#11 generator choice'
ninja -C build -j"$jobs" -v p11-kit/libp11-kit.so.0.4.11
python3 -IB - "$p11_json" <<'PY'
from pathlib import Path
import sys

expected = Path(sys.argv[1]).read_bytes()
copies = list(Path("build").rglob("pkcs11.json"))
if not copies or any(p.read_bytes() != expected for p in copies):
    raise SystemExit("missing or changed PKCS#11 generator input")
PY
cp build/p11-kit/libp11-kit.so.0.4.11 "$lib/"
ln -s libp11-kit.so.0.4.11 "$lib/libp11-kit.so.0"
ln -s libp11-kit.so.0 "$lib/libp11-kit.so"
cp build/meson-private/p11-kit-1.pc "$lib/pkgconfig/"
headers=$prefix/include/p11-kit-1/p11-kit
mkdir -p "$headers"
cp common/{pkcs11,pkcs11x}.h p11-kit/{deprecated,iter,p11-kit,pin,remote,uri}.h \
    build/p11-kit/version.h "$headers/"
libraries p11-kit

cd "$sources/krb5-1.22.3/src"
# RepoConductor modifications, 2026-12-29. dlopen resolves $ORIGIN for
# named modules (including native SPAKE) from libkrb5support. The two
# legacy directory scans use opendir, so resolve those against the same
# library before enumeration. Never interpret $ORIGIN as a directory in
# the current repository. Explicit plugin_base_dir and module paths win.
python3 -IB - <<'PY'
from pathlib import Path

def replace(filename, old, new, count=1):
    path = Path(filename)
    source = path.read_bytes()
    if source.count(old) != count:
        raise SystemExit(f"unexpected Kerberos source {filename}")
    path.write_bytes(source.replace(old, new))

replace("include/osconf.hin", b'"@LIBDIR/krb5/plugins"', b'"$ORIGIN/krb5/plugins"')
replace("lib/krb5/os/locate_kdc.c", b'LIBDIR "/krb5/plugins/libkrb5"',
        b'"$ORIGIN/krb5/plugins/libkrb5"', 2)
replace("lib/krb5/krb/authdata.c", b'LIBDIR "/krb5/plugins/authdata"',
        b'"$ORIGIN/krb5/plugins/authdata"')
before = b"    if (!err) {\n        err = krb5int_plugin_file_handle_array_init (&h);"
replace("util/support/plugins.c", before, b'''    /* RepoConductor private plugin directories, 2026-12-29. */
    if (dirnames[0] && strncmp(dirnames[0], "$ORIGIN/", 8) == 0) {
        static const char anchor;
        Dl_info info;
        char *parent = NULL, *relocated = NULL;
        const char *dirs[2] = { NULL, NULL };

        if (dirnames[1] || !dladdr(&anchor, &info) || !info.dli_fname ||
            info.dli_fname[0] != '/')
            return EINVAL;
        err = k5_path_split(info.dli_fname, &parent, NULL);
        if (!err)
            err = k5_path_join(parent, dirnames[0] + 8, &relocated);
        if (!err) {
            dirs[0] = relocated;
            err = krb5int_open_plugin_dirs(dirs, filebases, dirhandle, ep);
        }
        free(parent);
        free(relocated);
        return err;
    }

''' + before)
PY

# MIT builds shared libraries by default. Keep the native crypto backend
# and FILE, DIR, MEMORY, KCM and KEYRING caches. No host krb5-config,
# OpenSSL-only PKINIT, KDC HTTPS proxy or additional OpenSSL SPAKE groups.
./configure "${shared[@]}" --disable-rpath --disable-nls \
    --sysconfdir=/etc --localstatedir=/var --runstatedir=/run --localedir=/usr/share/locale \
    --with-crypto-impl=builtin --with-keyutils --without-krb5-config --without-tls-impl \
    --disable-pkinit --without-spake-openssl --without-system-et --without-system-verto \
    --without-libedit --without-lmdb
make -C include autoconf.h osconf.h BINDIR=/usr/bin SBINDIR=/usr/sbin LIBDIR="$os_lib" \
    MODULE_DIR="$os_lib/krb5/plugins" GSS_MODULE_DIR="$os_lib/gss"
require_defines include/autoconf.h USE_DLOPEN USE_KEYRING_CCACHE HAVE_PERSISTENT_KEYRING TLS_IMPL_NONE DISABLE_PKINIT
require_defines include/autoconf.h HAVE_UNISTD_H HAVE_STRPTIME HAVE_GETOPT HAVE_GETOPT_LONG HAVE_MKSTEMP
if grep -Eq '^#define (CRYPTO_OPENSSL|SPAKE_OPENSSL|TLS_IMPL_OPENSSL) ' include/autoconf.h; then
    fail 'unexpected Kerberos OpenSSL dependency'
fi
grep -Fxq '#define DEFAULT_PLUGIN_BASE_DIR "$ORIGIN/krb5/plugins"' include/osconf.h ||
    fail 'unexpected default Kerberos plugin directory'

# The path variables in this compile step supply OS expansion tokens for
# configuration. All installation targets use the private prefix.
for dir in util/support util/et util/profile include lib/crypto lib/krb5 lib/gssapi \
           plugins/preauth/spake build-tools; do
    if [[ $dir == lib/krb5 ]]; then
        # Retain str_conv.so.d to distinguish conditional inclusion of strptime.c.
        make -C "$dir" -j"$jobs" KRB5_LIBDIR="$os_lib" CLIENT_BINDIR=/usr/bin ADMIN_BINDIR=/usr/sbin \
            CPPFLAGS="$CPPFLAGS -MD"
    else
        make -C "$dir" -j"$jobs" KRB5_LIBDIR="$os_lib" CLIENT_BINDIR=/usr/bin ADMIN_BINDIR=/usr/sbin
    fi
done
mkdir -p "$lib/krb5/plugins/preauth" "$prefix/include/"{krb5,gssapi} "$prefix/bin"
for dir in util/support util/et lib/crypto lib/krb5 plugins/preauth/spake; do
    make -C "$dir" install-libs
done
make -C include install
make -C lib/gssapi install
cp util/et/com_err.h "$prefix/include/"
cp build-tools/{mit-krb5,mit-krb5-gssapi,krb5,krb5-gssapi}.pc "$lib/pkgconfig/"
cp build-tools/krb5-config "$prefix/bin/"
chmod 755 "$prefix/bin/krb5-config"
libraries krb5support com_err k5crypto krb5 gssapi_krb5
python3 -IB "$idn" kerberos "$sources/krb5-1.22.3/src" "$prefix"
spake=$lib/krb5/plugins/preauth/spake.so
[[ -s $spake && -f $spake && $(readlink -f "$spake") == "$spake" ]] || fail 'missing private SPAKE module'

ca=/etc/ssl/certs/ca-certificates.crt
build_shared gnutls-3.8.14 --disable-doc --disable-tools --disable-tests --disable-cxx \
    --disable-rpath --disable-nls --disable-openssl-compatibility --disable-libdane \
    --with-idn --without-included-unistring --with-p11-kit --without-tpm --without-tpm2 \
    --with-zlib=link --without-brotli --without-zstd --without-leancrypto \
    --with-default-trust-store-file="$ca" --with-system-priority-file=/etc/gnutls/config
libraries gnutls
require_defines config.h ENABLE_PKCS11 HAVE_LIBIDN2 HAVE_ZLIB
grep -Fxq "#define DEFAULT_TRUST_STORE_FILE \"$ca\"" config.h || fail 'unexpected GnuTLS trust store'
if grep -Eq '^#define DEFAULT_TRUST_STORE_(DIR|PKCS11) ' config.h; then
    fail 'unexpected additional GnuTLS trust store'
fi

build_shared curl-8.24.0 --disable-docs --disable-manual --enable-http --enable-ftp --enable-proxy \
    --enable-http-auth --enable-negotiate-auth --enable-kerberos-auth \
    --enable-basic-auth --enable-bearer-auth --enable-digest-auth \
    --with-gssapi="$prefix" --with-gnutls="$prefix" --without-openssl \
    --with-ca-bundle="$ca" --without-ca-path --with-libpsl="$prefix" \
    --with-nghttp2="$prefix" --with-libidn2="$prefix" --with-zlib="$prefix" \
    --without-brotli --without-zstd --without-libgsasl --disable-ldap --disable-ldaps
libraries curl
require_defines lib/curl_config.h USE_GNUTLS USE_LIBPSL USE_NGHTTP2 HAVE_GSSAPI HAVE_LIBIDN2 CURL_HAVE_ZLIB
if grep -Eq '^#define CURL_(CA_PATH|CA_NATIVE|WITH_MULTI_SSL|DISABLE_(PROXY|HTTP_AUTH|BASIC_AUTH|DIGEST_AUTH|BEARER_AUTH)) ' lib/curl_config.h; then
    fail 'unexpected curl trust, proxy or authentication configuration'
fi

# Check generated metadata here. Runtime and loader checks are separate.
config=$prefix/bin/curl-config
[[ $("$config" --ssl-backends) == GnuTLS ]] || fail 'unexpected curl TLS backend'
[[ $("$config" --ca) == "$ca" ]] || fail 'unexpected curl CA bundle'
features=$("$config" --features)
protocols=$("$config" --protocols)
for feature in SSL HTTPS-proxy HTTP2 GSS-API Kerberos SPNEGO PSL IDN libz; do
    grep -Fxq "$feature" <<< "$features" || fail "curl missing $feature"
done
for protocol in HTTP HTTPS FTP FTPS; do
    grep -Fxq "$protocol" <<< "$protocols" || fail "curl missing $protocol"
done
