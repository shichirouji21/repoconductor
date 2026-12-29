/* Private control only. No URL, request, provider selection via engine,
 * credential options or transfer functions. Keep the SDK and the verified
 * Git excerpts separate from the runtime being tested. */
#define _GNU_SOURCE 1
#define CURL_DISABLE_TYPECHECK 1
#include <curl/curl.h>
#include <dlfcn.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void *symbol(void *handle, const char *path, const char *name)
{
    void *p = dlsym(handle, name);
    Dl_info origin;
    if (!p || !dladdr(p, &origin) || !origin.dli_fname || strcmp(origin.dli_fname, path))
        exit(11);
    return p;
}

static __typeof__(&curl_easy_setopt) set_option;

/* Only the subset in this test translation unit uses this recorder. */
static void record_option(CURL *handle, CURLoption option, ...)
{
    va_list ap;
    va_start(ap, option);
    if (option == CURLOPT_SSL_VERIFYPEER || option == CURLOPT_SSL_VERIFYHOST) {
        long value = va_arg(ap, long);
        int peer = option == CURLOPT_SSL_VERIFYPEER;
        if (value != (peer ? 1L : 2L))
            exit(12);
        CURLcode code = set_option(handle, option, value);
        printf("%s\t%d\t%ld\n", peer ? "peer" : "host", (int)code, value);
    } else if (option == CURLOPT_CAINFO || option == CURLOPT_CAPATH) {
        char *value = va_arg(ap, char *);
        if (!value)
            exit(13);
        CURLcode code = set_option(handle, option, value);
        printf("%s\t%d\t%s\n", option == CURLOPT_CAINFO ? "file" : "dir", (int)code, value);
    } else {
        exit(14);
    }
    va_end(ap);
}

static char *xstrdup(const char *s)
{
    char *copy = strdup(s);
    if (!copy)
        exit(15);
    return copy;
}

#define FREE_AND_NULL(s) do { free(s); (s) = NULL; } while (0)
#undef curl_easy_setopt
#define curl_easy_setopt record_option
#include <git-settings.inc>
#undef curl_easy_setopt

int main(int argc, char **argv)
{
    if (argc != 5 || argv[1][0] != '/' || getenv("GIT_SSL_NO_VERIFY"))
        return 16;
    void *library = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
    if (!library)
        return 17;
#define GET(fn) __typeof__(&fn) api_##fn = symbol(library, argv[1], #fn)
    GET(curl_global_sslset);
    GET(curl_global_init);
    GET(curl_version_info);
    GET(curl_easy_init);
    GET(curl_easy_getinfo);
    GET(curl_easy_cleanup);
    GET(curl_global_cleanup);
    set_option = symbol(library, argv[1], "curl_easy_setopt");

    if (*argv[2]) {
        const curl_ssl_backend **available = NULL;
        http_ssl_backend = argv[2];
        CURLsslset status = api_curl_global_sslset((curl_sslbackend)-1, http_ssl_backend, &available);
        if (status == CURLSSLSET_UNKNOWN_BACKEND && available) {
            for (; *available; ++available)
                printf("available\t%s\n", (*available)->name);
            return 18;
        }
        if (status != CURLSSLSET_OK)
            return 19;
    }
    if (api_curl_global_init(CURL_GLOBAL_ALL) != CURLE_OK)
        return 20;
    CURL *easy = api_curl_easy_init();
    const curl_version_info_data *version = api_curl_version_info(CURLVERSION_NOW);
    if (!easy || !version || !version->version || !version->ssl_version ||
        !(version->features & CURL_VERSION_SSL))
        return 21;

    /* CURLINFO_CA* reports built-in defaults, never the active overrides. */
    char *file = NULL, *dir = NULL;
    if (api_curl_easy_getinfo(easy, CURLINFO_CAINFO, &file) != CURLE_OK ||
        api_curl_easy_getinfo(easy, CURLINFO_CAPATH, &dir) != CURLE_OK)
        return 22;
    printf("defaults\t%s\t%s\t%s\t%s\n", version->version, version->ssl_version,
           file ? file : "-", dir ? dir : "-");
    ssl_cainfo = *argv[3] ? xstrdup(argv[3]) : NULL;
    ssl_capath = *argv[4] ? xstrdup(argv[4]) : NULL;
    apply_git_options(easy);
    free(ssl_capath);
    free(ssl_cainfo);
    api_curl_easy_cleanup(easy);
    api_curl_global_cleanup();
    return 0;
}
