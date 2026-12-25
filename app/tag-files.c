/* Keep native constants, stat layouts and the returned statx mask on this
 * side of the interface. All paths here are NUL-checked filesystem bytes. */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <unistd.h>

#ifdef __APPLE__
#include <sys/acl.h>
#elif defined(__linux__)
#include <sys/sysmacros.h>
#include <sys/xattr.h>
#endif

char *rc_real_path(const char *path)
{
    return realpath(path, NULL);
}

/* A recycled inode alone would let a replacement inherit the old labels.
 * Filesystems without a usable birth time cannot supply a binding. */
int rc_fingerprint(const char *path, uint64_t stamp[4])
{
    mode_t mode;
    uint64_t device, inode;
    int64_t seconds;
    long nanos;
#ifdef __APPLE__
    struct stat s;
    if (stat(path, &s) < 0)
        return -1;
    mode = s.st_mode;
    device = (uint32_t)s.st_dev;
    inode = s.st_ino;
    seconds = s.st_birthtimespec.tv_sec;
    nanos = s.st_birthtimespec.tv_nsec;
#elif defined(__linux__) && defined(STATX_BTIME)
    struct statx s;
    unsigned int need = STATX_TYPE | STATX_INO | STATX_BTIME;
    if (statx(AT_FDCWD, path, 0, need, &s) < 0)
        return -1;
    if ((s.stx_mask & need) != need) {
        errno = ENOTSUP;
        return -1;
    }
    mode = s.stx_mode;
    device = makedev(s.stx_dev_major, s.stx_dev_minor);
    inode = s.stx_ino;
    seconds = s.stx_btime.tv_sec;
    nanos = s.stx_btime.tv_nsec;
#else
    (void)path;
    (void)stamp;
    errno = ENOTSUP;
    return -1;
#endif
    if (!S_ISDIR(mode)) {
        errno = ENOTDIR;
        return -1;
    }
    if (inode == 0 || seconds <= 0 || nanos < 0 || nanos >= 1000000000) {
        errno = ENOTSUP;
        return -1;
    }
    stamp[0] = device;
    stamp[1] = inode;
    stamp[2] = seconds;
    stamp[3] = nanos;
    return 0;
}

int rc_open_directory(const char *path)
{
    return open(path, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
}

int rc_open_input(const char *path)
{
    return open(path, O_RDONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
}

int rc_open_private(const char *path)
{
    return open(path, O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, 0600);
}

int rc_check_writable(const char *path)
{
    int fd = open(path, O_WRONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
    return fd < 0 ? -1 : close(fd);
}

int rc_try_lock(int fd)
{
    if (flock(fd, LOCK_EX | LOCK_NB) == 0)
        return 1;
    return errno == EWOULDBLOCK ? 0 : -1;
}

int rc_unlock(int fd)
{
    return flock(fd, LOCK_UN);
}

/* Mode bits alone cannot establish privacy on a file that inherited an
 * ACL. Return 1 for unsupported protections, -1 if the check itself failed. */
int rc_check_protection(int fd)
{
    struct stat s;
    if (fstat(fd, &s) < 0)
        return -1;
#ifdef __APPLE__
    if (s.st_flags & (UF_IMMUTABLE | UF_APPEND | UF_DATAVAULT |
                      SF_IMMUTABLE | SF_APPEND | SF_RESTRICTED | SF_NOUNLINK))
        return 1;
    acl_t acl = acl_get_fd_np(fd, ACL_TYPE_EXTENDED);
    if (acl == NULL)
        return errno == ENOENT ? 0 : -1;
    acl_free(acl);
    return 1;
#elif defined(__linux__)
    if (fgetxattr(fd, "system.posix_acl_access", NULL, 0) >= 0)
        return 1;
    if (errno != ENODATA)
        return -1;
    if (S_ISDIR(s.st_mode)) {
        if (fgetxattr(fd, "system.posix_acl_default", NULL, 0) >= 0)
            return 1;
        if (errno != ENODATA)
            return -1;
    }
    return 0;
#else
    errno = ENOTSUP;
    return -1;
#endif
}
