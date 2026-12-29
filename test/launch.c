/* The two parts of the terminal driver that are not in Terminal.hs: the new pseudo-terminal, and the half that runs in
 * the new process, which makes the terminal its own and becomes the program.
 *
 * The new process gets its terminal as standard input. No terminal is looked up or opened by its name: ptsname()
 * returns the name in a place that threads can share, and with glibc all of them do. Of two tests that start a program
 * at the same time one could then get the terminal of the other.
 *
 * The second part runs before GHC's runtime starts, while the process has one thread. The runtime starts more, and on
 * Linux a thread cannot be started while another one replaces the program (copy_fs() in kernel/fork.c). Terminal.hs
 * starts the suite with these arguments: --exec-on-terminal PROGRAM ARGUMENTS */
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>
#ifdef __APPLE__
#include <sys/event.h>
#include <util.h>
#else
#include <poll.h>
#include <pty.h>
#include <sys/syscall.h>
#include <utmp.h>
#endif

/* Both ends of a new pseudo-terminal, marked so that no program inherits them unasked. 0, or -1 and errno. */
int new_terminal(int *master, int *slave)
{
    int flags, problem;
    if (openpty(master, slave, NULL, NULL, NULL) == -1) return -1;
    /* A readiness notification can outlive the wait that registered it.
     * Only the driver must be nonblocking. Keep the program's end intact. */
    if (fcntl(*master, F_SETFD, FD_CLOEXEC) != -1 &&
        fcntl(*slave, F_SETFD, FD_CLOEXEC) != -1 &&
        (flags = fcntl(*master, F_GETFL)) != -1 &&
        fcntl(*master, F_SETFL, flags | O_NONBLOCK) != -1) return 0;
    problem = errno;
    close(*master);
    close(*slave);
    errno = problem;
    return -1;
}

/* Resize only the pair held by the driver. Never reopen a terminal by name. */
int resize_terminal(int master, int rows, int columns)
{
    struct winsize size = { .ws_row = rows, .ws_col = columns };
    return ioctl(master, TIOCSWINSZ, &size);
}

/* CaptureTests watches one known live writer independently of Capture's
 * group listing. Its new parent decides when to collect its exit status.
 * Bind the watch before either participant is released. */
int watch_writer(int pid, int group)
{
    if (pid <= 1 || group <= 1 || getpgid(pid) != group) return -1;
#ifdef __APPLE__
    int watch = kqueue();
    if (watch == -1) return -1;
    struct kevent registration;
    EV_SET(&registration, pid, EVFILT_PROC, EV_ADD | EV_ONESHOT, NOTE_EXIT, 0, NULL);
    if (fcntl(watch, F_SETFD, FD_CLOEXEC) == -1 ||
        kevent(watch, &registration, 1, NULL, 0, NULL) != 0) {
        close(watch);
        return -1;
    }
#else
    int watch = (int)syscall(SYS_pidfd_open, pid, 0);
    if (watch == -1) return -1;
#endif
    if (getpgid(pid) == group) return watch;
    close(watch);
    return -1;
}

/* A zero-time observation. 1 exited, 0 still live, -1 unknown. */
int writer_exited(int watch, int pid)
{
    if (watch < 0 || pid <= 1) return -1;
#ifdef __APPLE__
    struct kevent notice;
    struct timespec now = {0, 0};
    int count = kevent(watch, NULL, 0, &notice, 1, &now);
    if (count == 0) return 0;
    return count == 1 && notice.ident == (uintptr_t)pid && notice.filter == EVFILT_PROC &&
           !(notice.flags & EV_ERROR) && (notice.fflags & NOTE_EXIT) ? 1 : -1;
#else
    struct pollfd item = { .fd = watch, .events = POLLIN };
    int count = poll(&item, 1, 0);
    if (count == 0) return 0;
    return count == 1 && (item.revents & POLLIN) && !(item.revents & ~(POLLIN | POLLHUP)) ? 1 : -1;
#endif
}

static _Noreturn void refuse(const char *what, const char *why)
{
    fprintf(stderr, "launcher: %s: %s\n", what, why);
    _exit(126);
}

#ifdef __linux__
static void require_one_thread(void)
{
    int threads = 0, problem;
    struct dirent *entry;
    DIR *tasks = opendir("/proc/self/task");
    if (tasks == NULL) refuse("cannot count the threads", strerror(errno));
    /* The end of the list and an error look alike but for errno. A list that was not read to its end proves nothing. */
    while (errno = 0, (entry = readdir(tasks)) != NULL) threads += entry->d_name[0] != '.';
    problem = errno;
    if (closedir(tasks) == -1 && problem == 0) problem = errno;
    if (problem != 0) refuse("cannot count the threads", strerror(problem));
    if (threads != 1) refuse("not started", "this process does not have exactly one thread");
}
#endif

__attribute__((constructor)) static void launch(int argc, char **argv, char **envp)
{
    static const char ready[] = "[terminal ready]\n";
    /* What the program assumes if it does not know the size. */
    static const struct winsize size = { .ws_row = 40, .ws_col = 100 };
    if (argc < 2 || strcmp(argv[1], "--exec-on-terminal") != 0) return;
    if (argc < 3) refuse("usage", "--exec-on-terminal PROGRAM ARGUMENTS");
#ifdef __linux__
    require_one_thread();
#endif
    /* Refused if standard input is no terminal, and also if that terminal belongs to another session. */
    if (login_tty(STDIN_FILENO) == -1) refuse("login_tty", strerror(errno));
    if (ioctl(STDIN_FILENO, TIOCSWINSZ, &size) == -1) refuse("window size", strerror(errno));
    if (write(STDOUT_FILENO, ready, sizeof ready - 1) != (ssize_t)(sizeof ready - 1)) refuse("write", strerror(errno));
    execve(argv[2], argv + 2, envp);
    refuse(argv[2], strerror(errno));
}
