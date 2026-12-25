/* The half of the terminal driver that runs in the new process: it makes the terminal its own and becomes the program.
 *
 * This happens before GHC's runtime starts, while the process has one thread. The runtime starts more, and on Linux a
 * thread cannot be started while another one replaces the program (copy_fs() in kernel/fork.c). Terminal.hs starts the
 * suite with these arguments: --exec-on-terminal TERMINAL PROGRAM ARGUMENTS */
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>
#ifdef __APPLE__
#include <util.h>
#else
#include <utmp.h>
#endif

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
    int terminal;
    if (argc < 2 || strcmp(argv[1], "--exec-on-terminal") != 0) return;
    if (argc < 4) refuse("usage", "--exec-on-terminal TERMINAL PROGRAM ARGUMENTS");
#ifdef __linux__
    require_one_thread();
#endif
    if ((terminal = open(argv[2], O_RDWR)) == -1) refuse(argv[2], strerror(errno));
    if (login_tty(terminal) == -1) refuse("login_tty", strerror(errno));
    if (ioctl(STDIN_FILENO, TIOCSWINSZ, &size) == -1) refuse("window size", strerror(errno));
    if (write(STDOUT_FILENO, ready, sizeof ready - 1) != (ssize_t)(sizeof ready - 1)) refuse("write", strerror(errno));
    execve(argv[3], argv + 3, envp);
    refuse(argv[3], strerror(errno));
}
