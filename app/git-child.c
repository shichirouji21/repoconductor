/* The Git worker is its child's only waiter. Keep the leader waitable
 * until all signals to that process group have been sent. */
#include <errno.h>
#include <signal.h>
#include <stddef.h>
#include <sys/types.h>
#include <sys/wait.h>

int repoconductor_can_wait(void)
{
    struct sigaction action;
    return sigaction(SIGCHLD, NULL, &action) == 0 &&
           action.sa_handler == SIG_DFL && !(action.sa_flags & SA_NOCLDWAIT);
}

/* Zero means no exit observed. A stopped child is still live. One is an
 * exit with status 0, two a signal and three any other exit. */
int repoconductor_child_exit(int pid)
{
    if (pid <= 1 || !repoconductor_can_wait()) return -1;
    for (;;) {
        siginfo_t info = {0};
        if (waitid(P_PID, (id_t)pid, &info, WNOHANG | WEXITED | WNOWAIT) < 0) {
            if (errno == EINTR) continue;
            return -errno;
        }
        if (info.si_pid == 0) return 0;
        if (info.si_pid != pid) return -ECHILD;
        switch (info.si_code) {
        case CLD_EXITED: return info.si_status == 0 ? 1 : 3;
        case CLD_KILLED:
        case CLD_DUMPED: return 2;
        default: return 0;
        }
    }
}

#ifdef __APPLE__
#include <sys/sysctl.h>
#include <sys/proc.h>

/* Darwin can return EPERM for a group consisting only of zombies. Never
 * infer that from errno alone. This is a bounded observation of our
 * dedicated same-user group while the leader is still waitable. */
static int only_zombies(int result, const struct kinfo_proc *members,
                        size_t bytes, size_t capacity, pid_t pid)
{
    if (result != 0 || !bytes || bytes >= capacity || bytes % sizeof(*members))
        return 0;
    int leaders = 0;
    for (size_t i = 0; i < bytes / sizeof(*members); ++i) {
        if (members[i].kp_eproc.e_pgid != pid ||
            members[i].kp_proc.p_pid <= 1 || members[i].kp_proc.p_stat != SZOMB)
            return 0;
        leaders += members[i].kp_proc.p_pid == pid;
    }
    return leaders == 1;
}
#endif

int repoconductor_group_stopped(int pid, int error)
{
#ifdef __APPLE__
    if (error != EPERM || pid <= 1)
        return 0;
    int before = repoconductor_child_exit(pid);
    if (before <= 0)
        return 0;
    int query[] = {CTL_KERN, KERN_PROC, KERN_PROC_PGRP, pid};
    struct kinfo_proc members[16];
    size_t bytes = sizeof members;
    int rc = sysctl(query, 4, members, &bytes, NULL, 0);
    return only_zombies(rc, members, bytes, sizeof members, pid) &&
           repoconductor_child_exit(pid) == before;
#else
    (void)pid;
    (void)error;
    return 0;
#endif
}

#include <dirent.h>
#include <fcntl.h>
#include <limits.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <unistd.h>

/* Whether the group of a child that has ended, and has not been waited for,
 * has another living member: 1 yes, 0 no, -1 cannot tell. Reads the number,
 * the group and the state of processes and sends nothing. The child itself
 * has to be listed, or the list is not the one that was asked for. */
#ifdef __APPLE__
static int living_members(int pid)
{
    int query[] = {CTL_KERN, KERN_PROC, KERN_PROC_PGRP, pid};
    for (size_t room = 64; room <= 16384; room *= 4) {
        size_t bytes = room * sizeof(struct kinfo_proc);
        struct kinfo_proc *members = malloc(bytes);
        if (!members)
            return -1;
        int rc = sysctl(query, 4, members, &bytes, NULL, 0);
        int full = rc != 0 ? errno == ENOMEM : bytes >= room * sizeof *members;
        int leader = 0, living = 0, odd = rc != 0 || bytes % sizeof *members;
        for (size_t i = 0; !odd && !full && i < bytes / sizeof *members; ++i) {
            if (members[i].kp_eproc.e_pgid != pid)
                odd = 1;
            else if (members[i].kp_proc.p_pid == pid)
                leader = members[i].kp_proc.p_stat == SZOMB;
            else if (members[i].kp_proc.p_stat != SZOMB)
                living = 1;
        }
        free(members);
        if (!full)
            return odd || !leader ? -1 : living;
    }
    return -1;
}
#else
#include <stdio.h>
#include <string.h>

/* Some systems keep the records of other users closed. The group is made of
 * our own processes, so one of another user does not belong to it. */
static int of_another_user(const char *name)
{
    char path[64];
    struct stat owner;
    if (snprintf(path, sizeof path, "/proc/%s", name) >= (int)sizeof path || stat(path, &owner) != 0)
        return 0;
    return owner.st_uid != geteuid();
}

/* The name in the second field can contain anything, so the fields are read
 * from behind its last parenthesis. 0 is a process that is gone. A record
 * counts only if it was read to its end, belongs to this number and goes on
 * after the group, or a part of a number could pass for all of it. */
static int process_state(const char *name, char *state, int *group)
{
    char path[64], text[1024];
    if (snprintf(path, sizeof path, "/proc/%s/stat", name) >= (int)sizeof path)
        return -1;
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0)
        return errno == ENOENT || errno == ESRCH ||
               ((errno == EACCES || errno == EPERM) && of_another_user(name)) ? 0 : -1;
    size_t have = 0;
    ssize_t count = 1;
    int problem = 0;
    while (count != 0 && have < sizeof text) {
        count = read(fd, text + have, sizeof text - have);
        if (count > 0)
            have += (size_t)count;
        else if (count < 0 && errno != EINTR) {
            problem = errno;
            break;
        }
    }
    close(fd);
    if (problem)
        return problem == ESRCH ? 0 : -1;
    if (have == 0 || have == sizeof text || memchr(text, 0, have))
        return -1;
    text[have] = 0;
    char *rest = strrchr(text, ')');
    int number, parent;
    char after;
    if (!rest || sscanf(text, "%d (", &number) != 1 || number != atoi(name) ||
        sscanf(rest + 1, " %c %d %d%c", state, &parent, group, &after) != 4 || after != ' ')
        return -1;
    return strchr("RSDTtZXxKWPI", *state) ? 1 : -1;
}

static int living_members(int pid)
{
    DIR *processes = opendir("/proc");
    if (!processes)
        return -1;
    int leader = 0, living = 0, odd = 0;
    for (;;) {
        errno = 0;
        struct dirent *entry = readdir(processes);
        if (!entry) {
            odd |= errno != 0;
            break;
        }
        const char *name = entry->d_name;
        if (!*name || strspn(name, "0123456789") != strlen(name))
            continue;
        char state;
        int group, known = process_state(name, &state, &group);
        if (known < 0)
            odd = 1;
        else if (known && group == pid) {
            int dead = state == 'Z' || state == 'X' || state == 'x';
            if (atol(name) == pid)
                leader = dead;
            else if (!dead)
                living = 1;
        }
    }
    if (closedir(processes) != 0)
        odd = 1;
    return living ? 1 : odd || !leader ? -1 : 0;
}
#endif

/* A list that is read piece by piece can miss a process that a member starts
 * just before it ends itself. Numbers are given out and listed in ascending
 * order, so the new one usually still comes. After the highest number they
 * begin again, and then only the next reading finds it. So the group has to
 * be empty twice. */
int repoconductor_group_others(int pid)
{
    if (pid <= 1 || repoconductor_child_exit(pid) <= 0)
        return -1;
    int first = living_members(pid);
    if (first != 0)
        return first;
    int second = living_members(pid);
    return repoconductor_child_exit(pid) > 0 ? second : -1;
}

/* What a child must not get: a terminal that is not closed on its way. The
 * process library closes the numbers below the open-file limit in the child.
 * It keeps that limit in an int. So nothing is known to be closed if there is
 * no limit or if no int holds it, and then every number from three on counts.
 * A launcher can also have lowered the limit below a terminal it had open.
 *
 * Other threads open and close descriptors of ours meanwhile. None of them is
 * a terminal, and one that is gone reaches nobody. They are never changed
 * here, nor are those that somebody else has left to us. */
int repoconductor_can_isolate(void)
{
    long limit = sysconf(_SC_OPEN_MAX);
    int closed = limit > 3 && limit <= INT_MAX ? (int)limit : 3;
#ifdef __APPLE__
    DIR *fds = opendir("/dev/fd");
#else
    DIR *fds = opendir("/proc/self/fd");
#endif
    if (!fds)
        return 0;

    int complete = 0;
    for (;;) {
        errno = 0;
        struct dirent *entry = readdir(fds);
        if (!entry) {
            complete = errno == 0;
            break;
        }
        const char *name = entry->d_name;
        if (name[0] == '.' && (!name[1] || (name[1] == '.' && !name[2])))
            continue;
        char *end;
        long fd = strtol(name, &end, 10);
        if (errno || *end || end == name || fd < 0 || fd > INT_MAX)
            break;
        if (fd < closed)
            continue;
        int flags = fcntl((int)fd, F_GETFD);
        if (flags == -1 && errno == EBADF)
            continue;
        if (flags == -1)
            break;
        if (flags & FD_CLOEXEC)
            continue;
        /* Only a character device can be a terminal. Others, such as sockets,
         * answer isatty with errors of their own, which say nothing here. */
        struct stat kind;
        if (fstat((int)fd, &kind) != 0) {
            if (errno == EBADF)
                continue;
            break;
        }
        if (!S_ISCHR(kind.st_mode))
            continue;
        errno = 0;
        if (isatty((int)fd) || (errno != ENOTTY && errno != EBADF))
            break;
    }
    return closedir(fds) == 0 && complete && sysconf(_SC_OPEN_MAX) == limit;
}
