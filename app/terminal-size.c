#include <sys/ioctl.h>
#include <unistd.h>

int repoconductor_terminal_size(int *width, int *height)
{
    struct winsize window;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &window) == -1 ||
        window.ws_col == 0 || window.ws_row == 0) {
        return 0;
    }
    *width = window.ws_col;
    *height = window.ws_row;
    return 1;
}
