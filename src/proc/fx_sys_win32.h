/* fx_watch has no Windows version. */
#include <errno.h>

int fx_c_inotify_init(void) { errno = ENOTSUP; return -1; }
int fx_c_inotify_add_watch(int fd, const char *path, int mask)
{ (void)fd; (void)path; (void)mask; errno = ENOTSUP; return -1; }
int fx_c_inotify_rm_watch(int fd, int wd)
{ (void)fd; (void)wd; errno = ENOTSUP; return -1; }
int fx_c_inotify_close(int fd) { (void)fd; errno = ENOTSUP; return -1; }
int fx_c_inotify_poll(int fd, char *path, int length, int *kind, int timeout)
{ (void)fd; (void)path; (void)length; (void)kind; (void)timeout; errno = ENOTSUP; return -1; }
