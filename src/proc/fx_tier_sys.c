/* Host facts for the RAM cache tier: physical memory, free bytes of a
 * filesystem and the user id that names the per-user RAM directory. */
#include <sys/statvfs.h>
#include <sys/types.h>
#include <unistd.h>

long long fx_tier_physical_bytes(void) {
#if defined(_SC_PHYS_PAGES) && defined(_SC_PAGESIZE)
    long pages = sysconf(_SC_PHYS_PAGES), size = sysconf(_SC_PAGESIZE);
    if (pages > 0 && size > 0) return (long long)pages * (long long)size;
#endif
    return 0;
}

long long fx_tier_free_bytes(const char *path) {
    struct statvfs fs;
    if (statvfs(path, &fs) != 0) return -1;
    return (long long)fs.f_bavail * (long long)fs.f_frsize;
}

int fx_tier_uid(void) { return (int)getuid(); }

#include <sys/stat.h>
#include <time.h>

/* Size in bytes and age in seconds of a file; -1 when it does not exist. */
int fx_tier_file_state(const char *path, long long *size, long long *age) {
    struct stat st;
    if (stat(path, &st) != 0) { *size = -1; *age = -1; return -1; }
    *size = (long long)st.st_size;
    *age = (long long)(time(NULL) - st.st_mtime);
    return 0;
}
