#define _GNU_SOURCE
#include "fx_durability.h"
#include <stdatomic.h>
#include <unistd.h>
#ifdef _WIN32
#include "../../include/fx_win_store.h"
#endif

static atomic_int durable = 1;

void fx_store_set_durable(int on) { atomic_store(&durable, on != 0); }

int fx_store_durable(void) { return atomic_load(&durable); }

int fx_durable_fsync(int fd) {
    return atomic_load(&durable) ? fsync(fd) : 0;
}

int fx_durable_syncfs(int fd) {
#if defined(__linux__)
    return atomic_load(&durable) ? syncfs(fd) : 0;
#else
    return atomic_load(&durable) ? fsync(fd) : 0;
#endif
}
