#ifndef FX_DURABILITY_H
#define FX_DURABILITY_H
/* Store durability switch. Off, the store skips fsync/syncfs barriers: a
 * cache whose entries can be recomputed trades crash durability for speed. */
void fx_store_set_durable(int durable);
int fx_store_durable(void);
int fx_durable_fsync(int fd);
int fx_durable_syncfs(int fd);
#endif
