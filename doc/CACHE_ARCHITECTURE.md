# Cache architecture

fx stores build results (compiled objects, module files, test receipts) for
fo, fortcache and Gremlin. The question is how to make repeated builds fast
without wearing out the disk: a cold 200-module build used to issue about 2500
`fsync` calls, and one-off results (a benchmark repetition, an abandoned
branch) were written to disk although nothing read them again.

## Design

```
                 publish                    restore (use)
   compiler ───────────────► RAM tier ◄───────────────────── build
                              │   ▲
          reuse: mark hot,    │   │ cold hit: copy up,
          queue for disk      ▼   │ mark hot
                         persist queue ──batch flush──► disk tier
```

| Property | Rule |
|---|---|
| Tiers | RAM tier (tmpfs, default `/dev/shm/fx-cache-<uid>`) over the existing durable disk store. Both are content addressed: action records point to manifests of SHA-256-named blobs. |
| Placement | A new result goes to RAM only. |
| Admission to disk | A result is queued for disk when it is restored a second time (proven reuse). Each process has its own queue and flushes only that one, in one batch when it reaches 16 KiB or its oldest entry is 5 min old, or when the program calls `tiered_flush`. A process therefore writes only to stores it used itself, also when processes of different fx versions share the RAM tier. A flush skips stores deleted since queueing, and queues of processes that ended without flushing are dropped after a day. One-off results never reach the disk. |
| Promotion | A disk hit is copied into RAM and marked hot, so the next use reads no disk. |
| Eviction | Segmented LRU: records are cold until reused, then hot (a `<id>.hot` marker). The evictor removes cold records first, least recently used first, and hot records only when no cold record is left. A scan of one-off results cannot evict reused ones. Unused entries also expire after `max_age`. |
| RAM budget | One budget per user for all build caches: 1/12 of physical memory, at least 256 MiB, at most 8 GiB (8 GiB on a 96 GB machine). The single RAM store, shared by fo, fortcache and every Gremlin lane, takes 3/4 (and at most half of the free tmpfs space); fo Gremlin's working trees take 1/4. tmpfs holds only what is stored, so the budget is a ceiling. `FX_CACHE_RAM_MAX_SIZE` overrides the store's share. |
| Isolation | RAM keys are `SHA-256(disk store path, epoch, key)`. The epoch is a token file in the disk store, so each cache directory stays independent, and deleting a disk store (`fo clean --cache`) retires its RAM entries. Blobs are shared across stores, since equal bytes have equal names. |
| Durability | No `fsync` in either tier by default: every entry can be recomputed. A restore verifies each blob's hash, a damaged upper-tier copy falls back to the intact lower tier, and a damaged blob is replaced on the next publication. A crash or reboot loses only RAM entries that never proved reuse. |
| Configuration | `FX_CACHE_RAM=0` disables the RAM tier, `FX_CACHE_RAM_DIR` places it. `FO_CACHE_SYNC=1` and `FORTCACHE_SYNC=1` restore per-entry `fsync`. |

## Sources

- Buck2 avoids writing intermediate outputs until a local action needs them
  ([deferred materialization](https://buck2.build/docs/users/advanced/deferred_materialization/)).
  The RAM tier plays the role of Buck2's remote store, and the disk sees a
  result only when it is needed again.
- memcached splits its LRU into HOT, WARM and COLD, treats items hit at least
  twice as active and moves them to WARM, "to better protect active items
  from scanning" ([new_lru.txt](https://github.com/memcached/memcached/blob/master/doc/new_lru.txt)).
  fx uses the same reuse threshold for the hot segment and for disk admission.
- Redis evicts by sampled LRU or by LFU with a Morris counter and a decay
  period ([key eviction](https://redis.io/docs/latest/develop/reference/eviction/)).
  fx keeps recency within a segment and uses the reuse marker as a one-bit
  frequency, which the age limit decays.
- ccache layers local storage under optional remote backends without syncing
  each entry ([manual](https://ccache.dev/manual/latest.html)), and Bazel
  combines a disk cache with a remote cache over the same action-cache and
  content-addressed-store split that fx uses
  ([remote caching](https://bazel.build/remote/caching)).
- Database buffer pools keep hot pages in memory and write batches instead of
  single updates. The RAM tier is the buffer pool and the persist queue the
  batched write.

## Open

- Hot records lose protection only by age; a decaying multi-level counter
  (Redis LFU) would let long-unused hot records drop back to cold sooner.
- A remote tier (fo PR #369) would sit below the disk tier with the same
  admission rule.
