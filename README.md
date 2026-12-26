# fx

Build infrastructure for the lazy-fortran toolchain. It builds on
[fortstd](https://github.com/lazy-fortran/fortstd) (strings, JSON, command
lines, hashing, tests) and [fortmcp](https://github.com/lazy-fortran/fortmcp)
(MCP servers), which hold the general modules fx once had.

`fo`, the build driver, uses `fx` as its shared infrastructure library.
[dat](https://github.com/lazy-fortran/dat), which records and repeats runs, will use the
same store. Its [vision](https://github.com/lazy-fortran/dat/blob/main/VISION.md) describes
the common design.

## What it provides

| Module | Purpose |
|---|---|
| `fx_path` | Path normalization and manipulation |
| `fx_cache`, `fx_cache_fs`, `fx_cache_key` | Content-addressed artifact store |
| `fx_action_cache` | Action-level caching keyed by inputs and tool identity |
| `fx_action_result_record`, `fx_action_result_store` | Action result records and storage |
| `fx_immutable_*` | Immutable artifact storage, manifests, leases, and collection |
| `fx_dag` | Directed acyclic graph with topological sort and reverse-dependency closure |
| `fx_lsp` | Language Server Protocol framing and message handling |
| `fx_proc` | Process execution |
| `fx_watch` | Native Linux/macOS file watching |
| `fx_diag` | Diagnostic records |
| `fx_log` | Logging |

## Build

```bash
fo build
fo test
```

`fo` is the build driver for this ecosystem. `fpm build` and `fpm test` work
too and are what CI uses, since bootstrapping `fo` inside `fx`'s own CI would be
circular.

To use fx from another fpm project:

```toml
[dependencies]
fx = { git = "https://github.com/lazy-fortran/fx.git" }
```

## Executables

`fx-mcp-server` exposes fx functionality over JSON-RPC on stdio.

## Watcher lifecycle

Each watcher owns its subscriptions until `watcher_close`. Repeated registration,
root replacement and failed registration retain bounded descriptors; a failed root
can be followed by a useful subscription on the same watcher. Poll timeout and
backend failure are distinct outcomes. Native lifecycle tests exercise these public
operations without production fixture controls. Internal allocation failures are
not deterministically injected.

## Collection safety

Bounded immutable collection and size eviction refuse deletion on BeeGFS while
ownership snapshots rely on host-local locks. Inventory-only collection remains
available. These APIs return an unsupported status; automatic size eviction skips
these stores. Cross-host ownership serialization is required before enabling it.

## License

MIT. See [LICENSE](LICENSE).
