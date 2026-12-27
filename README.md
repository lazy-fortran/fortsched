# fx

Build infrastructure for the lazy-fortran toolchain. It builds on
[fortstd](https://github.com/lazy-fortran/fortstd) (strings, JSON, command
lines, hashing, tests) and [fortmcp](https://github.com/lazy-fortran/fortmcp)
(MCP servers), which hold the general modules fx once had.

`fo`, the build driver, uses `fx` as its shared infrastructure library.
[dat](https://github.com/lazy-fortran/dat), which stores and records runs, uses the
same store. Its [vision](https://github.com/lazy-fortran/dat/blob/main/VISION.md) describes
the common design.

## What it provides

| Module | Purpose |
|---|---|
| `fx_path` | Path normalization and manipulation |
| `fx_cache`, `fx_cache_fs`, `fx_cache_key` | Content-addressed artifact store |
| `fx_action_cache` | Action-level caching keyed by inputs and tool identity |
| `fx_action_result_record`, `fx_action_result_store` | Action result records and storage |
| `fx_immutable_*`, `fx_store_*` | Immutable artifact storage, manifests, leases, and eviction by size |
| `fx_dag` | Directed acyclic graph with topological sort and reverse-dependency closure |
| `fx_task`, `fx_scheduler`, `fx_task_server` | [Tasks for workers](doc/TASKS.md): messages, rules and server |
| `fx_lsp` | Language Server Protocol framing and message handling |
| `fx_proc` | Process execution |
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

## Size limit of the store

Eviction needs locks that hold on all computers that use the store. On BeeGFS
they hold on one computer only, so there eviction removes nothing and returns
an unsupported status.

## License

MIT. See [LICENSE](LICENSE).
