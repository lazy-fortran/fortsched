# fortsched

Build infrastructure for the lazy-fortran toolchain. It builds on
[fortstd](https://github.com/lazy-fortran/fortstd) (strings, JSON, command
lines, hashing, tests) and [fortmcp](https://github.com/lazy-fortran/fortmcp)
(MCP servers), which hold the general modules fortsched once had.

`fo`, the build driver, uses `fortsched` as its shared infrastructure library.
[dat](https://github.com/lazy-fortran/dat), which stores and records runs, uses the
same store. Its [vision](https://github.com/lazy-fortran/dat/blob/main/VISION.md) describes
the common design.

## What it provides

| Module | Purpose |
|---|---|
| `fortsched_path` | Path normalization and manipulation |
| `fortsched_cache`, `fortsched_cache_fs`, `fortsched_cache_key` | Content-addressed artifact store |
| `fortsched_action_cache` | Action-level caching keyed by inputs and tool identity |
| `fortsched_action_result_record`, `fortsched_action_result_store` | Action result records and storage |
| `fortsched_immutable_*`, `fortsched_store_*` | Immutable artifact storage, manifests, leases, and eviction by size |
| `fortsched_dag` | Directed acyclic graph with topological sort and reverse-dependency closure |
| `fortsched_task`, `fortsched_scheduler`, `fortsched_task_server` | [Tasks for workers](doc/TASKS.md): messages, rules and server |
| `fortsched_lsp` | Language Server Protocol framing and message handling |
| `fortsched_proc` | Process execution |
| `fortsched_diag` | Diagnostic records |
| `fortsched_log` | Logging |

## Build

```bash
fo build
fo test
```

`fo` is the build driver for this ecosystem. `fpm build` and `fpm test` work
too and are what CI uses, since bootstrapping `fo` inside `fortsched`'s own CI would be
circular.

To use fortsched from another fpm project:

```toml
[dependencies]
fortsched = { git = "https://github.com/lazy-fortran/fortsched.git" }
```

## Executables

`fortsched-mcp-server` exposes fortsched functionality over JSON-RPC on stdio.

## Size limit of the store

Eviction needs locks that hold on all computers that use the store. On BeeGFS
they hold on one computer only, so there eviction removes nothing and returns
an unsupported status.

## License

MIT. See [LICENSE](LICENSE).
