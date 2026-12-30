# Fortsched goals

Fortsched supplies reusable infrastructure for Fo and other consumers. Apply
[goals and architectural freedom](https://github.com/lazy-fortran/fo/blob/main/doc/GOAL_DRIVEN_DEVELOPMENT.md):
choose the smallest adequate design and defer internal architecture until needed.
Public consumer contracts and independently correct behavior remain binding.

## Role in the stack

The [architecture](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md) gives fortsched one subject: tasks. It keeps the dependencies of tasks, claims, budgets and the choice of a place, and starts work.

- [ ] The store moves out. fortsched asks for values and names through six operations (add, read, list and remove a value, read a name, change several names or none), and the program that uses fortsched supplies them.
      fo and fortsched's own tests supply a folder first, then [fortstor](https://github.com/lazy-fortran/fortstor). `fortsched_immutable_*`, `fortsched_store_*`, `fortsched_cache*` and `fortsched_tiered_store` are deleted here afterwards.
- [ ] Tasks and claims are entries in a log of names, so that the list survives the loss of a machine. A claim has a number that only grows, and a result with an old one is refused.
- [ ] A task can hand in a saved state while it is not finished, by an agreed exit code as in HTCondor or through a file. The next claim starts from it.
- [ ] A machine can be emptied: no new tasks, a warning with time to save, then the claims end.
- [ ] A place for a task is chosen by measured cost: where its values lie, free cores, memory, GPU, waiting time, class of the task.
- [ ] A group of tasks starts together or not at all, as MPI needs it.
- [ ] Slurm as a place that runs tasks.
- [ ] The usual commands of Slurm as a view: `sbatch` with `#SBATCH`, `srun`, `squeue`, `scancel`. An unknown option is an error.

Two schedulers never own the same machine. New code for storage is not added here.

## Current priorities

- Support the working Fo resident loop with cheap correct storage/cache use
  ([#57](https://github.com/lazy-fortran/fortsched/issues/57)). Repair demonstrated
  consumer costs and recheck the exact Fo consumer; no speculative cache layer.
- Substantially reduce maintained production/test/support/documentation through
  [Fo #205](https://github.com/lazy-fortran/fo/issues/205) and #52 while retaining
  useful independent failure detection.
- Keep strict JSON, filesystem events, publication and owned resource behavior
  correct for current consumers (#54, #53, #51).
- Reclaim unneeded immutable material safely and with bounded maintenance (#44),
  enabling deletion only after live consumer ownership is fully covered.

- The general modules moved out (Chris, 2026-12-16): strings, JSON, command
  lines, hashing and the test framework into
  [fortstd](https://github.com/lazy-fortran/fortstd), the MCP server into
  [fortmcp](https://github.com/lazy-fortran/fortmcp). The DAG stays as part
  of fo's build infrastructure.

- Move every call to the operating system behind the [system interface](https://github.com/lazy-fortran/fortstd/blob/main/SYSTEM.md) of fortstd
  and delete the C sources in `src/proc` and `include` group by group: files and folders, then programs and
  watching, then the store. The rules of the store become Fortran, and its tests stay unchanged. fortsched is the
  first user, on Linux, macOS and Windows ([plan](https://github.com/lazy-fortran/fortstd/blob/main/PLAN.md#d5-system-interface)).

## Required outcomes

| Area | Success |
| --- | --- |
| Shared reuse | Exact immutable bytes and complete result graphs; conflicts are explicit |
| Publication/recovery | Concurrent or interrupted writers cannot create partial reusable success |
| Retention | Live/retained work survives cleanup; unused material can be reclaimed safely |
| Warm operation | Valid local results avoid needless initialization, revalidation and metadata writes |
| JSON | Strict lossless values and truthful errors remain compatible across consumers |
| Watch/process services | Useful events and bounded lifecycle cleanup preserve unrelated work |
| Native tests | Independent meaningful failures remain covered without production fixture policy |

Held-FD materialization (`537a165`) and warm local preflight (`76bdfbd`, main
through `c8fb7ef`) passed their owning checks and original Fo consumer checks.
This does not establish final end-to-end speed. Earlier storage, watcher,
JSON and native-test deliveries should be reused; remaining open issues are
their actual unresolved goals, not instructions to recreate finished work.
