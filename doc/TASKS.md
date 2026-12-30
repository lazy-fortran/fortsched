# Tasks for workers

A scheduler hands out tasks over HTTP. A worker runs them and returns the results. This is version 1 of
the bytes they exchange. `fortsched_task` reads and writes them, `fortsched_scheduler` and `fortsched_task_server` are the scheduler, `fortsched_worker` is the worker for Linux. The other one is part of
[FortOS](https://github.com/lazy-fortran/fortos/blob/main/design/WORKER.md).

## Use

```fortran
call task_server_open(server, store, status, address='')      ! server%port, all addresses of this computer
call task_server_admit(server, 'w1', secret, status)          ! 32 random bytes that the worker gets too
call task_server_add(server, task, limits, key, status)       ! its files are in the store
call task_server_wait(server, ended, found, status)           ! ended%key, ended%report, ended%is_repeatable
```

The program that has the tasks runs the server itself. Without `address` only this computer can connect, and no key is needed.
A task goes to three workers at most. It waits ten seconds before it returns to a worker where it failed.
Adding a task again is no second task: a result it has comes once more, and after a limit or three failures it runs again with the new limits.

A worker on Linux runs one job at a time. Several can share a folder, which keeps the files of tasks for the next ones:

```sh
FORTSCHED_WORKER_KEY=... fortsched-worker 192.168.1.5 8000 /var/tmp/fortsched w1
```

| Property of the Linux worker | |
|---|---|
| Surroundings | the job sees its folder as `/` through `job%root` of fortstd, which needs user namespaces |
| Time, memory, bytes written | looked at every 2 ms at first, then every 50 ms, so a job can exceed a limit by what it uses in between |
| Memory | sum of the peaks of its processes |
| Lost claim | the job is stopped and nothing is reported |
| Crash of the worker | the job ends with it, the next worker in this folder removes the rest |
| Scheduler that does not answer | the worker ends after ten minutes |
| Largest value | any size to the worker, in parts of 64 MiB. 1 GiB back |

## Notation

- Every message is a sequence of lines. A line ends with one line feed (byte 10), also the last one.
  Its fields are separated by one space.
- `N` is a decimal integer from 0 to 9223372036854775807 without sign or leading zeros.
- `HASH` is a SHA-256 in 64 lower-case hexadecimal digits.
- `TEXT` is `N`, one space and `N` arbitrary bytes. A line feed among them does not end the line.
- `PATH` is a `TEXT` of 1 to 4096 bytes relative to the root of the job. It has no leading, trailing or
  double `/`, no component `.` or `..` and no zero byte. The root itself is the path `.`.
- **All times are in microseconds, all sizes in bytes.**
- Lines come in the order given here. `*` marks lines that may be absent or repeated.
- A reader refuses anything else, including unknown lines. A new version has a new number in the first line.

## Task

```text
task 1
system x86_64-linux
folder PATH
argument TEXT        *  the first is the program
variable TEXT        *  NAME=VALUE, sorted
file MODE HASH N PATH  *  N is the size, sorted by path
output PATH          *  sorted
```

**The key of a task is the SHA-256 of exactly these bytes.** Everything that may change the result is in
them. A task is itself a value of the store, and its key is its name.

- `system` names the instruction set and the system calls that the program uses. `x86_64-linux` is the first version of
  x86-64, without AVX. Newer ones get names of their own, such as `x86_64-v3-linux`.
  A name has 1 to 64 characters of a-z, 0-9, `_` and `-`. The program has to start on every machine with this name. If it chooses
  its code by the processor, as some libraries do, its result may differ between workers.
- `folder` is the working folder. It is created if no file lies in it.
- The first argument is the path of the program in the map, like other paths. It is passed to the program
  unchanged. No argument and no variable holds a zero byte.
- `variable` lines are the whole environment. Standard input is empty.
- `MODE` is `x` for an executable file and `-` for all others. Links are resolved before the task is written.
  All folders above a file exist.
- `output` names files or folders that are returned. The job may write anywhere in its root, but nothing
  else is kept.
- Sorted means ascending by bytes, without repetition. A longer text follows its own beginning.

The job finds the same surroundings on every system:

- Owner and user are 0. Files with `x` have the permissions 755, others 644, folders 755.
- All files and folders have the modification time 1980-01-01 00:00 UTC (315532800 seconds). Some programs take the time 0 for
  a missing one, and zip files hold none before 1980.
- `/tmp` is an empty folder, `/dev` holds `null`, `zero`, `full`, `random` and `urandom`. There is no `/proc` and
  no `/sys`, no terminal and no network.
- Standard output and standard error are two pipes. Some runtime libraries hold back their lines in a file and not in a pipe, which
  changes the order and so the hash.
- Clock and random numbers are not fixed. A task that uses them for its answer is not repeatable.

Two tasks with the same key are the same task. Limits are not part of it, because a result that a limit
ended is not kept.

## Result

```text
result 1
task HASH
end exit N           or  end signal N
stdout HASH N
stderr HASH N
file MODE HASH N PATH  *  sorted by path
```

The files are those found at the `output` paths. An output that does not exist is left out. A link counts as the file
that it points to and is left out if that is a folder or lies outside the root. A file that lies in two outputs appears once.
Time and memory are not in the result. Two runs of the same task with the same answer therefore give the same bytes.

## Messages

Every request except those for values is a `POST`. The answer has HTTP status 200 and one of the bodies below.
Status 400 means a wrong format, 401 a wrong check, 404 an unknown value or claim. For status 500 and above, and
after a broken connection, the worker repeats the request after one second, then after twice the time, at most one minute.

### Request for a task: `POST /claim`

```text
worker 1
system x86_64-linux  *
memory N                 for one job
fixed                *   the worker cannot extend its claim
```

A worker that says `fixed` gets only claims with a `wall` above 0 and a lease of at least `wall` plus 60 seconds for the
transfer of values.

One of three answers:

```text
wait N                   no task at the moment, ask again after this time
```

```text
stop                     no more tasks, the worker ends
```

```text
claim 1
id ID                    1 to 64 characters of a-z, 0-9 and -
lease N                  time from the arrival of this answer to the end of the claim
wall N                   limits of the job: elapsed time
processor N              processor time of all its processes
memory N                 memory of all its processes
written N                bytes written to files, standard output and standard error
key HASH
task N                   size of the task
...                      N bytes of the task
```

A limit of 0 means none. The worker compares the hash of the task with `key`.

### Extension: `POST /claim/ID`

Empty body. The worker sends it at the latest when half of the lease is over.

```text
lease N                  time from the arrival of this answer
```

```text
stop                     end the job, no report is expected
```

### Values

| Request | Body | Answer |
|---|---|---|
| `GET /value/HASH` | | the bytes. With `Range: bytes=A-B` status 206 and this part |
| `POST /missing` | lines `HASH` | those that the store lacks, in the same form and order |
| `PUT /value/HASH` | the bytes | empty. Status 400 if the hash differs |

The worker sends all values of a result before the report. The result itself is part of the report.

### Report: `POST /result`

```text
report 1
id ID
wall N                   used by the job
processor N
memory N                 largest amount at one time
ended result             or  ended limit NAME  or  ended failure TEXT
result N                 only after `ended result`: size of the result
...                      N bytes of the result
```

- `limit` is followed by `wall`, `processor`, `memory` or `written`. Such a task may run again with larger limits.
  When all programs of a job wait for each other, the worker may report `wall` at once.
- `failure` means that the worker could not run the task, for instance because a value is missing or the program
  cannot be started. The text is for people. The task goes to another worker, and after three failures to none.

The answer is `ok`, also for a report that arrives twice or after the end of the claim. A second result
with other bytes is kept beside the first, and the task is marked as not repeatable.

## Check

At its start a worker receives a name (as `ID`) and a secret key of 32 bytes. Each request then has three more header lines:

```text
Fortsched-Worker: ID
Fortsched-Number: N             greater than in every earlier request of this worker
Fortsched-Check: C              64 lower-case hexadecimal digits
```

`C` is the HMAC-SHA-256 ([RFC 2104](https://www.rfc-editor.org/rfc/rfc2104)) with this key over

```text
request
METHOD PATH              for example  POST /claim
ID
N
HASH                     of the body, also of an empty one
```

An answer has the header line `Fortsched-Check` with the HMAC over

```text
reply
C                        of the request
STATUS                   for example  200
HASH                     of the body
```

The number rejects repeated requests. After a broken connection the worker therefore sends the request with a new number.
Answers to `GET /value` have no check, because the hash in the path covers the value. The check does not hide anything.
Without a key both sides leave the header lines out. This is meant for tests on one computer.

## Example

[`test/task`](../test/task) holds one task with all messages, byte for byte. Its files are short texts, not a
program, so it tests the format and not a run. The secret key of the example is the 32 bytes 0, 1, ..., 31.

| File | Content |
|---|---|
| `task` | the task, key `cd3eb107c47d2104a0beefda4f5d18ba906e7adb97b9c4c31b1d799a33a5ff53` |
| `result` | its result, SHA-256 `1c45ca10829fbdcaa5b03d90d656038389cdea8a18f21a9b4c8e49bdd26e9785` |
| `claim-request` | body of `POST /claim` |
| `claim-answer` | body of the answer |
| `report` | body of `POST /result` |
| `checked-request` | bytes under the check of `POST /claim`, worker `w1`, number 1: `53e00de50549b43e6eb4af09a01760cf3166f6bbe4b94703d0634a88a6b0ab33` |
| `checked-answer` | bytes under the check of its answer: `9c6365afc847ef9008744182be500a3a6e58278c77222221020fc406f1718e44` |
| `checked-report` | bytes under the check of `POST /result`, number 2: `7d1294fbeec595e3983d75ec13eb803053066194aabba03c192771fbb42b5cd1` |
