# Task History

Every mutating operation in Corvus (creating a VM, importing a disk, applying a config, etc.) is recorded as a **task** in the database. Tasks track when an operation started, when it finished, whether it succeeded or failed, and any error messages — plus the name of the client that initiated the work.

Async operations (e.g., `crv disk import` without `--wait`, `crv apply` without `--wait`) return a task ID immediately. Use `crv task wait` to block until completion.

## Retention

Run `corvus-admin task cleanup 90d` to use the default user daemon database
at `~/.local/share/corvus/corvus.db`. With `--system-service`, the default is
`/var/lib/corvus/corvus.db`. Cleanup reports an error if the selected default
file is missing.

Run `corvus-admin task cleanup 90d --database /path/to/corvus.db` to delete
completed task trees older than 90 days. The database can also be a PostgreSQL
URL. An expired task's descendants are included even if they started later.
Trees with running or queued tasks are kept. Periods use whole days (`d`),
weeks (`w`), or 365-day years (`y`). The running daemon can share the database
with cleanup after it has applied schema version 17.

Quickstart enables the user timer. For an existing user installation, run:

```sh
corvus-admin deploy task-cleanup local --user-service --database "$HOME/.local/share/corvus/corvus.db"
```

Use the daemon's actual database setting. The service runs at 03:00 local time
each day and keeps one year of history. Override these settings with
`--on-calendar` and `--older-than`. For a system installation, use
`--system-service` and an absolute `--binary-path` if the system-installed
`corvus-admin` is outside `/usr/local/bin`. Check service results with
`journalctl --user -u corvus-task-cleanup.service` for a user installation.

## Client identity

Each Task row carries the `client_name` of the caller, surfaced as the `CLIENT` column in `crv task list` and as `Client:` in `crv task show`:

| Caller | `client_name` |
|--------|---------------|
| TLS client with CN `corvus-client:alice` | `alice` (the suffix after the role prefix) |
| TCP connection with TLS disabled | `local` |
| Unix-socket connection | `local` |
| Daemon-internal work (startup, graceful shutdown, supervisor reapply, …) | `system` |

The CN suffix is read out of the validated peer certificate during the TLS handshake, so the recorded identity matches the credentials the client actually presented.

## Commands

```bash
crv task list [options]     # List recent tasks
crv task show <id>          # Show task details
crv task wait <id> [--timeout <seconds>]   # Wait for a task to complete
crv task cancel <id>        # Request cancellation of a running task
```

## Listing Tasks

```bash
crv task list                              # Last 10 tasks
crv task list -n 50                        # Last 50 tasks
crv task list --subsystem vm               # Only VM operations
crv task list --result error               # Only failed tasks
crv task list --subsystem disk --result success  # Successful disk ops
crv task list --all                        # Include subtasks
```

| Option | Description |
|--------|-------------|
| `-n`, `--last` | Number of tasks to show (default: 10) |
| `--subsystem` | Filter by subsystem (see below) |
| `--result` | Filter by result (see below) |
| `-a`, `--all` | Include subtasks in the list |

### Subsystems

| Value | Operations |
|-------|------------|
| `vm` | create, start, stop, pause, reset, delete, edit, cloud-init |
| `disk` | create, register, import, overlay, clone, rebase, resize, delete, attach, detach, refresh |
| `network` | create, delete, start, stop, edit |
| `ssh-key` | create, delete, attach, detach |
| `template` | create, update, delete, instantiate |
| `shared-dir` | add, remove |
| `snapshot` | create, delete, rollback, merge |
| `system` | startup, shutdown |
| `apply` | apply |
| `build` | image-build pipeline (per-step snapshots, cache hits, artifact publish) |
| `node` | register, probe, drain, maintenance, delete |
| `migration` | cold-migrate VM between nodes |

### Results

| Value | Meaning |
|-------|---------|
| `success` | Completed successfully |
| `error` | Failed with an error |
| `running` | Still in progress |
| `not_started` | Queued but not yet started (subtask) |
| `cancelled` | Cancelled because a sibling subtask failed |

## Showing Task Details

```bash
crv task show 42
```

Displays the task's ID, parent task (if a subtask), timestamps, subsystem, command, entity (VM/disk/etc.), result, and error message (if any).

## Waiting for Completion

```bash
crv task wait 42              # Wait indefinitely
crv task wait 42 --timeout 60 # Wait up to 60 seconds
```

Blocks until the task finishes (success or error). Returns exit code 0 on success, 1 on error or timeout.

## Cancelling a Task

`crv task cancel <id>` requests best-effort cancellation of a running task. The
task remains visible through `task show` and `task list`; use `task wait` to
observe its final result.

Common use with async operations:

```bash
# Import a disk asynchronously, then wait
crv disk import large-image https://example.com/big.qcow2
# Output: Disk import started. Task ID: 42
crv task wait 42
```

## Subtasks

Composite operations (like `crv apply` or `crv template instantiate`) create a parent task with multiple subtasks. Each subtask tracks an individual step (create SSH key, create disk, create VM, etc.).

```bash
crv task list --all            # Show parent + subtasks
crv task show 42               # Parent task shows overall result
```

If any subtask fails, remaining sibling subtasks are cancelled and the parent task is marked as failed.

Running disk import and copy tasks use their message for phase and transfer
progress. Byte totals appear only when known. Inspect template copy subtasks
with `crv task show <parent-id>` or `crv task list --all`. These messages are
transient: finishing the task replaces them with its terminal result message.
