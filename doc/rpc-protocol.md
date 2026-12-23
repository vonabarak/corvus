# Corvus RPC Protocol (Cap'n Proto)

Corvus speaks [Cap'n Proto](https://capnproto.org/) RPC between the
`corvus` daemon and the `crv` CLI. The wire schema is the source of
truth, lives under [`schema/`](../schema/), and can be consumed
directly from any language with a Cap'n Proto binding (Python,
TypeScript, Rust, …). This document gives a high-level tour and a
runnable Python example.

## Files

| File | Purpose |
|---|---|
| `schema/corvus.capnp` | Root `Daemon` interface; entry point for everything. |
| `schema/common.capnp` | Cross-cutting types: `EntityRef`, `NamedRef`, `StatusInfo`, `ViewGrant`. |
| `schema/enums.capnp` | Shared enums (`VmStatus`, `DriveFormat`, `TaskResult`, …). |
| `schema/vm.capnp` | `VmManager` + `Vm` cap; per-VM lifecycle, snapshots, console. |
| `schema/disk.capnp` | `DiskManager` + `Disk` cap; CRUD, overlays, snapshots, version cleanup. |
| `schema/network.capnp` | `NetworkManager` + `Network` cap; virtual networks. |
| `schema/node.capnp` | `NodeManager` + `Node` cap; node registration, health, and scheduling metadata. |
| `schema/sshkey.capnp` | `SshKeyManager` + `SshKey` cap. |
| `schema/template.capnp` | `TemplateManager` + `Template` cap. |
| `schema/task.capnp` | `TaskManager` + `Task` cap; async-op history + progress sub. |
| `schema/cloudinit.capnp` | `CloudInitManager` + custom user-data CRUD. |
| `schema/streams.capnp` | Streaming callbacks: `ByteSource`, `ByteSink`, `BuildEventSink`, `ApplyEventSink`, `DiskProgressSink`, `GuestAgentStatusSink`, `TaskProgressSink`, plus `Handle` token. |

## Capability tree

The bootstrap cap is `Daemon`. Every subsystem hangs off it:

```
Daemon
├── vms       → VmManager → Vm (lifecycle, console, snapshots…)
├── disks     → DiskManager → Disk (overlays, snapshots…)
├── networks  → NetworkManager → Network
├── nodes     → NodeManager → Node
├── sshKeys   → SshKeyManager → SshKey
├── templates → TemplateManager → Template
├── tasks     → TaskManager → Task
├── cloudInit → CloudInitManager
├── ping, status, shutdown          (local methods)
├── apply (yaml, wait) → (result, taskId)
└── build (yaml, sink :BuildEventSink) → (taskId)
```

Resource caps (`Vm`, `Disk`, …) are first-class objects on the wire.
Once you hold a `Vm` cap, calling `.show()` on a deleted VM gives a
clean `notFound` exception rather than a daemon crash or a stale
ID confusion.

## Guest file streams

`Vm.uploadFile(path, source)` pulls `ByteSource.read(maxBytes)` replies
containing `chunk` and `eof`. `Vm.downloadFile(path, sink)` pushes
`ByteSink.write(chunk)` calls and ends the sink after closing the guest
handle. Both methods return `bytesTransferred :UInt64`. File chunks are
limited to 32768 bytes and there is one outstanding callback at a time.
The daemon routes these capabilities to the VM's nodeagent, proxying the
byte stream over existing RPC connections. Callbacks are scoped to the
transfer and reject calls after completion or failure.

Protocol version 5 changes the nodeagent's `vmGuestWriteFile` from an inline
buffer to a `ByteSource` and adds `vmGuestReadFile`. Update all components
together. See [guest files](guest-files.md) for completion, timeouts, and
partial-upload behavior.

## Display screenshots

Protocol version 6 adds `Vm.screenshot(sink) -> bytesTransferred` and
`Session.vmScreenshot(vmId, sink) -> (status, message, bytesTransferred)`.
Update daemon, nodeagents, and clients together. The daemon routes the sink
to the owning node without recording a task. The nodeagent holds the VM
operation lock during QMP `screendump` with `format: "png"`, then streams a
private temporary PNG in chunks of at most 32768 bytes. Capture times out
after 30 seconds; each sink callback times out after 60 seconds. Successful
completion ends the sink; failure aborts it and removes the temporary file.
The typed node status distinguishes an absent/exited VM, a headless VM, and
capture failure. Client destinations are local and published only after
successful completion and matching byte counts, without replacing a file.

## Entity references

### Input lookups

Everywhere the legacy protocol accepted a textual `Ref` that the
daemon parsed as an integer ID or a name, the Cap'n Proto schema
uses a union:

```capnp
struct EntityRef {
  union {
    id   @0 :Int64;
    name @1 :Text;
  }
}
```

Third-party clients pick the branch explicitly, with no ambiguity.
The `crv` CLI keeps the old single-token UX (`crv vm start web-1`
or `crv vm start 42`): it parses bare digits as `id`, otherwise
`name`, and encodes the union locally. Names that happen to be all
digits are unaddressable by name from the CLI; library users can
construct an `EntityRef.name = "42"` to reach them.

### Output references

Every JSON / REST response field that refers to a different entity must use the
nested `{id, name}` shape, never flat `<role>_id` plus `<role>_name` fields. Use
the shared `NamedRef` type:

- **Cap'n Proto**: `Common.NamedRef` in [`schema/common.capnp`](../schema/common.capnp).
- **Haskell**: `Corvus.Protocol.NamedRef` (record with `nrId`, `nrName`).
- **Python**: `corvus_client.types.NamedRef`.
- **TypeScript**: `NamedRef` in [`frontend/src/api/refs.ts`](../frontend/src/api/refs.ts).

Optional references become `Maybe NamedRef` / `NamedRef | None` /
`NamedRef | null`. On the wire the absence is encoded as `id == 0`; the
language-level converters translate to the appropriate nullable type at the
boundary so consumers never see the sentinel.

The field name on the container is the role, not the entity's name: a drive's
reference to its image is `disk_image: NamedRef`, not `image` or
`disk_image_ref`. When in doubt, mirror the foreign-key column name in the
database (`drive.disk_image_id` -> field `disk_image`).

Two narrow carve-outs:

- `TaskInfo.parent_id` stays flat (`Maybe Int64`) because tasks do not carry a
  human-readable name field.
- Input-side RPC lookups use `Common.EntityRef` (a separate id-or-name union; see
  `Corvus.Wire.Common.EntityRef`). `NamedRef` is output-only.

Database-only references that never surface in CLI / REST / client output, such
as internal task-tracking columns, are exempt.

## Streaming

The `schema/streams.capnp` file declares six sink caps the daemon
either consumes or produces:

- **`ByteSink`** -- generic byte pipe. Used by `Vm.serialConsole` /
  `Vm.hmpMonitor` in **both** directions: the caller supplies a
  `ByteSink` for daemon-to-client bytes, and the daemon returns
  another `ByteSink` for client-to-daemon bytes.
- **`BuildEventSink`** -- one-way push of `BuildEvent`s during a
  `Daemon.build` invocation. Caller supplies the sink and gets the
  parent task id back synchronously.
- **`ApplyEventSink`** -- one-way push of `ApplyEvent`s during a
  `Daemon.apply` invocation. Each phase of the declarative apply
  (`sshKeys`, `disks`, `networks`, `vms`, `templates`) emits a
  `phaseStart` followed by per-entity `entityStart` / `entityEnd`
  pairs; disk imports that download from a URL emit
  `downloadStart` / `downloadProgress` / `downloadEnd` between the
  disk's `entityStart` and `entityEnd`. Closed with a single
  `applyEnd` followed by `end()`.
- **`DiskProgressSink`** -- one-way `progress(phase, completed, total)`
  pushes from a node agent back to the daemon during a
  `Session.diskDownload` URL transfer or `Session.diskImportFromPeer` copy. `total == 0` until
  Content-Length is probed (or stays 0 if the server didn't return
  one). Progress callbacks time out after five seconds; a failed observer
  is disabled for the rest of the transfer. Protocol version 10 adds this
  shared sink to peer copies. Internal to the daemon/node-agent path; not exposed to CLI
  clients.
- **`GuestAgentStatusSink`** -- one-way push from
  `Vm.subscribeGuestAgent`. Each poll cycle the daemon pushes a
  `GuestAgentStatus` (state, enabled, last successful healthcheck) for
  every subscriber.
- **`TaskProgressSink`** -- one-way push from
  `TaskManager.subscribe`. The schema defines `started`,
  `progress`, and `finished` variants. Running progress labels are also
  persisted as the task message for list/show/wait polling. Terminal
  completion replaces the message, and late progress is ignored.

> **Flow control.** The Haskell `capnp` library doesn't yet
> implement the `stream` keyword's automatic flow control, so the
> schema methods all return `()`. Senders are expected to keep a
> small window of in-flight `push` calls; the daemon does this
> conservatively (one call at a time) for now.

## Lifetimes & subscription handles

Subscription methods (`Vm.subscribeGuestAgent`,
`TaskManager.subscribe`) return a `Handle` cap. The cap has no
methods -- it's purely a lifetime token. Drop it on the client side
(let GC sweep it, or `release` it) and the daemon's next push to
the corresponding sink will fail, after which the subscriber is
pruned. There's no explicit `unsubscribe` method.

## Errors

Errors are conveyed as Cap'n Proto exceptions. The daemon throws
strings like `"VM not found"`, `"Serial console buffer not
available"`, validation messages, etc. Pure result responses
(state transitions, ids of newly-created entities) stay as
struct returns.

### Structured Wire Error Codes (B3)

Starting with RPC protocol version **2**, the daemon emits **structured
error codes** on the wire, enabling clients to map errors to typed
exceptions via a simple dictionary lookup instead of regex-matching
free-text messages.

#### Wire Format

Every RPC failure from the daemon is rendered as:

```
<code> :: <message>
```

- `<code>`: A stable snake_case token from the `ErrorCode` enum (see below)
- `::`: The fixed delimiter (space-colon-colon-space)
- `<message>`: Human-readable error description

Example: `vm_not_found :: VM 'web-1' not found`

#### Error Code Enum

The `ErrorCode` enum in `schema/enums.capnp` defines the complete set
of machine-readable codes:

| Code | Meaning | HTTP Status (web gateway) |
|---|---|---|
| `vm_not_found` | No VM matches the reference | 404 |
| `disk_not_found` | No disk image matches the reference | 404 |
| `snapshot_not_found` | No snapshot matches the reference | 404 |
| `drive_not_found` | VM has no drive matching the reference | 404 |
| `network_not_found` | No network matches the reference | 404 |
| `netif_not_found` | VM has no network interface with that id | 404 |
| `ssh_key_not_found` | No SSH key matches the reference | 404 |
| `shared_dir_not_found` | VM has no shared directory with that reference | 404 |
| `template_not_found` | No template matches the reference | 404 |
| `task_not_found` | No task with the given id | 404 |
| `node_not_found` | No node matches the reference | 404 |
| `disk_in_use` | Disk is still attached to running VMs | 409 |
| `disk_has_overlays` | Disk is the backing image of overlays | 409 |
| `vm_must_be_stopped` | Operation requires the VM to be stopped | 409 |
| `vm_not_running` | VM is not running | 409 |
| `vm_headless` | VM has no SPICE display | 409 |
| `network_in_use` | Network is referenced by VMs/interfaces | 409 |
| `network_already_running` | Network is already running | 409 |
| `network_not_running` | Network must be running for this operation | 409 |
| `ssh_key_in_use` | SSH key is attached to running VMs | 409 |
| `node_in_use` | Node is still referenced by VMs/networks/disks | 409 |
| `invalid_transition` | FSM rejected the state transition | 409 |
| `format_not_supported` | Disk format doesn't support the operation | 400 |
| `guest_agent_not_enabled` | QEMU guest agent not enabled | 503 |
| `guest_agent_error` | Guest agent communication failed | 503 |
| `ambiguous_ref` | Name matched multiple entities across nodes | 400 |
| `balloon_device_not_enabled` | VM has no balloon device | 409 |
| `balloon_driver_not_ready` | Guest balloon driver is not ready | 409 |
| `invalid_balloon_target` | Balloon target is outside the live RAM bounds | 400 |
| `balloon_error` | Node or QMP balloon operation failed | 503 |
| `internal_error` | Generic daemon error | 500 |
| `protocol_error` | Malformed request or unknown enum | 400 |

#### Client Handling

**Haskell (`crv` CLI)**:
- Structured output (JSON/YAML): Includes `code` field in `rpc_error` objects
- Text output: Prints `Error [code]: message` format

**Python (`corvus_client`)**:
- Translates wire codes to typed exception classes via `_CODE_MAP` dict
- Falls back to `ServerError` for unknown codes or unstructured messages
- Preserves `details` field with original daemon description

**Web Gateway (`corvus_web`)**:
- Extracts code from exception's `details` field
- Includes `code` in JSON error responses
- Maps codes to HTTP status codes (see table above)

#### Client error handling

Use the typed Python exceptions or the structured CLI `code` field instead of
matching human-readable message text. Corvus is early beta; upgrade the daemon,
agents, CLI, and Python clients together when the protocol changes.

**If you use the Haskell CLI (`crv`):**

Structured output now includes error codes:

```bash
# JSON output
$ crv -o json vm show nonexistent
{"status":"error","error":"rpc_error","code":"vm_not_found","message":"VM not found"}

# YAML output
$ crv -o yaml vm show nonexistent
status: error
error: rpc_error
code: vm_not_found
message: VM not found

# Text output
$ crv vm show nonexistent
Error [vm_not_found]: VM not found
```

The text format change (`Error [code]: message` instead of `Error: <full exception>`)
makes errors more machine-readable for scripting.

## Python client

Corvus ships a Python package at [`python/corvus_client/`](../python/corvus_client/)
that wraps the schema via [pycapnp](https://capnproto.github.io/pycapnp/).
For most Python use cases, that package is what you want — see
[`python/README.md`](../python/README.md) for the full reference.

Quick sync example:

```python
# pip install -e .
from corvus_client import Client

with Client(unix_socket="/run/user/1000/corvus/corvus.sock") as c:
    info = c.status()
    print(f"Corvus {info.version}, up {info.uptime_seconds}s")
    for vm in c.vms.list():
        print(f"  [{vm.id}] {vm.name} -- {vm.status}")
```

Async equivalent:

```python
import asyncio, capnp
from corvus_client import AsyncClient

async def main():
    async with capnp.kj_loop():
        async with AsyncClient(unix_socket="/run/user/1000/corvus/corvus.sock") as c:
            info = await c.status()
            print(f"Corvus {info.version}, up {info.uptime_seconds}s")
            for vm in await c.vms.list():
                print(f"  [{vm.id}] {vm.name} -- {vm.status}")

asyncio.run(main())
```

### Raw pycapnp (other languages / advanced cases)

The schema can also be driven directly from any pycapnp client without
the helper package. pycapnp 2.x is async-first; under
`capnp.kj_loop()`, every cap method returns an awaitable promise.

```python
# pip install pycapnp
import asyncio
import capnp

SCHEMA = "/path/to/corvus/schema"
common  = capnp.load(f"{SCHEMA}/common.capnp")
streams = capnp.load(f"{SCHEMA}/streams.capnp", imports=[SCHEMA])
vm      = capnp.load(f"{SCHEMA}/vm.capnp",      imports=[SCHEMA])
corvus  = capnp.load(f"{SCHEMA}/corvus.capnp",  imports=[SCHEMA])

async def main():
    async with capnp.kj_loop():
        stream = await capnp.AsyncIoStream.create_unix_connection(
            "/run/user/1000/corvus/corvus.sock"
        )
        client = capnp.TwoPartyClient(stream)
        daemon = client.bootstrap().cast_as(corvus.Daemon)

        info = (await daemon.status()).info
        print(f"Corvus {info.version}, up {info.uptimeSeconds}s")

        mgr = (await daemon.vms()).mgr
        vms = (await mgr.list()).vms
        for v in vms:
            print(f"  [{v.id}] {v.name} -- {v.status}")

        if vms:
            ref = common.EntityRef.new_message()
            ref.id = vms[0].id
            h = (await mgr.get(ref=ref)).vm
            await h.start(wait=True)
            print(f"started {vms[0].name}")

asyncio.run(main())
```

### Build streaming (raw pycapnp)

```python
class BuildEventSinkImpl(streams.BuildEventSink.Server):
    def __init__(self):
        self.finished = asyncio.Event()

    async def push(self, event, _context):
        which = event.which()
        if which == "logLine":
            print(event.logLine)
        elif which == "stepStart":
            s = event.stepStart
            print(f"[step {s.stepIndex} {s.name}] {s.command}")
        elif which == "buildEnd":
            be = event.buildEnd
            print("ok" if be.success else f"FAIL: {be.errorMessage}")

    async def end(self, _context):
        self.finished.set()

sink = BuildEventSinkImpl()
yaml_text = open("pipeline.yml").read()
resp = await daemon.build(yaml=yaml_text, sink=sink)
print(f"Build started; task id {resp.taskId}")
# The daemon calls sink.push(...) repeatedly, then sink.end().
await sink.finished.wait()
```

The `corvus_client` package handles this for you: see
`AsyncClient.build_stream(yaml_path)` and the YAML preprocessing
helper that inlines `shell.script` / `file.from` / `floppy.from`
references before sending.

### Guest-agent subscription (raw pycapnp)

```python
class GAStatusSinkImpl(streams.GuestAgentStatusSink.Server):
    async def push(self, status, _context):
        print(f"vm {status.vmId}: state={status.state}, "
              f"last_hc_nanos={status.lastHealthcheck}")

mgr = (await daemon.vms()).mgr
ref = common.EntityRef.new_message(); ref.name = "web-1"
vm_cap = (await mgr.get(ref=ref)).vm
handle = (await vm_cap.subscribeGuestAgent(sink=GAStatusSinkImpl())).handle
# Keep `handle` alive for as long as you want to receive events;
# dropping it (or closing the connection) unsubscribes.
```

## Regenerating bindings

The Haskell side is regenerated with `make capnp`, which runs
`stack exec capnp compile -ohaskell …` against the whole
`schema/` directory and drops the modules into `src-generated/`.
`python/corvus_client/schema/` is a symlink to the root `schema/` directory;
the Python package includes those schemas when built. Add any new Haskell
module to `package.yaml`'s exposed list before shipping.

For Python bindings, `pycapnp` reads the `.capnp` files at runtime
(`capnp.load`), so no codegen step is required.

## Size quantities (protocol 3)

RPC protocol 3 represents every capacity in bytes. RAM and disk capacities use
signed 64-bit integers; existing unsigned byte counters retain their range.
Fields are named `ram`, `size`, `ramTotal`, `ramFree`, and `totalSize` rather
than including MiB units. JSON and Python API values are integer byte counts.
Upgrade the daemon, node agents, CLI and Python clients together.

Human size input in CLI, build YAML, apply YAML and template YAML requires a
positive integer followed by B, K, M, G or T (case insensitive). Each unit is
1024 times the previous one. RAM must be a whole multiple of 1M. YAML output uses the largest exact suffix: `1G`, `1536M`, or `1537B`;
JSON output always contains numeric bytes. Text output preserves exact suffixes
when the numeric part has at most four digits. Longer values use the largest
K/M/G/T binary unit rounded to four significant digits, prefixed with `~`, with
trailing decimal zeros removed (for example, `16654K` becomes `~16.26M`).
Halfway values round upward. T remains the largest suffix; values beyond that
range may require more than four integer positions. Configuration exports and
editable YAML retain exact sizes. Zero is displayed as `0B`, and unknown values
retain their null/absent semantics. No legacy size keys or unsuffixed input
are accepted.

Database migration 9 renames the MiB columns and converts their values to bytes.
It preserves null and zero values and refuses conversions that overflow Int64.
Previously truncated disk metadata is not rescanned automatically. Run
`crv disk refresh <disk>` to inspect and restore an image's exact byte size.

### Explicit SSH key injection

`Vm.injectSshKeys(username :Text, reset :Bool = false) -> ()` runs the tracked
VM `inject-ssh-keys` Action. It snapshots assigned public keys, requires a running
VM with guest-agent support and at least one assigned key, and routes to
`Nodeagent.Session.vmGuestSshAddAuthorizedKeys(vmId, username, keys, reset)`.
The nodeagent invokes native QGA once with a bounded exchange. `reset` replaces
all authorized keys for the existing account; the default appends. Cloud-init
configuration does not govern this operation. VM and guest-agent errors retain
their existing wire codes; invalid usernames and empty assignments use
`internal_error`.

Protocol version 13 adds `GuestAgentState` to VM list and detail responses
and replaces the guest-agent stream’s reachability flag with that enum.
The nodeagent reports connection contention separately from other deferred
probes. Deploy clients, the daemon, and the nodeagent with matching schemas.

Protocol version 12 adds the administrative `offline` state and replaces
`Node.drain()` and the administrative-state fields in `Node.edit` with
`Node.setState(hasState, state)`. Callers must set `hasState` explicitly.
`NodeAdminState` and `NodeEditParams` use consecutive ordinals after the
removals. Deploy clients and the daemon with matching schemas.

Protocol version 8 adds read-only `Node.ping() -> (reachable, message)`. It probes
the daemon supervisor's existing nodeagent session with a two-second deadline;
it does not dial a new connection or create tasks or resources.

The version also adds internal `VmStatusEntry` fields for deferred QGA health
observations and network-interface validity. A busy QGA connection retains its
last runtime-scoped observation without refreshing the healthcheck or promoting
VM startup. Invalid network observations do not clear previously observed IPs.
Daemon and nodeagent must use matching protocol versions.

Protocol version 9 makes nodeagent `diskInspect` return a `DiskInspectResult`
union: `present` carries image information, `missing` denotes ENOENT, and
`failed` carries an inspection error. Imports only download on `missing`;
permission, corrupt-image, and transport failures abort the import.

Protocol version 10 replaces the internal download-only observer with
`DiskProgressSink` (`phase`, `completed`, `total`) and adds it to
`diskImportFromPeer`. Daemon and nodeagent must be upgraded together.

## Nodeagent protocol 11: emergency reset scopes

Protocol 11 adds `Session.vmOperation`, which returns a session scoped to VM
identities and their existing `lifecycleRevision`/`runtimeGeneration`, and
`Session.vmDrainStatus`, which requires an exact reset revision tombstone and
no pending starts, live runtime, or registered workers. Scoped session requests
register before asynchronous dispatch and keep authorization on exported disk
transfer capabilities. A reset interrupts ordinary workers but retains their
registrations until finalization. There is no additional VM operation epoch.
The daemon and nodeagent must be upgraded together.
