# VM Management

## Commands

```bash
crv vm list                       # List all VMs
crv vm show <vm>                  # Show VM details (drives, network, sockets)
crv vm create <name> [--cpus COUNT] [--ram SIZE] # Create a VM
crv vm edit <vm>                  # Edit VM settings
crv vm delete <vm> [--force]      # Delete a VM
crv vm start <vm>                 # Start a stopped/paused VM
crv vm stop <vm>                  # Graceful shutdown
crv vm balloon <vm> <size>        # Set guest RAM target (e.g. 768M)
crv vm pause <vm>                 # Pause execution (in-RAM, not persistent)
crv vm save <vm>                  # Save running/paused state to disk and stop QEMU
crv vm reset <vm>                 # Force stop (SIGKILL); drops saved-state file
crv vm view <vm>                  # Open SPICE viewer or serial console
crv vm monitor <vm>               # Connect to HMP monitor
```

`<vm>` accepts a name or numeric ID.

## Creating a VM

```bash
crv vm create my-vm --cpus 2 --ram 2G                    # 2 CPUs, 2 GB RAM
crv vm create my-vm --cpus 4 --ram 4G --headless         # Serial console only
crv vm create my-vm --cpus 2 --ram 2G --cloud-init       # Enable cloud-init
crv vm create my-vm --cpus 2 --ram 2G --guest-agent      # Enable guest agent
crv vm create my-vm --cpus 2 --ram 2G --tpm              # Attach an emulated TPM 2.0 CRB device
crv vm create my-vm --cpus 2 --ram 2G --autostart        # Auto-start on daemon startup
crv vm create my-vm --cpus 2 --ram 2G -d "Web server"    # With description
crv vm create my-vm --cpus 2 --ram 2G --node alpha       # Pin to a specific node
crv vm create my-vm --cpus 2 --ram 2G --cpu-model qemu64 # Migratable CPU model (see below)
crv vm create my-vm --graphics-adapter qxl-vga              # QXL display adapter
crv vm create my-vm --no-vsock --no-balloon --no-rng         # Omit optional VirtIO devices
```

When omitted, `--cpus` defaults to `1` and `--ram` defaults to `1G`.

`--graphics-adapter` defaults to `virtio-vga`. Supported values are
`virtio-vga`, `qxl-vga`, `vga`, `virtio-gpu-pci`, `virtio-vga-gl`, and
`virtio-gpu-gl-pci`. The two `-gl` models require host EGL support. A headless
VM retains the selection, but does not create a graphics device.

### `--cpu-model` and cross-host migration

`--cpu-model` (default `host`) selects the QEMU `-cpu` model. The
default `host` passes through every feature of the underlying CPU —
fastest, but the saved-state stream encodes feature bits that the
destination CPU may not have, and `crv vm migrate` to a different
host will fail at the `KVM_SET_SREGS` restore step with `Invalid
argument`.

For VMs that may need to migrate across non-identical hosts, pick a
stable model:

- `qemu64` — lowest common denominator, works on every x86-64 host
- `Nehalem`, `Westmere-v3`, `Skylake-Client-v1`, … — named models
  that expose progressively newer feature sets, picked to be the
  intersection of CPUs in your fleet

The field is editable on a stopped VM:

```bash
crv vm edit my-vm --cpu-model qemu64
```

Takes effect on next start (the agent reads the field only when
spawning QEMU).

`--node` (alias `-n`) is optional. When omitted the daemon's
scheduler picks a node — filtered to `admin_state = online`,
scored by free RAM + free disk minus a small load penalty, and
broken on ties by node name. On a single-node install the
scheduler always picks the one node, so single-host operators
never need to think about it. See [multi-node.md](multi-node.md)
for the full algorithm and the same-node invariants this
imposes downstream (disk attach + managed-NIC binding).

A newly created VM has no disks or network interfaces. Corvus launches QEMU
with no NIC when the VM has no configured interfaces. Attach disks with
`crv disk attach` and, if the guest needs networking, add an interface before
boot. For example, `crv net-if add my-vm --type user` enables SLIRP networking.

### TPM 2.0

`--tpm` attaches a QEMU `tpm-crb` device backed by a foreground `swtpm`
process supervised by the nodeagent. The host must have `swtpm` on `PATH`.
TPM state persists at `<basePath>/<vmName>/tpm2/`, so keys and measurements
survive ordinary stops, starts, saves, and host reboots.

TPM can only be changed while the VM is stopped. Disabling it permanently
deletes that state before the flag is changed; if cleanup fails, TPM remains
enabled. Deleting a TPM-enabled VM has the same strict cleanup behavior.
Cross-node migration transfers the quiescent TPM state directly between
nodeagents, preserving TPM identity, keys, and measurements. Both source and
destination hosts need `tar` and `swtpm` on `PATH`; migration fails without
changing placement if the state cannot be copied or the source state cannot be
removed. Secure Boot is independent of TPM and is not enabled by this flag.

## Editing a VM

The VM must be stopped to edit.

```bash
crv vm edit my-vm --cpus 4                    # Change CPU count
crv vm edit my-vm --ram 8192M                  # Change RAM
crv vm edit my-vm --cpu-model qemu64          # Change QEMU CPU model (see Creating a VM)
crv vm edit my-vm --cloud-init true           # Enable cloud-init
crv vm edit my-vm --guest-agent true          # Enable guest agent
crv vm edit my-vm --tpm true                  # Enable TPM 2.0
crv vm edit my-vm --tpm false                 # Disable TPM and erase persistent state
crv vm edit my-vm --headless true             # Switch to serial console
crv vm edit my-vm --graphics-adapter qxl-vga   # Change display adapter
crv vm edit my-vm --autostart true            # Enable autostart
crv vm edit my-vm --vsock false --balloon false --rng false  # Remove devices on next boot
crv vm edit my-vm --description "New desc"    # Update description
```

Changing the graphics adapter or optional VirtIO devices requires the VM to be
stopped. The change is rejected while an attached disk has a snapshot containing
VM memory state; remove that snapshot first. A saved RAM image retains its
original device layout, so resume it before changing devices.

## Starting and Stopping

```bash
crv vm start my-vm          # Start (async by default)
crv vm start my-vm --wait   # Wait until running
crv vm stop my-vm           # Graceful shutdown via QMP
crv vm stop my-vm --wait    # Wait until stopped
crv vm pause my-vm          # Suspend execution
crv vm start my-vm          # Resume paused VM
crv vm reset my-vm          # Force stop (any state -> stopped)
```

### State Machine

VMs follow a strict state machine:

| Current State | Start | Stop | Pause | Save | Reset |
|---------------|-------|------|-------|------|-------|
| **stopped** | running/starting | error | error | error | stopped |
| **starting** | error | stopping | error | error | stopped |
| **running** | error | stopping | paused | saving | stopped |
| **stopping** | error | error | error | error | stopped |
| **paused** | running | error | error | saving | stopped |
| **saved** | loading (resume) | error | error | error | stopped (drops state file) |
| **error** | error | error | error | error | stopped |
| **saving** | error (in-flight) | error | error | error | stopped (cancel) |
| **loading** | error (in-flight) | error | error | error | stopped (cancel) |
| **migrating** | error (in-flight) | error | error | error | stopped (cancel) |

VMs with `guestAgent: true` transition through a `starting` state and become `running` once the first guest agent health check succeeds. VMs without the guest agent go directly to `running`.

For the internal meaning of these states, daemon/nodeagent ownership, and the
start/reset race fence, see [VM Lifecycle and the Start/Reset Fence](vm-lifecycle.md).

The three transient states — **`saving`**, **`loading`**, **`migrating`** — are write-locks owned by the daemon's background workers. While a VM is in one of these states:

* Operator actions other than `reset` are rejected with a message naming the in-flight operation. This is what protects `vm start` on a half-saved VM (the bug that motivated the transient states).
* Serial console / SPICE / monitor sessions cannot be opened against the VM — QEMU is either mid-save (will exit shortly), still loading the migration stream, or owned by the migration orchestrator on another node.
* The state automatically transitions on completion: `saving → saved` (or `error`), `loading → running` (or `error`), `migrating → saved` (or rolled back to `saved` / `stopped` on failure).

`reset` is accepted from every state and acts as a forced-termination barrier.
It advances the VM's lifecycle fence, kills QEMU and its helpers if present,
and records `stopped` only after the nodeagent confirms termination. If the
nodeagent is unavailable, the VM remains `stopping` rather than falsely
claiming that it is stopped. From transient states, reset force-stops the
runtime; durable cancellation and recovery of the surrounding composite
operation are outside the start/reset fence. From `saved`, reset additionally
unlinks the state file.

### Save / Resume

`crv vm save` writes the VM's RAM image to disk via QEMU's external
migration piped through `zstd` (`migrate "exec:zstd -T0 > …"`), then
terminates QEMU. Disks are unchanged. `crv vm start` on a `saved` VM
spawns a fresh QEMU with `-incoming "exec:zstdcat …"`, waits for the
restore to finish, and resumes execution — same command as a cold
boot.

Save and resume are surfaced as **transient states** in the FSM so
concurrent operations cannot race a half-completed snapshot:

* `vm save` flips the row to **`saving`** and forks the QMP migrate
  in the background. Pass `--wait` to block until the row reaches
  `saved` (or `error`); without it the RPC returns immediately and
  operators can watch the transition via `crv vm show`. Any
  concurrent `vm start` against a row in `saving` is rejected.
* `vm start` on a `saved` VM flips the row to **`loading`** and
  spawns QEMU with `-incoming`. The status transitions to `running`
  once the agent reports QMP `cont` succeeded.

The state file lives at `<basePath>/<vmName>/state.qemu.zst` on the
node that was hosting the VM (zstd-compressed; multi-threaded compress
and decompress via `zstd -T0`). To discard a save without resuming,
use `crv vm reset` — `crv vm stop` refuses on a saved VM and points
operators at `start` (resume) or `reset` (discard).

**Node dependency**: the `zstd` binary (zstandard) must be on the
node's `PATH` — the agent shells out to it via QEMU's `exec:` URI.
Present by default on every major distro (`apk add zstd`,
`apt install zstd`, `emerge app-arch/zstd`). If missing, `vm save`
fails with a QMP error and the VM stays in its pre-save state.

Autostart picks up saved VMs the same way it picks up stopped ones:
on daemon restart, any VM with `autostart=true` and `status in
{stopped, saved}` is started — saved ones via the resume path.

Cross-host migration carries the saved state with it. While the
transfer is in flight the row is in the **`migrating`** transient
state — see the FSM table above. `crv vm migrate` accepts saved VMs
directly: the state file streams to the destination alongside the
disks, and the row lands on the destination with `status=saved` —
operator runs `vm start` on the destination to resume execution
from where the source left off.

Running and paused VMs are auto-saved before migration: `vm migrate`
on a running VM records a child `vm/save` task in `crv task list --all`,
then proceeds with the now-saved VM. After the transfer commits, the
orchestrator **auto-starts** the VM on the destination as a follow-up
child task so the operator-observable state matches what they had
pre-migrate — the row transitions
`running → saving → saved → migrating → saved → loading → running`
end-to-end. Saved and stopped source VMs are left in `saved` /
`stopped` on the destination (no auto-restore). If the auto-save
fails (e.g. node disconnected mid-flight), the migrate task surfaces
the error and the VM stays where it was. If the post-migrate
auto-start fails (network down on dest, image missing), the migration
itself is still considered successful — the VM is recoverable
manually with `crv vm start` on the destination.

The destination must run a compatible QEMU version with a compatible
CPU model: the saved RAM image is bound to the source's `-machine` /
`-cpu` settings. The defaults (`q35` + `-cpu host`) make heterogeneous
host-CPU clusters the practical risk. If your cluster mixes CPU
generations, stop the VM cleanly before `vm migrate` so QEMU cold-boots
on the destination instead of trying to resume incompatible state.

## Adjusting the memory balloon

```bash
crv vm balloon my-vm 768M
crv vm balloon my-vm 1G
```

The size is the absolute guest RAM target. Lower targets inflate the VirtIO
balloon to reclaim guest memory; higher targets deflate it. CLI sizes require
an integer and a case-insensitive `B`, `K`, `M`, `G`, or `T` suffix, using
powers of 1024 (`1K` is 1024 bytes).

The VM must be running with its balloon device enabled and a ready guest
VirtIO balloon driver. Missing devices return `balloon_device_not_enabled`; inactive drivers return
`balloon_driver_not_ready`. Invalid targets return `invalid_balloon_target`,
and node/QMP failures return `balloon_error`.
Driver readiness is checked through QEMU’s `x-query-virtio-status` command
(available since QEMU 7.2). The target must be
positive and no greater than the VM's live RAM ceiling. Acceptance does not
mean the guest has reached the target; the guest balloon driver responds
asynchronously. Check `vm show` statistics for `balloon_actual_bytes`.
This runtime adjustment does not change configured RAM or scheduler reservations.

Python clients accept bytes only:

```python
vm.set_balloon(target_bytes=768 * 1024**2)
# Async client:
await vm.set_balloon(target_bytes=1024 * 1024**2)
```

## Inspecting Resource Usage

```bash
crv vm show my-vm
```

When the VM is `running`, `vm show` adds a **Resource Usage** section
populated from the agent's `StatusPoller` (10-second cadence). The
sample is the latest one the daemon's in-memory ring received from
the agent — cached server-side, so the call is a quick cap-method
round-trip, not a per-call sample.

```
Resource Usage (sampled 4s ago, 10.0s interval):
  CPU                   142.7 s total
  RAM (host RSS)        3.8 GiB
  RAM (balloon)         3.0 GiB / 4.0 GiB
  Disk I/O
                  drive0: 48.2 GiB read / 12.1 GiB written (1240315 / 332108 ops)
  Net I/O
                  vmtap0: 31.7 GiB rx / 4.2 GiB tx
```

What each row reports:

- **CPU** — cumulative user + system seconds across all vCPU threads
  (host-thread accounting via `/proc/<qemu-pid>/stat`).
- **RAM (host RSS)** — what the host pays for the QEMU process via
  `/proc/<qemu-pid>/status:VmRSS`.
- **RAM (balloon)** — `query-balloon` actual + the VM's configured
  ceiling. Suppressed when the VM has no `virtio-balloon` device.
- **Disk I/O** — per-drive cumulative bytes and operations from
  QMP `query-blockstats`.
- **Net I/O** — per-TAP cumulative bytes from
  `/sys/class/net/<tap>/statistics/{rx,tx}_bytes`.

Counters are cumulative since QEMU launch. Rates and per-second
throughput aren't shown here (a single one-shot `show` doesn't have
a prior sample to subtract from); for live rates, use the WebUI's
Resource Usage panel (sparklines + 10-minute window) or Prometheus
via corvus-web's `/metrics` endpoint — see [observability.md](observability.md).

The Resource Usage block is omitted for `stopped`, `paused`, or
otherwise-not-running VMs, and for VMs the daemon hasn't yet
received a sample for (e.g. just-started VMs in the first 10s).

## Deleting a VM

```bash
crv vm delete my-vm              # Delete VM record + reap attached ephemeral disks
crv vm delete my-vm --keep-disks # Delete VM record only; leave every disk in place
crv vm delete my-vm --force      # Hard-reset, then delete
```

The VM must be stopped before deletion. If it is running or in a transition,
the command reports `vm_must_be_stopped` and leaves it untouched. Pass
`--force` to hard-reset the VM first; this discards unsaved guest state and
deletion proceeds only after the nodeagent confirms it stopped. By default, `vm delete` also
removes every **ephemeral** disk attached to the VM — that's cloud-init
ISOs, disks created during template instantiation (clone / overlay /
create strategies), and anything else created with `ephemeral=true`.
Non-ephemeral disks are never auto-deleted, even if exclusively attached;
remove them with `crv disk delete`.

Pass `--keep-disks` when debugging an instance's state and you need the
ISO or overlay to outlive the VM record. See
[disk-management.md](disk-management.md) for the `ephemeral` flag.

After VM deletion finishes, Corvus also checks the usual VM directory
(`~/VMs/<vm_name>` by default) and removes it if empty. This check is independent
of disk-parent cleanup, so it also covers VMs with disks stored elsewhere and
directories emptied by saved-memory or TPM-state removal. Remaining files or
subdirectories keep the directory in place, including disks retained with
`--keep-disks`. Cleanup is non-recursive; failures are logged without failing
the completed VM deletion.

## Display and Console

### SPICE (graphical VMs)

```bash
crv vm view my-vm                         # Prefer virt-viewer; use Remmina if only it is installed
crv vm view my-vm --viewer virt-viewer     # Require virt-viewer
crv vm view my-vm --share-folder ~/Public  # Share a client-local folder
crv vm view my-vm --viewer remmina -- --enable-fullscreen --kiosk
crv vm view my-vm --viewer virt-viewer -- --full-screen --kiosk
```

Non-headless VMs expose SPICE over **TCP with ticketed password authentication**, so `crv vm view` works from another host. Each invocation asks the daemon for a fresh password, which is installed via QMP `set_password` and expires after 120 seconds; unused grants disappear on their own. The client writes a private mode-600 temporary connection file (`.remmina` or `.vv`) and removes it when the viewer exits. Remmina receives an encrypted password generated through its encryption helper; plaintext passwords never appear on the command line.

The daemon allocates a per-node TCP port in the range `5900-5999` (configurable via `qcSpicePortMin` / `qcSpicePortMax`). The bind address defaults to the daemon's RPC listen host: Unix-socket daemons keep SPICE on `127.0.0.1`, TCP daemons expose it on the same interface as RPC. Use `--spice-bind ADDR` to decouple the two.

Install Remmina with its SPICE plugin and encryption support, or `remote-viewer` from the virt-viewer package, on the client host. With no `--viewer` flag, Corvus uses virt-viewer when installed and otherwise Remmina. `--viewer remmina` and `--viewer virt-viewer` require the named viewer and fail if it is absent. Launch failures do not switch viewers. On Gentoo, the live Corvus ebuild accepts either `remmina[crypt,spice]` or `virt-viewer[spice]` for CLI installations.

Pass native viewer arguments after `--`. Corvus forwards each argument literally, in order, to the graphical viewer; quote values containing spaces, for example `-- --title "My VM"` with virt-viewer. These arguments apply only to this invocation. Flags differ between viewers, so pair viewer-specific arguments with `--viewer`. The viewer handles unsupported or conflicting options. Extra arguments are ignored for headless serial sessions and JSON/YAML output.

The desktop application's **View** button continues to use virt-viewer.

Graphical VMs also support sharing a folder from the viewer's machine through SPICE WebDAV. `--share-folder PATH` selects an existing client-local directory. Remmina enables read/write sharing automatically; virt-viewer preselects the directory and requires enabling **Share folder** in **File → Preferences**. Without this option, Corvus configures no folder. The guest needs `spice-webdavd`. See [SPICE folder sharing](shared-directories.md#spice-folder-sharing) for Linux and Windows setup and upgrade requirements. The browser console does not support this feature.

For machine-readable output, `crv --output json vm view my-vm` emits the grant as JSON (`host`, `port`, `password`, `ttl_seconds`) and exits without launching a viewer. Viewer and folder options are ignored for JSON/YAML grant output and for headless VMs, which continue to use the serial console.

### Serial Console (headless VMs)

```bash
crv vm view my-vm     # Connects to serial console for headless VMs
```

The nodeagent maintains a 1 MiB ring buffer per headless VM. Reconnecting replays recent output (boot messages, login prompts) instead of showing a blank screen.

The serial console uses raw terminal mode with an escape prefix:

| Sequence | Action |
|----------|--------|
| `Ctrl+]` `q` | Quit the console session |
| `Ctrl+]` `d` | Send Ctrl+Alt+Del to the VM |
| `Ctrl+]` `f` | Flush (clear) the ring buffer |
| `Ctrl+]` `Ctrl+]` | Send a literal `Ctrl+]` to the VM |
| `Ctrl+]` `?` | Show help |

The buffer persists across guest reboots (the QEMU process stays alive) and is cleaned up when the VM stops.

**Guest setup**: the guest OS must output to the serial port. For Linux, add `console=ttyS0,115200n8` to the kernel command line and enable a serial getty (e.g., `systemctl enable serial-getty@ttyS0`). UEFI firmware menus also work over serial when no VGA device is present.

### SSH over vsock

Vsock is enabled by default. A VM with vsock enabled launches with a `vhost-vsock-pci` device and a unique AF_VSOCK CID. `crv vm show` prints the CID and a ready-to-paste invocation. Disabling vsock clears the CID and omits the device on the next start:

```
$ crv vm show my-vm
...
Vsock CID:      1042
SSH (vsock):    ssh <user>@vsock%1042
```

The CID is allocated at VM-create time from the range `qcVsockCidMin..qcVsockCidMax` (default `1000..1_000_000`) and is retained across daemon restarts. Before each launch Corvus revalidates
it against the node's kernel and may reallocate it if occupied; migration
clears it for allocation on the destination.

**Host requirements**

OpenSSH does not speak AF_VSOCK natively in the client; the connection always traverses a `ProxyCommand` helper. Two options:

1. **`systemd-ssh-proxy(1)`** — bundled with systemd v256+ at `/usr/lib/systemd/systemd-ssh-proxy`. Recommended.

   On distros that ship the matching systemd-ssh package, no setup is needed: a system-wide `ssh_config` drop-in (`/etc/ssh/ssh_config.d/20-systemd-ssh-proxy.conf`) registers the `vsock/*` and `vsock%*` host patterns globally, so

   ```
   ssh user@vsock%1042
   ```

   just works. The `vsock%CID` form is the modern syntax (recent OpenSSH + systemd-ssh-proxy v257+); the older `vsock/CID` form reads as a path component to some tooling, so the percent form is preferred.

   If your distro doesn't ship the drop-in, add the same lines to `~/.ssh/config`:

   ```
   Host vsock%*
       ProxyCommand /usr/lib/systemd/systemd-ssh-proxy %h %p
       ProxyUseFdpass yes
       CheckHostIP no
   ```

2. **`socat`** — works on any host. No `ssh_config` change needed; just pass the proxy inline:

   ```
   ssh -o ProxyCommand="socat - VSOCK-CONNECT:1042:22" user@vsock
   ```

**Guest requirements**

The guest must terminate AF_VSOCK on port 22. Either:

- **systemd v256+ guest with `openssh-server`** — sshd is socket-activated on AF_VSOCK automatically, no extra config.
- **Older / non-systemd guest** — run a small relay (e.g., `socat VSOCK-LISTEN:22,fork,reuseaddr TCP:127.0.0.1:22`) as a service. The Corvus Gentoo test image (built by [yaml/gentoo/corvus-test-vm/corvus-test-vm.yml](../yaml/gentoo/corvus-test-vm/corvus-test-vm.yml)) sets this up via an OpenRC unit `vsock-sshd`.

The host kernel autoloads `vhost_vsock` when the device is added; no manual modprobe is required.

### HMP Monitor

```bash
crv vm monitor my-vm   # Connect to QEMU Human Monitor Protocol
```

Works for every running VM (headless or graphical) and over any RPC transport — the daemon holds the HMP chardev and relays bytes to the client through the RPC socket, the same way the headless serial console does.

Escape prefix:

| Sequence | Action |
|----------|--------|
| `Ctrl+]` `q` | Quit the monitor session |
| `Ctrl+]` `f` | Flush the HMP scrollback ring buffer |
| `Ctrl+]` `Ctrl+]` | Send a literal `Ctrl+]` |
| `Ctrl+]` `?` | Show help |

The nodeagent keeps a 64 KiB ring buffer per running VM so that reconnecting clients see the last prompt/response pair.

## Output Formats

```bash
crv vm list -o json     # JSON output
crv vm list -o yaml     # YAML output
crv vm show my-vm -o json
```

All commands support `--output json` and `--output yaml` for machine-readable output.

## Startup readiness

VMs store a `startupTimeoutSec` budget in the database. New and upgraded VMs
and templates default to **120 seconds**. The budget waits for the first
response from an enabled guest agent after QEMU starts; it does not wait for
all cloud-init commands to finish. VMs without a guest agent skip the check.

```bash
crv vm create slow-bootstrap --guest-agent --startup-timeout-sec 1200
crv vm edit slow-bootstrap --startup-timeout-sec 600
```

Changes take effect on the next start, recovery, or snapshot restore. The same
setting is available in apply/template YAML as `startupTimeoutSec` and in both
Python clients as `startup_timeout_sec`. List/show responses expose
`startup_timeout_sec`.

The daemon waits for the startup result for the configured budget plus 30
seconds for status delivery. Starts from saved state also include the 300-second
restore allowance.

A readiness timeout marks the VM `error` and keeps QEMU alive for diagnosis.
`crv vm view <vm>` can open the serial console or SPICE viewer while that
process is alive, including when the VM is in `error`. Reset the VM before
starting it again. Viewing an errored VM whose QEMU process exited is rejected.

## Screenshots

Capture a graphical VM's primary display as PNG:

```sh
crv vm screenshot my-vm
crv vm screenshot my-vm --path ./screen.png
```

The file is saved on the machine running `crv`, including when the VM runs
on a remote node. Without `--path`, Corvus uses `xdg-user-dir PICTURES`,
falling back to `~/Pictures`, and creates the directory if needed. The default
filename combines the sanitized VM reference, UTC timestamp, and random suffix.
An explicit path is an exact filename; its parent directory must exist.
Existing files and symlinks are never overwritten. Failed transfers remove
partial files. Output includes the saved path and byte count.

The VM must have a live QEMU process and a graphical display. Paused VMs can
be captured; stopped, saved, and headless VMs cannot. Capture requires QEMU
7.1 or newer built with PNG screenshot support. Screenshots do not require a
guest agent and do not create tasks.

Python clients expose `vm.screenshot_to_file(local_path)`, returning the number
of bytes saved; the async client exposes the same method as a coroutine.
