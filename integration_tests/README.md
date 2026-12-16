# Corvus integration tests

End-to-end test suite for Corvus. The suite runs a freshly built Corvus
inside nested VMs created by an already-running outer Corvus install, then
drives that inner daemon through the same Python `corvus_client` path that
real clients use.

The outer daemon is not under test. It is the harness provider: it creates
test-node VMs, session networks, shared directories, and disposable overlays.
Outer and inner versions do not need to match.

## Architecture And Terminology

```
Host
  pytest / corvus_test_harness
    |
    | outer crv CLI
    v
Outer Corvus daemon
  creates corvus-it-session-* network
  creates corvus-it-<Class>-<runid>-<node> VMs
    |
    | managed NIC + VSOCK + virtiofs shared dirs
    v
Test node VM
  /opt/corvus/bin     <- host stack install bin dir, read-only
  /home/corvus/VMs/BaseImagesRO <- host ~/VMs/BaseImages, read-only
  /home/corvus/VMs/BaseImages   <- test-node storage, writable
  corvus.service      <- inner daemon
  corvus-nodeagent.service
  corvus-netd.service
  postgresql
    |
    | inner daemon creates these during tests
    v
Inner VMs / disks / networks
```

- **Host**: the developer machine running `make integration-tests`.
- **Outer daemon**: the installed Corvus daemon reachable by the host `crv`.
  It owns the real test-node VMs.
- **Test node**: an outer VM named
  `corvus-it-<TestClass>-<8-hex-run-id>-<short-name>`, usually `single`,
  `alpha`, `beta`, or `gamma`.
- **Inner daemon**: `/opt/corvus/bin/corvus` inside a test node. This binary
  is the host's current `stack build` output mounted with virtiofs.
- **Inner agents**: `corvus-nodeagent` and `corvus-netd` inside each test node.
- **Test VM** or **Inner VM**: a VM created by a test through the inner daemon.
- **Session network**: one outer managed network named `corvus-it-session-*`,
  shared by all test nodes in a pytest session.
- **Topology**: the class-scoped harness object that owns one or more test
  nodes, their certs, relays, clients, and teardown.

The common test bases are:

- `SingleNodeCase`: one full-stack node, exposed as `self.node` and
  `self.client`.
- `OneDaemonTwoNodesCase`: `alpha` runs the daemon and agents; `beta` runs only
  agents. Alpha's daemon registers and drives beta.
- `TwoDaemonsCase`: two independent full-stack nodes with separate CAs.
- `ThreeNodesCase`: three full-stack nodes for multi-node scenarios.

## Prerequisites

- Linux host with KVM and nested virtualization enabled:

  ```sh
  cat /sys/module/kvm_intel/parameters/nested   # or kvm_amd
  ```

  Expected output is `Y` or `1`.

- A reachable outer Corvus install. `make install` installs `crv` under
  `~/.local/bin`; `CORVUS_CRV=/path/to/crv` overrides the CLI used by the
  harness.
- `stack`, `ssh`, `socat`, `jq`, QEMU/KVM, and the normal Corvus runtime tools.
- A freshly built inner binary:

  ```sh
  stack build
  ```

  The harness checks `<stack local-install-root>/bin/corvus`. If that binary is
  older than Haskell source under `src/`, pytest prints a stale-binary warning.

## Required Images

Pytest does not build images. It checks that required images are already
registered with the outer daemon and fails fast with the relevant make target
when one is missing or depends on another image. This avoids xdist workers racing each other on a cold
image bake.

Prepare the required fixtures with:

```sh
make integration-tests-images
```

This standalone target checks the exact tags, builds or downloads missing
images, and rebuilds images with missing files or backing dependencies.
Healthy images are kept. The test suite never runs the preparation target.

The AlmaLinux installer test creates Kickstart media with `mkisofs` in a
temporary directory on the test host and uploads it to the test node. It installs
the real GNOME desktop and may take up to an hour; no prebuilt
`almalinux-10-desktop` image is needed.

Use `make image-list` to list fixture names. `make image-check IMAGE=<name>`
checks the declared outputs. `make image-rebuild IMAGE=<name>` publishes new
versions while retaining old ones; `make image-clean IMAGE=<name>` removes only
local intermediates. The [image guide](../doc/test-images.md) describes each recipe.

Images are registered with the outer daemon under `~/VMs/BaseImages`; generated
filenames include the image ID. The test node mounts that directory read-only
at `/home/corvus/VMs/BaseImagesRO`. Test-generated images are written to the
node's `/home/corvus/VMs/BaseImages`. Each test class declares its required tagged fixtures in `base_images`.
The default is `["corvus-test-vm:latest"]`. An override replaces that list.
The class fixture validates and registers each selected version once, under
the same name and tag. Missing files and overlays fail class setup. Multi-node
tests can place a registered version on an additional node by selector.

See the [per-test image inventory](disk-images.md) for selectors.


## Running Tests

From the repo root:

```sh
make integration-tests
```

The target builds the Haskell project, creates the shared root `.venv` with
system site packages if needed, installs the root package with the `harness`
and `desktop` extras, and runs pytest against `integration_tests/tests`.

Run a subset:

```sh
make integration-tests MATCH=TestCloudInit
make integration-tests MATCH=test_network_create_records_task
make integration-tests MATCH="lifecycle and not edit"
```

`MATCH` is passed to pytest as `-k`, so it is a substring/boolean expression.
For example, `MATCH=TestCloudInit` also matches `TestCloudInitCli`.

Control parallelism:

```sh
make integration-tests WORKERS=4
```

Without `MATCH`, the Makefile auto-selects the xdist worker count with
`integration_tests/scripts/detect_workers.py`: one worker per 2 logical CPUs
and one worker per 3 GiB of `MemAvailable`, taking the smaller budget.

Direct pytest runs are useful for debugging:

```sh
.venv/bin/pytest integration_tests/tests/test_vm_lifecycle.py -v
.venv/bin/pytest integration_tests/tests -v -k TestDisk -s
```

The repo pytest config uses `--dist=loadscope`. See [Writing tests](#writing-tests)
for class isolation, scheduling, and slow-test marking requirements.

## Writing tests

Use the topology base classes described above and keep shared state in their
class-scoped fixtures. See [conftest.py](conftest.py) for collection and scheduler
hooks and [the harness](corvus_test_harness/) for topology helpers.

### Scheduling and shared state

The custom xdist scheduler in [`conftest.py`](conftest.py)
(`_LoadScopeShutdownSingleton`) enforces two invariants every new test must
respect:

1. **Class atomicity.** Every test method in a class runs on the same worker. The
   class-scoped `topology` fixture in `IntegrationTestCase` boots one outer
   test-node VM per class and relies on this. Design tests so all state shared
   across methods of a class is held by the class fixture; never assume
   coordination between methods on different workers.

2. **On-demand scope dispatch.** A test class is assigned to a worker only when
   that worker is down to one pending test (the running one). A slow class does
   not accumulate a backlog of queued classes behind it on the same worker; idle
   workers pick up queued classes from the global queue first. Design tests so
   they do not depend on a specific cross-class execution order.

When writing a multi-minute test class, mark it `@pytest.mark.slow` so it floats
to the head of the dispatch queue (see `pytest_collection_modifyitems`) and
can start as soon as a worker is available.

The harness orders test methods by source line and skips remaining methods in
a class after the first real failure.

After registering the self node, the harness waits up to 30 seconds using
`node.ping()`. This read-only probe uses the daemon supervisor’s existing
nodeagent session and creates no tasks, disks, or image files. Failure reports
the last reachability diagnostic.

### Networking and logging

Inner test VMs boot without a NIC by default because Corvus suppresses QEMU’s
implicit NIC when no interfaces are configured. Use QGA or `VmSsh` over VSOCK
for guest commands. For tests that exercise guest networking, override
`_net_ifs()` to return the required NIC options, such as
`[{"type": "user"}]` for SLIRP. The harness attaches these NICs before boot.

Networking tests drive a `corvus-netd` instance with `CAP_NET_ADMIN`; the netd
smoke path launches it through `systemd-run` on the test node and tunnels
Cap'n Proto over SSH so pytest itself stays unprivileged.

The harness starts the daemon and nodeagent as `corvus` user services and
uses the image's root system service for netd. All three run at debug log level.
`CORVUS_TEST_LOG_LEVEL` is not used by the harness. Admin/quickstart tests can
install their own service units with different log levels.
The harness disables the generated VSOCK SSH socket's poll rate limit on
disposable nodes so bursts of deployment and test connections can complete.

The harness automatically exports service journals at the end of every class,
including passing classes and partial setup failures, before closing clients
or deleting nodes. The host-side layout is:

```text
integration_tests/logs/<UTC-datetime>-<run-id>/<TestClass>/<outer-node-name>/
  corvus.log
  corvus-nodeagent.log
  corvus-netd.log
```

One run directory is shared by all xdist workers and printed in pytest's header
and final summary. Set `CORVUS_TEST_LOG_DIR=/path/to/logs` to change its parent.
Previous runs are retained; the default directory is ignored by Git.

Each readable text file combines system and user service records with precise
UTC timestamps and process IDs, including service restarts. All available
matching entries are exported without a priority filter or line limit. A service
with no records has an empty file. Each export has a 15-second deadline;
collection failures leave partial logs and `<service>.collection-error.txt`
diagnostics, or `collection-error.txt` if node discovery fails. Other exports
and normal cleanup continue. A hard crash or interruption that prevents fixture
finalization can prevent collection; the files are snapshots, not live streams.

#### Expected warnings and errors

`log-expectations.yaml` is the tracked baseline for each test class, stable node
short name (such as `single` or `alpha`), and service log. At the end of a run,
pytest prints a **service log expectations** summary when counts differ. Both
increases and decreases are reported with expected/actual counts and artifact
paths. These are terminal warnings: they do not change the test result, including
when pytest is configured to treat Python warnings as errors.

```yaml
version: 1
classes:
  TestDiskImport:
    nodes:
      single:
        corvus.log:
          warnings: 1
          errors: 0
          patterns:
            - regex: '\[Warn\] Inspect import destination: qemu-img info failed'
              count: 1
```

Warning/error totals count application records whose logger prefix is `[Warn]`,
`[Warn#source]`, `[Error]`, or `[Error#source]`. Severity words in message bodies
and continuation lines do not count. Untagged systemd messages are not included
in these totals; add regex rules to monitor them.

Optional `patterns` supplement the totals. Each rule uses Python `re.search` on
every physical log line without its line ending, including info/debug and
untagged records. Matching is case-sensitive unless the expression specifies
inline flags such as `(?i)`. A line counts once per rule even if it matches
several times; overlapping rules count independently. The expected count must
match exactly, including zero. Prefer stable message text over timestamps, PIDs,
generated names, or run IDs.

Optional `variable_warnings` rules identify reviewed warnings whose counts can
vary, for example a health probe racing an intentional in-guest reboot:

```yaml
warnings: 2
errors: 0
variable_warnings:
  - regex: 'qga event=status_probe_failed .* vm_id=3 '
    count: 1
```

Here `warnings` stays the raw total, and `count` is the observed baseline for
the rule, not an assertion. Comparison requires the remaining warnings
(`warnings` minus the sum of variable counts) to match exactly. Only Warn
records qualify; errors never qualify. The first matching variable rule owns a
record, so overlapping rules cannot subtract it twice. A variable count change
prints `INFO` with the artifact path. Existing `patterns` still assert their
exact counts independently, even for lines covered by a variable rule.

Add variable rules manually only after checking the underlying cause. Keep
expressions limited to the known event and test VM; avoid patterns that could
hide unrelated failures. Updates refresh observed counts and preserve rules;
new classes never receive variable rules automatically.

A missing or empty baseline is initialized automatically. New classes are
announced and saved only after every test in the class, including teardown,
passes and all service logs are successfully exported. Review generated entries
before committing: automatically recorded counts are observations, not proof
that the messages are expected. Existing counts and regex rules are never
changed during ordinary runs. New/missing nodes or services in existing classes
produce warnings and require an explicit update.

After investigating differences, edit the YAML or refresh eligible classes with:

```sh
make integration-tests WORKERS=10 UPDATE_LOG_EXPECTATIONS=1
```

The same variable works with `make test`. It defaults to `0`; only `1` enables
updates. Direct pytest runs can pass `--update-log-expectations` instead.

The update refreshes warning/error totals and counts for existing regex rules,
preserves the regex expressions, and leaves unselected classes unchanged. Use
`--log-expectations /path/to/baseline.yaml` to select a different baseline.
Malformed YAML, duplicate keys, invalid counts, and invalid regexes produce a
warning and disable comparisons and writes for that invocation.

Classes with deselected, skipped, failed, or unfinished tests are reported as
comparison-skipped; a whole-class selection can still be compared. Explicit
method selections are conservatively treated as partial classes. Missing or
partial exports are reported separately and never treated as zero counts.
Interrupted sessions and worker crashes disable baseline updates. Only the
pytest controller compares counts and atomically writes the YAML, so xdist
workers cannot race to update it. Counts remain exact except for explicitly
reviewed `variable_warnings` rules; no implicit tolerances are applied.

For a class-fixture failure in the outer `crv vm start --wait`, collect the
**outer host's nodeagent journal**, including the period before the timeout.
The test-node service units do not change the outer host's nodeagent log level. Configure that nodeagent with
`--log-level debug` before reproducing to capture QGA command metadata. Preserve
the retained VM and collect its console and guest QGA service logs too.
See [QGA connection diagnostics](../doc/development.md#qga-connection-diagnostics)
for fields and how to distinguish connection, sync, send, and receive stalls.

`TestNode.host_ip` returns the host address reachable from that node over the
session's managed network. It uses the preferred source address of the host's
route to `node.outer_ip`, so tests can bind host services without hardcoding
the session subnet or using loopback addresses.

### SQLite access

Use `SqliteDatabase` from `corvus_test_harness` when assertions require raw
database access. The context manager runs a standalone Python worker on the
node, so queries see committed WAL data without copying database files:

```python
with SqliteDatabase(self.node) as database:
    rows = database.query(
        "SELECT import_url FROM disk_image_import_identity WHERE disk_image_id = ?",
        (image_id,),
    )
```

The default path is `/home/corvus/.local/share/corvus/corvus.db`; pass another path for isolated
fixtures. `query` opens a read-only connection and returns rows as lists of
strings, integers, floats, or `None`. `execute` commits one parameterized
statement; `execute_script` commits a script as one transaction. Both write
operations enforce foreign keys and roll back on failure. Scripts must omit
their own transaction-control statements. Missing databases are rejected
unless `execute_script(..., create=True)` explicitly permits creation.

Each context owns and removes its temporary worker directory, leaving the
database itself untouched by cleanup. Remote failures raise
`subprocess.CalledProcessError` with the worker's SQLite diagnostics in stderr.

## Failure And Cleanup Behavior

Successful class teardown closes clients, stops VSOCK relays, stops and deletes
test-node VMs, removes ephemeral overlays, and deletes the per-class cert tree.
Successful session teardown stops and deletes the `corvus-it-session-*`
network.

On failure, the harness preserves state for inspection:

- A failed test method leaves that class's test-node VM(s) alive.
- The first failure in a class causes later methods in the same class to skip.
- A class fixture setup failure is recorded and surfaced as a skip reason for
  each method, while any partially booted topology is left inspectable.
- The session network is intentionally leaked if any test failed, so preserved
  nodes remain reachable.
- Per-class host-side certs stay under
  `/tmp/corvus-it-pki-<Class>-<runid>/`.

Hard crashes, `SIGABRT`, or host interruption can also leave resources behind.
Clean all integration-test VMs and networks with:

```sh
make integration-tests-clean
```

Manual cleanup:

```sh
crv -o json vm list | jq -r '.[].name | select(startswith("corvus-it-"))'
crv vm reset <outer-vm-name>
crv vm delete <outer-vm-name>

crv -o json network list | jq -r '.[].name | select(startswith("corvus-it-"))'
crv network stop <network-name> --force
crv network delete <network-name>
```

## Debugging Failed Runs

Start by finding the preserved test node name in pytest output. It looks like:

```text
corvus-it-TestVmLifecycle-a1b2c3d4-single
```

List preserved nodes:

```sh
crv vm list
crv -o json vm list | jq -r '.[].name | select(startswith("corvus-it-"))'
```

Show outer VM details, including VSOCK CID and guest IPs:

```sh
crv vm show corvus-it-TestVmLifecycle-a1b2c3d4-single
crv -o json vm show corvus-it-TestVmLifecycle-a1b2c3d4-single | jq
```

### SSH Into A Test Node

Preferred helper, using the node's outer managed-network IP:

```sh
scripts/ssh-it corvus-it-TestVmLifecycle-a1b2c3d4-single
scripts/ssh-it corvus-it-TestVmLifecycle-a1b2c3d4-single \
  sudo journalctl _SYSTEMD_USER_UNIT=corvus.service --no-pager -n 300
```

Manual VSOCK SSH, useful when DHCP/IP reporting is broken:

```sh
cid=$(crv -o json vm show corvus-it-TestVmLifecycle-a1b2c3d4-single | jq -r .vsock_cid)
ssh \
  -i integration_tests/keys/corvus-test-key \
  -o StrictHostKeyChecking=no \
  -o UserKnownHostsFile=/dev/null \
  -o "ProxyCommand=socat - VSOCK-CONNECT:${cid}:22" \
  corvus@vsock-${cid}
```

Use `root@vsock-${cid}` for root login when needed; most harness operations use
the `corvus` user plus `sudo`.

### Run `crv` Against The Inner Daemon

From the host, use the debug wrapper:

```sh
scripts/crv-it corvus-it-TestVmLifecycle-a1b2c3d4-single status
scripts/crv-it corvus-it-TestVmLifecycle-a1b2c3d4-single vm list
scripts/crv-it corvus-it-TestVmLifecycle-a1b2c3d4-single task list
```

`crv-it` resolves the outer VM, finds the leaked cert directory under `/tmp`,
parses the node's IPv4 address, and runs the checkout’s Stack-built `crv` (run `make build` first):

```sh
$(stack path --local-install-root)/bin/crv --host <node-ip> --tls-cert-dir <cert-dir> ...
```

For integration nodes it works while a topology is running, paused, or leaked
after failure; clean teardown removes the cert directory. The helpers also
accept numeric outer VM IDs and managed dev nodes, including custom names.
See [Dev node host access](../doc/dev-node.md#using-the-cli-from-the-host).

You can also run the inner CLI from inside a node:

```sh
scripts/ssh-it <node> /opt/corvus/bin/crv status
```

This requires client certs in `/home/corvus/.config/corvus`. Some tests install
them explicitly with `install_node_client_certs`; otherwise prefer `crv-it`.

### View Inner Logs

Daemon and agents:

```sh
scripts/ssh-it <node> sudo journalctl _SYSTEMD_USER_UNIT=corvus.service --no-pager -n 300
scripts/ssh-it <node> sudo journalctl _SYSTEMD_USER_UNIT=corvus-nodeagent.service --no-pager -n 300
scripts/ssh-it <node> sudo journalctl -u corvus-netd.service --no-pager -n 300
```

Follow logs live:

```sh
scripts/ssh-it <node> sudo journalctl _SYSTEMD_USER_UNIT=corvus.service -f
```

Boot and system state:

```sh
scripts/ssh-it <node> sudo journalctl -b --no-pager
scripts/ssh-it <node> systemctl --user status corvus corvus-nodeagent
scripts/ssh-it <node> systemctl status corvus-netd
scripts/ssh-it <node> ip addr
scripts/ssh-it <node> ss -ltnp
scripts/ssh-it <node> mount
```

Outer daemon logs, when the outer daemon is user-systemd managed:

```sh
journalctl --user -u corvus.service --no-pager -n 300
```

### Inspect Mounts And Images

The inner binary mount should expose the host build output:

```sh
scripts/ssh-it <node> ls -la /opt/corvus/bin
scripts/ssh-it <node> /opt/corvus/bin/corvus --version
```

The base-image mount should expose host images:

```sh
scripts/ssh-it <node> ls -la /home/corvus/VMs/BaseImagesRO
scripts/ssh-it <node> mountpoint /home/corvus/VMs/BaseImagesRO
```

## Common Problems

- **Missing `corvus-test-node`**: run `make image-ensure IMAGE=corvus-test-node`.
- **Test-node recipe changed** (for example, a new host tool): run
  `make image-rebuild IMAGE=corvus-test-node`.
- **Missing Gentoo/base image in a VM test**: run `make image-ensure IMAGE=corvus-test-vm`.
- **Missing cloud-init distro image**: run `make image-ensure IMAGE=gentoo-glibc-systemd-headless-cloudinit
make image-ensure IMAGE=multi-os` (or `IMAGE=freebsd` for FreeBSD).
- **Missing Windows image**: run `make image-ensure IMAGE=windows`.
- **Stale binary warning**: run `stack build` before trusting results.
- **No `vsock_cid` on a test node**: check the outer VM is running and the host
  supports VSOCK/KVM; inspect `crv vm show <node>`.
- **Inner daemon timeout**: inspect `corvus.service`, `/opt/corvus/bin`, cert
  deployment under `/etc/corvus`, and mount units.
- **`nodeagent unavailable` from inner daemon**: inspect
  `corvus-nodeagent.service` and confirm the inner node row exists with
  `crv-it <node> node list`.
- **No test-node IP or DHCP problems**: inspect the `corvus-it-session-*`
  network, `corvus-netd.service`, `ip addr`, and `journalctl -u corvus-netd`.
- **SSH public-key failure**: ensure `integration_tests/keys/corvus-test-key`
  exists and that images were rebuilt after generating it.
- **Too many leaked resources or overlapping `10.91.*.0/24` networks**: run
  `make integration-tests-clean`.

## File Layout

```
integration_tests/
├── conftest.py                  # session fixtures, xdist scheduling, failure policy
├── corvus_test_harness/
│   ├── cases.py                 # IntegrationTestCase and topology bases
│   ├── topology.py              # test-node VM creation, cert deploy, teardown
│   ├── images.py                # precondition checks for required outer images
│   ├── base_images.py           # register host BaseImages with inner daemons
│   ├── host_binary.py           # locate/freshness-check stack output
│   ├── inner.py                 # pycapnp client readiness and self-node register
│   ├── transport.py             # host TCP to guest VSOCK relay
│   ├── ssh.py                   # NodeShell and VmShell SSH transports
│   ├── component_deploy.py      # per-class CA and service cert deployment
│   └── vm.py                    # VM lifecycle helpers used by tests
├── scripts/
│   └── detect_workers.py        # xdist worker budget calculator
└── tests/
    └── test_*.py
```

## CI And Capacity Notes

This suite is not suitable for stock GitHub Actions runners because they lack
nested KVM. Use a bare-metal or self-hosted runner with nested virtualization,
enough RAM for the selected worker count, and access to any image-download
sources needed by the image build targets.

Most test classes boot one 8 vCPU / 8 GiB test node. Multi-node classes boot
more than one. If the host starts swapping or QEMU processes get killed, lower
parallelism with `WORKERS=N` and clean up leaked nodes before retrying.

## Database migration coverage

`tests/test_database_migrations.py` runs separate PostgreSQL and SQLite classes
in the normal suite. Each owns an isolated test node, loads the frozen version-2
schema and sample rows from `test/fixtures/database/`, then starts the current
daemon to execute the actual upgrade. Assertions cover preserved data and
constraints, nullable CD-ROM drives, startup logs, and migration skipping after
a restart. Both backends also cover fresh creation and refusal when a required
migration has been retired. The host's `TEST_DB_BACKEND` does not select or skip
either integration class.

```sh
make integration-tests MATCH=database_migrations
```

See [Database Migrations](../doc/database-migrations.md) for the framework and
fixture-maintenance rules.

## DHCP boot benchmark

Run the opt-in benchmark on an idle host with nested KVM, the standard test
images, and host `guestfish`, `qemu-img`, `ldd`, and `tcpdump`. The test copies
the registered Gentoo guest to temporary storage and bundles the host capture
tool and its dynamic libraries into that copy. The host and guest must use
the same CPU architecture.

```sh
export CORVUS_DHCP_BOOT_OUTPUT=/tmp/corvus-dhcp-run
PYTHONPATH=python:integration_tests \
.venv/bin/pytest integration_tests/benchmarks/benchmark_dhcp_boot.py -v -s \
  --log-expectations "$CORVUS_DHCP_BOOT_OUTPUT/log-expectations.yaml"
```

Choose a new output directory for each run. Set `CORVUS_DHCP_BOOT_COUNT=1` for
a smoke run. The default runs ten cold/warm pairs each on SLIRP and managed
DHCP, five boots on a managed network with DHCP disabled, and three fresh
uninstrumented controls per DHCP backend. The first DHCP-disabled boot reuses
an overlay that acquired a lease on that network.

Each boot directory contains an event timeline, available packet captures
and guest traces, and clock calibration bounds. `summary.csv` gives timing
ranges and missing observations per scenario. Repeated DHCP messages remain
in the timeline with their transaction IDs. Use the guest capture for
DHCP-to-IPv4 intervals and the bridge capture for managed DHCP response
times. Cross-machine intervals have additional uncertainty from clock
calibration. The kernel boot timestamp is estimated from guest uptime.
SSH readiness is measured over VSOCK. Compare instrumented and control
readiness times before interpreting small timing differences.
