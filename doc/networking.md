# Networking

Corvus supports several networking modes for VMs. Virtual networks are owned by a privileged system agent (`corvus-netd`); the user-facing daemon expresses intent over Cap'n Proto and the agent reconciles kernel state.

## Virtual Networks

Virtual networks provide isolated bridge-based networking with optional DHCP and NAT, managed entirely by the daemon.

### Commands

```bash
crv network create <name> [options]     # Create a virtual network
crv network start <network>             # Start (creates bridge, dnsmasq)
crv network stop <network>              # Stop
crv network list                        # List all networks
crv network show <network>              # Show details
crv network edit <network> [options]    # Edit network properties
crv network delete <network>            # Delete
```

### Creating Networks

```bash
crv network create lab-net                                          # Minimal
crv network create lab-net --subnet 10.0.1.0/24                     # With subnet
crv network create lab-net --subnet 10.0.1.0/24 --dhcp              # With DHCP
crv network create lab-net --subnet 10.0.1.0/24 --dhcp --nat        # With DHCP + NAT
crv network create lab-net --subnet 10.0.1.0/24 --dhcp --nat --autostart
crv network create lab-net --node alpha --subnet 10.0.1.0/24        # Pin to a node
```

| Option | Description |
|--------|-------------|
| `--subnet` | IP subnet in CIDR notation (e.g., `10.0.1.0/24`) |
| `--dhcp` | Run dnsmasq for DHCP/DNS |
| `--nat` | Enable NAT for internet access |
| `--autostart` | Start network when daemon starts |
| `--node` | Node owning this network (optional; daemon picks via the scheduler) |
| `--dns-server IP` | Advertise this DNS server to DHCP clients (option 6); repeatable, default none |
| `--domain SUFFIX` | DNS suffix dnsmasq is authoritative for (default: the network's name) |
| `--no-host-dns` | Don't install a systemd-resolved drop-in on the owner host |

### DNS resolvers for guests

`corvus-netd`'s dnsmasq advertises its `--dns-server` list to DHCP
clients via option 6 — that's what guests put in their own
`/etc/resolv.conf`. Use `--dns-server` (repeatable) on `crv
network create` or `dnsServers: [...]` in an `apply` YAML:

```bash
crv network create lab-net --subnet 10.0.1.0/24 \
    --dhcp --nat --dns-server 1.1.1.1 --dns-server 8.8.8.8
```

Without this flag, guests rely on whatever their stack defaults
to (systemd-resolved's hardcoded fallback list, etc.) and may
fail to resolve names when those defaults are unreachable.

### Host resolution: SSH a VM by name

When a network has DHCP enabled, the same dnsmasq also binds
**port 53 on the bridge IP** and serves a per-network zone whose
suffix defaults to the network's name. Every DHCP-leased VM whose
cloud-init sets a hostname is reachable as `<vm>.<network>`:

```bash
ssh my-vm.corvus              # network 'corvus', VM hostname 'my-vm'
```

On the owner node the agent additionally binds per-link
systemd-resolved state to the bridge:

```bash
resolvectl dns    corvus-br-N <bridge-ip>
resolvectl domain corvus-br-N ~<suffix>
resolvectl dnssec corvus-br-N no
```

The `~<suffix>` routing-only domain tells systemd-resolved to
consult the bridge ONLY for queries matching the suffix; public
DNS continues to flow through whatever upstream the host already
uses. Per-link `dnssec no` scopes the opt-out (necessary because
dnsmasq's lease-derived answers aren't DNSSEC-signed and the
private zone has no public DS records) to this one interface
without touching global DNSSEC policy. No /etc/hosts edits, no
NSS plugin, no `/etc/systemd/resolved.conf.d/` mutation.

Override the suffix with `--domain SUFFIX` (or `domain:` in YAML)
when the network's own name doesn't make a good DNS label.
Disable the host drop-in with `--no-host-dns` (or `hostDns: false`)
when the operator manages host DNS themselves — dnsmasq keeps
answering DNS on the bridge IP for any client that points at it
directly (e.g. via a custom resolver entry inside the guest).

dnsmasq is **authoritative for `<suffix>` and nothing else**:
non-zone queries (e.g. `google.com`) return REFUSED — the bridge
is never an open resolver, and the REFUSED is a clean signal for
stub resolvers to fall through to the next server. Combined with
the bridge-IP-only listener, the new DNS server can't collide
with systemd-resolved's `127.0.0.53` stub on the host.

Limitations:

- Multi-node networks: only the owner node runs dnsmasq, so only
  the owner host gets the drop-in. Peers can resolve `<vm>.<suffix>`
  only by pointing their own resolver at the owner's bridge IP
  manually.
- Static-IP VMs aren't resolvable — DNS follows DHCP leases.
- Hosts without `systemd-resolved` skip the drop-in with a stderr
  warning. dnsmasq still answers DNS on the bridge IP for any
  client that asks it directly.

Networks are anchored to one node — the bridge and dnsmasq
instance live on the kernel of the node owning the network.
Other nodes join as peers with `crv network attach-node`, and
the VXLAN overlay carries the L2 segment between members. The
daemon's **member check** refuses a managed-NIC whose VM's node
is neither the owner nor a peer of the network. See
[multi-node.md](multi-node.md) for the full invariant.

### Network Lifecycle

1. `crv network start` asks `corvus-netd` to create the bridge (in the host root netns), apply nftables NAT/firewall rules if `--nat` is set, and start dnsmasq if `--dhcp` is set. All of that is a single declarative `applyNetwork` RPC.
2. VMs with `managed` interfaces get a persistent TAP attached to the bridge at VM start time (`applyTap`); the kernel grants the daemon's uid reopen rights to the TAP, and QEMU opens it from the host process world.
3. `crv network stop` asks the agent to delete the bridge, dnsmasq, and firewall rules in one step. Running VMs using this network must be stopped first.

Whenever `corvus-netd` applies a NAT-enabled network, it checks the host's
`net.ipv4.ip_forward` setting and enables it if needed. This includes replay
of running networks when the daemon reconnects. Forwarding is a shared runtime
setting and stays enabled when NAT is removed, the network stops, or netd exits.

## Network Interfaces

Each VM can have multiple network interfaces, each with its own type and configuration.

### Commands

```bash
crv net-if list <vm>                    # List VM's network interfaces
crv net-if add <vm> [options]           # Add a network interface
crv net-if edit <vm> <netif_id> --model <model>  # Change its PCI model while stopped
crv net-if remove <vm> <netif_id>       # Remove a network interface
```

### Interface Types

| Type | Description | `--host-device` |
|------|-------------|-----------------|
| `user` | QEMU user-mode networking with built-in NAT | Optional: QEMU netdev options (e.g., `hostfwd=...`) |
| `managed` | Bridge + TAP owned by `corvus-netd` (host root netns) | Auto (set via `--network`) |
| `tap` | Pre-configured TAP device on host | Required: TAP device name |
| `bridge` | Pre-configured (user-managed) bridge on host; Corvus creates a TAP and slaves it to the bridge for the VM's lifetime | Required: bridge name |
| `vde` | External VDE virtual switch | Required: VDE socket path |
| `macvtap` | MACVTAP device | N/A (uses fd passing) |

### Adding Interfaces

```bash
# User-mode networking (default, built-in NAT, no setup required)
crv net-if add my-vm --type user
crv net-if add my-vm -t user -d "hostfwd=tcp::2222-:22"                     # SSH forwarding
crv net-if add my-vm -t user -d "hostfwd=tcp::2222-:22,hostfwd=tcp::8080-:80"  # Multi-port

# Managed virtual network (corvus-netd creates bridge + TAP)
crv net-if add my-vm --network my-net

# TAP device (pre-configured on host)
crv net-if add my-vm --type tap --host-device tap0

# Bridge (pre-configured on host)
crv net-if add my-vm --type bridge --host-device br0

# VDE virtual switch (external vde_switch)
crv net-if add my-vm --type vde --host-device /var/run/vde.ctl

# Explicit MAC address
crv net-if add my-vm --type user --mac 52:54:00:12:34:56
```

Each interface gets a `virtio-net-pci` NIC by default and an auto-generated
MAC address unless `--mac` is specified. Use `--model` on `add` or `edit` to
select `virtio-net-pci`, `virtio-net-pci-non-transitional`,
`virtio-net-pci-transitional`, or `e1000`. Editing the model requires a stopped
VM and preserves its MAC, network binding, and IP allocation.

## Disabling netd per node

Some nodes are deliberately run without the privileged `corvus-netd` agent — for example test or demo machines that only need user-mode forwarding and a VDE switch. Mark such a node with the `--netd-disabled` flag and the daemon will:

- skip the per-node `corvus-netd` reconnect loop (no retry noise in the logs),
- reject `crv network create` on the node (managed networks need `netd`),
- reject `crv net-if add` of type `managed`, `tap`, `bridge`, or `macvtap` on VMs placed on the node — only `user` and `vde` are allowed,
- show `disabled` in the new `NETD` column of `crv node list`.

```bash
# Register a netd-less node up front.
crv node add nd-test --host 10.0.0.5 --netd-disabled

# Toggle later (refuses if the node still owns managed networks
# or has netd-dependent NICs attached — clean those up first).
crv node edit nd-test --netd-disabled true
crv node edit nd-test --netd-disabled false
```

The `NETD` column in `crv node list` reports one of three states:

- **`online`** — the daemon currently holds a live `corvus-netd` Cap'n Proto cap for the node,
- **`offline`** — netd is enabled but the daemon has no live cap (agent down, network partition, restart in progress),
- **`disabled`** — `netdDisabled = true`; the daemon never attempts to dial.

### Bridge Type — Attaching to a Host-Managed Bridge

`type=bridge` attaches a VM to a Linux bridge **you create and manage yourself** (with `ip link add type bridge`, NetworkManager, `systemd-networkd`, …). Corvus does not create, configure, or delete the bridge.

For each `bridge` NIC, Corvus:

1. Asks `corvus-netd` to create a TAP named `corvus-tap-<base36(ifaceId)>` and enslave it to the bridge named in `--host-device`. The TAP is `TUNSETOWNER`'d to the daemon's uid/gid so the unprivileged QEMU process can re-open it by ifname.
2. Hands QEMU `-netdev tap,ifname=<tap>,script=no,downscript=no` — the same code path used for managed (Corvus-owned) networks.
3. Deletes the TAP when the VM stops; the bridge itself is left untouched.

Because the TAP lifecycle goes through `corvus-netd`, the daemon must have an active netd connection on the VM's node when the VM starts. If the bridge doesn't exist in the kernel at start time, `ip link set <tap> master <bridge>` fails and the error propagates back through `crv vm start`.

This means QEMU's `-netdev bridge,br=` path (which would shell out to the setuid `qemu-bridge-helper` against `/etc/qemu/bridge.conf`) is **not** used. There's no need to install the helper or whitelist bridges in `bridge.conf` — Corvus handles the bridge enslavement directly via netd.

### Port Forwarding (User Mode)

User-mode networking supports port forwarding via the `--host-device` option:

```
hostfwd=<proto>::<host_port>-:<guest_port>
```

Examples:
- `hostfwd=tcp::2222-:22` — forward host port 2222 to guest SSH
- `hostfwd=tcp::8080-:80` — forward host port 8080 to guest HTTP
- Multiple rules are comma-separated

### Agent Architecture

`corvus-netd` runs as a separate system service (root, `CAP_NET_ADMIN`); the user-facing `corvus` daemon runs unprivileged. The two communicate over Cap'n Proto on `0.0.0.0:9877` by default (override the bind address with `--host`); mTLS gates the listener.

The agent is **stateless** and **declarative**:

- Daemon expresses intent via `applyNetwork(NetworkSpec)` / `applyTap(TapSpec)` — both are idempotent reconcilers (create-if-missing, update-if-changed, no-op-if-same).
- Agent never persists anything to disk. Its in-memory ledger is repopulated from incoming `apply*` calls.
- Every kernel resource the agent owns is name-tagged: `corvus-br*` (bridges), `corvus-tap*` (TAPs), `corvus_fw` (nft table), and dnsmasq processes are identified by `--interface=corvus-br*` in their argv.
- On startup and on `SIGTERM`/`SIGINT`, the agent runs a cleanup pass that deletes every resource matching those tags. A daemon reconnecting after an agent restart re-applies all its running networks from the DB, idempotently.

Bridges and TAPs live in the **host root netns** (libvirt-style), so `ip link`, `tcpdump`, `ss`, and host monitoring agents all see them natively.

For debugging the agent directly, use `corvus-netd` on a test host and the standard kernel introspection tools (`ip`, `nft`, `ps`) — no special CLI is needed.

---

## Optional Alternative: VDE Switch with TAP

Use Corvus-managed, TAP-based [Virtual Networks](#virtual-networks) for the
recommended setup. An externally managed **VDE virtual switch** connected to a
**TAP device** remains an option when you want host-to-guest connectivity
without running the privileged network agent, `corvus-netd`.

Setting up the VDE switch and TAP device on the node requires root permissions.
Once configured, and with access to the switch socket granted to the nodeagent
user, VMs can connect to the switch without further actions requiring root
permissions or a running `corvus-netd`.

This setup:

- Gives VMs routable IP addresses reachable from the host (unlike QEMU user-mode networking, which only supports port forwarding).
- Is useful when a single `corvus-netd` deployment is impractical (e.g. for one-off VMs on a developer workstation).

This is the network configuration assumed by the [multi-os.yml](../yaml/multi-os/multi-os.yml) and [test-images.yml](../yaml/test-images/test-images.yml) example apply configurations.

### 1. Install VDE

```bash
# Gentoo
emerge net-misc/vde

# Debian/Ubuntu
apt install vde2

# Arch
pacman -S vde2
```

### 2. Create a systemd service for the VDE switch

Save the following as `/etc/systemd/system/vde-switch.service`:

```ini
[Unit]
Description=VDE Virtual Switch with TAP
After=network.target

[Service]
Type=simple
ExecStartPre=/usr/bin/install -d -m 0755 /run/vde2
ExecStart=/usr/bin/vde_switch \
    --sock /run/vde2/switch.ctl \
    --tap tap0 \
    --mode 0770 \
    --group qemu
ExecStartPost=/bin/sh -c 'sleep 0.5 && ip addr add 192.168.89.1/24 dev tap0 && ip link set tap0 up'
ExecStop=/bin/kill $MAINPID
Restart=on-failure

[Install]
WantedBy=multi-user.target
```

This creates a VDE switch at `/run/vde2/switch.ctl` with a TAP device `tap0`, assigns the static IP `192.168.89.1/24` to it, and makes the socket accessible to the `qemu` group. Adjust the IP subnet, group, and socket path to your needs.

Enable and start:

```bash
sudo systemctl daemon-reload
sudo systemctl enable --now vde-switch
```

### 3. Set up DHCP on the TAP interface

Use dnsmasq (or any DHCP server) to hand out addresses to VMs on the TAP subnet:

```bash
# /etc/dnsmasq.d/vde.conf
interface=tap0
bind-interfaces
dhcp-range=192.168.89.100,192.168.89.200,24h
```

Restart dnsmasq:

```bash
sudo systemctl restart dnsmasq
```

VMs connected to the VDE switch will receive an IP in the `192.168.89.0/24` range via DHCP.

### 4. Optional: NAT / masquerade

If you want VMs to access the internet through the host, enable IP forwarding and add a masquerade rule:

```bash
# Enable forwarding
sudo sysctl -w net.ipv4.ip_forward=1

# nftables masquerade (adjust the output interface)
sudo nft add table nat
sudo nft add chain nat postrouting '{ type nat hook postrouting priority 100; }'
sudo nft add rule nat postrouting oifname "eth0" ip saddr 192.168.89.0/24 masquerade

# Or with iptables
sudo iptables -t nat -A POSTROUTING -s 192.168.89.0/24 -o eth0 -j MASQUERADE
```

To make forwarding persistent, add `net.ipv4.ip_forward=1` to `/etc/sysctl.conf`.

### 5. Connect VMs via VDE

Use the `vde` interface type pointing to the switch socket:

```bash
crv net-if add my-vm --type vde --host-device /run/vde2/switch.ctl
```

Or in apply YAML / templates:

```yaml
networkInterfaces:
  - type: vde
    hostDevice: /run/vde2/switch.ctl
```

After starting the VM, it will obtain an IP from dnsmasq and be reachable from the host:

```bash
crv vm start my-vm --wait
ssh user@192.168.89.100
```
