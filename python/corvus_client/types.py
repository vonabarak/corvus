"""Output dataclasses for the Corvus client.

Each capability method that returns a struct produces an instance of one
of these. Fields use Python conventions (PEP 8 snake_case).

Timestamps reach the wire as POSIX nanoseconds (Int64). We expose them
as `datetime.datetime` with UTC tzinfo; the conversion lives in
`_async/_convert.py`.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from datetime import datetime
from enum import Enum
from typing import Literal, TypeAlias

# ---------------------------------------------------------------------------
# Common
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class NamedRef:
    """Reference to another entity by ``id`` + display name.

    Output-only counterpart to the (id-OR-name) RPC-input ``EntityRef``
    in :mod:`corvus_client._async.entityref`. Used wherever one
    response refers to a *different* entity (a drive's disk image, a
    VM's node, a NIC's network, …) so callers see a structured
    ``{id, name}`` object instead of paired flat ``<role>_id`` /
    ``<role>_name`` keys.

    Optional references are represented as ``NamedRef | None``; on the
    wire the absence is encoded as ``id == 0`` and translated at the
    converter boundary.

    See AGENTS.md ``## Project Rules / Cross-entity references`` for
    the convention this type encodes.
    """

    id: int
    name: str


@dataclass(frozen=True)
class StatusInfo:
    uptime_seconds: int
    connections: int
    version: str
    protocol_version: int
    database_backend: str
    database_version: str


@dataclass(frozen=True)
class ViewGrant:
    host: str
    port: int
    password: str
    ttl_seconds: int


# ---------------------------------------------------------------------------
# Cloud-init
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class CloudInitInfo:
    user_data: str | None = None
    network_config: str | None = None
    inject_ssh_keys: bool = False


# ---------------------------------------------------------------------------
# Vm
# ---------------------------------------------------------------------------


GuestAgentState: TypeAlias = Literal[
    "unknown", "reachable", "busy", "unreachable", "disabled", "inactive"
]


@dataclass(frozen=True)
class VmInfo:
    id: int
    name: str
    node: NamedRef
    status: str
    cpu_count: int
    ram: int
    headless: bool
    guest_agent: bool
    startup_timeout_sec: int
    tpm: bool
    cloud_init: bool
    autostart: bool
    guest_agent_state: GuestAgentState = "unknown"
    last_healthcheck: datetime | None = None
    reboot_quirk: bool = False
    cpu_model: str = "host"
    graphics_adapter: str = "virtio-vga"
    vsock: bool = True
    balloon: bool = True
    rng: bool = True


@dataclass(frozen=True)
class DriveInfo:
    id: int
    disk_image: NamedRef | None
    interface: str
    file_path: str
    format: str
    media: str
    read_only: bool
    cache_type: str
    discard: bool


@dataclass(frozen=True)
class NetIfInfo:
    id: int
    type: str
    host_device: str
    mac_address: str
    model: str = "virtio-net-pci"
    network: NamedRef | None = None
    guest_ip_addresses: str | None = None
    ip_address: str | None = None


@dataclass(frozen=True)
class SharedDirInfo:
    id: int
    path: str
    tag: str
    cache: str
    read_only: bool
    pid: int | None = None


@dataclass(frozen=True)
class AudioDeviceInfo:
    id: int
    backend: str
    options: str
    model: str = "virtio-sound"


@dataclass(frozen=True)
class VmDetails:
    id: int
    name: str
    node: NamedRef
    created_at: datetime
    status: str
    cpu_count: int
    ram: int
    headless: bool
    monitor_socket: str
    serial_socket: str
    guest_agent_socket: str
    guest_agent: bool
    startup_timeout_sec: int
    tpm: bool
    cloud_init: bool
    autostart: bool
    drives: list[DriveInfo] = field(default_factory=list)
    net_ifs: list[NetIfInfo] = field(default_factory=list)
    shared_dirs: list[SharedDirInfo] = field(default_factory=list)
    audio_devices: list[AudioDeviceInfo] = field(default_factory=list)
    description: str | None = None
    spice_port: int | None = None
    vsock_cid: int | None = None
    cloud_init_config: CloudInitInfo | None = None
    guest_agent_state: GuestAgentState = "unknown"
    last_healthcheck: datetime | None = None
    error_message: str | None = None
    last_error_at: datetime | None = None
    reboot_quirk: bool = False
    cpu_model: str = "host"
    graphics_adapter: str = "virtio-vga"
    stats: VmStats | None = None
    vsock: bool = True
    balloon: bool = True
    rng: bool = True
    # ^ Most-recent resource-consumption sample from the daemon.
    # `None` only on legacy responses that predate the field.
    # The daemon emits a zero-filled placeholder when the VM has no
    # sample yet — callers should treat `stats.sampled_at_nanos == 0`
    # as "no sample available".


@dataclass(frozen=True)
class DriveIo:
    """Per-drive cumulative I/O counters from `query-blockstats`."""

    name: str
    read_bytes_total: int
    write_bytes_total: int
    read_ops_total: int
    write_ops_total: int


@dataclass(frozen=True)
class NetIo:
    """Per-TAP cumulative throughput counters from sysfs."""

    tap_name: str
    rx_bytes_total: int
    tx_bytes_total: int


@dataclass(frozen=True)
class VmStats:
    """One resource-consumption sample. Cumulative counters + instant
    gauges; consumers compute rates as
    `delta(counter) / interval_millis`. The agent samples every 10s
    and the daemon caches the most recent 60 samples per VM."""

    sampled_at_nanos: int
    interval_millis: int
    cpu_jiffies_total: int
    clk_tck: int
    host_rss_bytes: int
    balloon_actual_bytes: int
    balloon_max_bytes: int
    drives: list[DriveIo] = field(default_factory=list)
    nets: list[NetIo] = field(default_factory=list)


@dataclass(frozen=True)
class GuestExecResult:
    exit_code: int
    stdout: str
    stderr: str


# ---------------------------------------------------------------------------
# Disk
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class DiskAttachment:
    vm: NamedRef


@dataclass(frozen=True)
class DiskImagePlacement:
    """Per-node placement of a logical disk image.

    A logical `DiskImage` may live on one or many nodes; each
    `DiskImagePlacement` records the on-disk path on a specific
    node. Multi-node deployments have one entry per node the
    image has been replicated to; single-node deployments have
    exactly one.
    """

    node: NamedRef
    file_path: str


@dataclass(frozen=True)
class DiskImageInfo:
    id: int
    name: str
    format: str
    created_at: datetime
    tags: list[str] = field(default_factory=list)
    placements: list[DiskImagePlacement] = field(default_factory=list)
    attached_to: list[DiskAttachment] = field(default_factory=list)
    size: int | None = None
    backing_image: NamedRef | None = None
    ephemeral: bool = False


class QuiesceMode(str, Enum):
    """Filesystem-quiesce policy for live (running-VM) snapshots.

    See `doc/snapshots.md` for the resolution table; the daemon
    picks the effective mode per call from this value plus the
    target VM's runtime state.

    * ``AUTO`` (default): freeze guest filesystems via QGA
      ``guest-fsfreeze-freeze`` if the guest agent is reachable;
      silently skip otherwise.
    * ``REQUIRE``: fail the snapshot if QGA is missing / not
      reachable / fsfreeze itself errors. Use this from automated
      scripts that need a hard consistency guarantee.
    * ``SKIP``: never freeze, even when the guest agent is
      available. Use for snapshots of stopped/paused VMs where
      it would be a no-op, or to dodge a flaky in-guest
      fsfreeze.
    """

    AUTO = "auto"
    REQUIRE = "require"
    SKIP = "skip"


@dataclass(frozen=True)
class SnapshotInfo:
    id: int
    name: str
    created_at: datetime
    size: int | None = None
    live: bool = False
    (
        "Whether this snapshot was taken via QMP on a running VM\n"
        "    (``True``) versus offline via ``qemu-img snapshot -c``\n"
        "    (``False``). Operator diagnostic only — the qcow2 record is\n"
        "    bit-identical either way."
    )
    quiesced: bool = False
    (
        "Whether QGA ``guest-fsfreeze-freeze`` was active when the\n"
        "    snapshot was stamped. ``True`` implies filesystem-level\n"
        "    consistency; ``False`` is hard-reset-equivalent for any\n"
        "    unflushed in-guest writes."
    )
    has_vmstate: bool = False
    (
        "Whether this snapshot row carries QEMU vmstate (RAM + device\n"
        '    model + CPU state). Only the single "carrier" disk of a\n'
        "    full-machine snapshot is ``True``; sibling rows that share the\n"
        "    same name carry block snapshots alone. Rollback of a carrier\n"
        "    routes through QMP ``snapshot-load`` (which resumes the VM in\n"
        "    the saved running state) rather than offline ``qemu-img\n"
        "    snapshot -a``."
    )


@dataclass(frozen=True)
class VmSnapshotInfo:
    """VM-scoped full-machine snapshot summary.

    Backed by N rows in the ``snapshot`` table that share the same
    ``name`` across the VM's writable qcow2 disks; one of them — the
    ``carrier_disk`` — additionally holds QEMU vmstate (RAM + device
    + CPU state).
    """

    name: str
    created_at: datetime
    vm: NamedRef
    carrier_disk: NamedRef
    disk_count: int
    total_size: int


# ---------------------------------------------------------------------------
# Node
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class NodeForgetImpact:
    vms: list[NamedRef]
    owned_networks: list[NamedRef]
    peer_networks: list[NamedRef]
    disk_images: list[NamedRef]
    zero_copy_images: list[NamedRef]
    blocking_vms: list[NamedRef]


@dataclass(frozen=True)
class NodeForgetResult:
    impact: NodeForgetImpact
    warnings: list[str]


@dataclass(frozen=True)
class NodePingResult:
    """Reachability through the daemon's current nodeagent session."""

    reachable: bool
    message: str


@dataclass(frozen=True)
class NodeInfo:
    """Short node summary surfaced by ``crv node list``.

    Capacity fields (``cpu_count``, ``ram_*``, ``storage_*``,
    ``load_avg1``) are ``None`` until the node's agent has
    pushed its first stats snapshot.
    """

    id: int
    name: str
    host: str
    node_agent_port: int
    net_agent_port: int
    admin_state: str
    created_at: datetime
    cpu_count: int | None = None
    ram_total: int | None = None
    ram_free: int | None = None
    storage_bytes_total: int | None = None
    storage_bytes_free: int | None = None
    load_avg1: float | None = None
    last_node_agent_push_at: datetime | None = None
    last_net_agent_push_at: datetime | None = None
    netd_disabled: bool = False
    netd_connected: bool = False


@dataclass(frozen=True)
class NodeDetails:
    """Full per-node detail surfaced by ``crv node show``."""

    id: int
    name: str
    host: str
    node_agent_port: int
    net_agent_port: int
    base_path: str
    admin_state: str
    created_at: datetime
    description: str | None = None
    cpu_count: int | None = None
    ram_total: int | None = None
    ram_free: int | None = None
    storage_bytes_total: int | None = None
    storage_bytes_free: int | None = None
    load_avg1: float | None = None
    load_avg5: float | None = None
    load_avg15: float | None = None
    kernel_release: str | None = None
    agent_version: str | None = None
    last_node_agent_push_at: datetime | None = None
    last_net_agent_push_at: datetime | None = None
    netd_disabled: bool = False
    netd_connected: bool = False


# ---------------------------------------------------------------------------
# Network
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class NetworkInfo:
    id: int
    name: str
    subnet: str
    dhcp: bool
    nat: bool
    running: bool
    autostart: bool
    created_at: datetime
    dnsmasq_pid: int | None = None
    vni: int | None = None
    peer_node_ids: tuple[int, ...] = ()
    # DNS servers advertised to DHCP clients via option 6.
    dns_servers: tuple[str, ...] = ()
    # DNS suffix dnsmasq is authoritative for. The daemon defaults
    # this to the network's name; an explicit override survives a
    # rename.
    domain: str = ""
    # Whether the agent installs a systemd-resolved drop-in on the
    # owner host pointing `*.<domain>` at the bridge IP.
    host_dns: bool = True


# ---------------------------------------------------------------------------
# SSH key
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class VmAttachment:
    vm: NamedRef


@dataclass(frozen=True)
class SshKeyInfo:
    id: int
    name: str
    public_key: str
    created_at: datetime
    attached_vms: list[VmAttachment] = field(default_factory=list)


# ---------------------------------------------------------------------------
# Template
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class TemplateVmInfo:
    id: int
    name: str
    cpu_count: int
    ram: int
    headless: bool
    guest_agent: bool
    startup_timeout_sec: int
    tpm: bool
    autostart: bool
    description: str | None = None
    graphics_adapter: str = "virtio-vga"
    vsock: bool = True
    balloon: bool = True
    rng: bool = True
    hidden: bool = False


@dataclass(frozen=True)
class TemplateDriveInfo:
    interface: str
    read_only: bool
    cache_type: str
    discard: bool
    clone_strategy: str
    disk_image: NamedRef | None = None
    disk_selector: str | int | None = None
    disk_name: str | None = None
    media: str | None = None
    size: int | None = None
    format: str | None = None


@dataclass(frozen=True)
class TemplateNetIfInfo:
    type: str
    host_device: str | None = None
    model: str = "virtio-net-pci"


@dataclass(frozen=True)
class TemplateSshKeyInfo:
    id: int
    name: str


@dataclass(frozen=True)
class TemplateSharedDirInfo:
    id: int
    path: str
    tag: str
    cache: str
    read_only: bool


@dataclass(frozen=True)
class TemplateAudioDeviceInfo:
    id: int
    backend: str
    options: str
    model: str = "virtio-sound"


@dataclass(frozen=True)
class TemplateDetails:
    id: int
    name: str
    cpu_count: int
    ram: int
    headless: bool
    cloud_init: bool
    guest_agent: bool
    startup_timeout_sec: int
    tpm: bool
    autostart: bool
    created_at: datetime
    drives: list[TemplateDriveInfo] = field(default_factory=list)
    net_ifs: list[TemplateNetIfInfo] = field(default_factory=list)
    ssh_keys: list[TemplateSshKeyInfo] = field(default_factory=list)
    shared_dirs: list[TemplateSharedDirInfo] = field(default_factory=list)
    audio_devices: list[TemplateAudioDeviceInfo] = field(default_factory=list)
    description: str | None = None
    cloud_init_config: CloudInitInfo | None = None
    graphics_adapter: str = "virtio-vga"
    vsock: bool = True
    balloon: bool = True
    rng: bool = True

    hidden: bool = False


# ---------------------------------------------------------------------------
# Task
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class TaskInfo:
    id: int
    started_at: datetime
    subsystem: str
    command: str
    result: str
    client_name: str = "local"
    parent_id: int | None = None
    # ^ Flat parent reference (no NamedRef): tasks don't have a
    # human-readable name field, so there's nothing to nest. See
    # AGENTS.md ``## Project Rules / Cross-entity references``.
    finished_at: datetime | None = None
    entity: NamedRef | None = None
    message: str | None = None


# ---------------------------------------------------------------------------
# Apply
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class ApplyCreated:
    name: str
    id: int


@dataclass(frozen=True)
class ApplyResult:
    ssh_keys: list[ApplyCreated] = field(default_factory=list)
    disks: list[ApplyCreated] = field(default_factory=list)
    networks: list[ApplyCreated] = field(default_factory=list)
    vms: list[ApplyCreated] = field(default_factory=list)
    templates: list[ApplyCreated] = field(default_factory=list)


# ---------------------------------------------------------------------------
# Streaming payloads
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class BuildLogLine:
    line: str


@dataclass(frozen=True)
class BuildStepStart:
    step_index: int
    name: str
    command: str


@dataclass(frozen=True)
class BuildStepOutput:
    step_index: int
    line: str


@dataclass(frozen=True)
class BuildStepEnd:
    step_index: int
    result: str
    message: str | None = None


@dataclass(frozen=True)
class BuildBuildEnd:
    success: bool
    error_message: str | None = None
    artifact_disk_id: int | None = None


@dataclass(frozen=True)
class BuildOneResult:
    name: str
    artifact_disk_id: int | None = None
    error_message: str | None = None


@dataclass(frozen=True)
class BuildPipelineEnd:
    builds: list[BuildOneResult] = field(default_factory=list)


# ---------------------------------------------------------------------------
# Apply (declarative environment) streaming events
# ---------------------------------------------------------------------------
#
# Mirror the ``ApplyEvent`` union in ``schema/streams.capnp``. Each
# event is a frozen dataclass; the union itself is just
# ``ApplyEvent = ApplyLogLine | ApplyPhaseStart | ...`` (a type
# alias declared at the bottom of this section). Phase strings are
# one of ``"sshKeys"``, ``"disks"``, ``"networks"``, ``"vms"``,
# ``"templates"``. The stream always terminates with a single
# :class:`ApplyEnd` followed by the sink's ``end()``.


@dataclass(frozen=True)
class ApplyLogLine:
    line: str


@dataclass(frozen=True)
class ApplyPhaseStart:
    phase: str
    total: int


@dataclass(frozen=True)
class ApplyEntityStart:
    phase: str
    name: str
    kind: str  # e.g. "disk-import", "vm-create", "skip"


@dataclass(frozen=True)
class ApplyEntityEnd:
    phase: str
    name: str
    result: str
    entity_id: int  # 0 == skipped / failed before insert
    message: str | None = None


@dataclass(frozen=True)
class ApplyDownloadStart:
    name: str
    url: str


@dataclass(frozen=True)
class ApplyDownloadProgress:
    name: str
    downloaded: int
    total: int  # 0 == Content-Length unknown


@dataclass(frozen=True)
class ApplyDownloadEnd:
    name: str
    success: bool
    message: str | None = None


@dataclass(frozen=True)
class ApplyEnd:
    result: str
    task_id: int
    message: str | None = None


BuildEvent: TypeAlias = (
    BuildLogLine
    | BuildStepStart
    | BuildStepOutput
    | BuildStepEnd
    | BuildBuildEnd
    | BuildPipelineEnd
)

TaskIdEvent: TypeAlias = tuple[Literal["task_id"], int]
BuildStreamItem: TypeAlias = BuildEvent | TaskIdEvent

ApplyEvent: TypeAlias = (
    ApplyLogLine
    | ApplyPhaseStart
    | ApplyEntityStart
    | ApplyEntityEnd
    | ApplyDownloadStart
    | ApplyDownloadProgress
    | ApplyDownloadEnd
    | ApplyEnd
)

ApplyStreamItem: TypeAlias = ApplyEvent | TaskIdEvent


@dataclass(frozen=True)
class GuestAgentStatus:
    vm_id: int
    enabled: bool
    state: GuestAgentState
    last_healthcheck: datetime | None = None
    message: str | None = None


@dataclass(frozen=True)
class TaskProgressStarted:
    task_id: int
    command: str
    subsystem: str


@dataclass(frozen=True)
class TaskProgressProgress:
    task_id: int
    completed: int
    total: int | None = None
    label: str | None = None


@dataclass(frozen=True)
class TaskProgressFinished:
    task_id: int
    result: str
    message: str | None = None


TaskProgressEvent: TypeAlias = (
    TaskProgressStarted | TaskProgressProgress | TaskProgressFinished
)


@dataclass(frozen=True)
class DiskCleanupPlacement:
    node: NamedRef
    file_path: str
    status: str
    reason: str


@dataclass(frozen=True)
class DiskCleanupVersion:
    disk_image: NamedRef
    tags: list[str]
    status: str
    reason: str
    version_deleted: bool
    placements: list[DiskCleanupPlacement]


@dataclass(frozen=True)
class DiskCleanupReport:
    dry_run: bool
    versions: list[DiskCleanupVersion]
    removed_versions: int
    removed_placements: int
    failures: int
