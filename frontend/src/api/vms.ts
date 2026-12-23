import { apiGet, apiSend } from "./client";
import type { NamedRef } from "./refs";

export type GraphicsAdapter =
  | "virtio-vga"
  | "qxl-vga"
  | "vga"
  | "virtio-gpu-pci"
  | "virtio-vga-gl"
  | "virtio-gpu-gl-pci";

/** Subset of fields returned by `/api/vms` (list view). Mirrors
 * corvus_client.types.VmInfo. */
export type GuestAgentState =
  | "unknown"
  | "reachable"
  | "busy"
  | "unreachable"
  | "disabled"
  | "inactive";

export interface VmInfo {
  guest_agent_state: GuestAgentState;
  id: number;
  name: string;
  node: NamedRef;
  status: string;
  cpu_count: number;
  ram: bigint;
  headless: boolean;
  guest_agent: boolean;
  startup_timeout_sec: number;
  tpm: boolean;
  cloud_init: boolean;
  autostart: boolean;
  last_healthcheck: string | null;
  reboot_quirk: boolean;
  cpu_model: string;
  graphics_adapter: GraphicsAdapter;
  vsock: boolean;
  balloon: boolean;
  rng: boolean;
}

export interface DriveInfo {
  id: number;
  disk_image: NamedRef | null;
  interface: string;
  file_path: string;
  format: string;
  media: string;
  read_only: boolean;
  cache_type: string;
  discard: boolean;
}

export interface NetIfInfo {
  id: number;
  type: string;
  host_device: string;
  mac_address: string;
  model: NetworkDeviceModel;
  network: NamedRef | null;
  guest_ip_addresses: string | null;
  ip_address: string | null;
}

export interface SharedDirInfo {
  id: number;
  path: string;
  tag: string;
  cache: string;
  read_only: boolean;
  pid: number | null;
}

export interface AudioDeviceInfo {
  id: number;
  backend: "pulse" | "pipewire" | "spice";
  options: string;
  model: AudioDeviceModel;
}

export type AudioDeviceModel = "virtio-sound" | "intel-hda" | "ich9-intel-hda" | "AC97";
export type NetworkDeviceModel =
  | "virtio-net-pci"
  | "virtio-net-pci-non-transitional"
  | "virtio-net-pci-transitional"
  | "e1000";

/** Per-drive cumulative I/O counters from QEMU query-blockstats. */
export interface DriveIo {
  name: string;
  read_bytes_total: number;
  write_bytes_total: number;
  read_ops_total: number;
  write_ops_total: number;
}

/** Per-TAP cumulative throughput counters from sysfs. */
export interface NetIo {
  tap_name: string;
  rx_bytes_total: number;
  tx_bytes_total: number;
}

/** One resource-consumption sample (cumulative counters + instant
 * gauges). The agent polls every 10 s; the daemon keeps 60 samples
 * per VM. Consumers compute rates as
 * `delta(counter) / interval_millis`. */
export interface VmStats {
  sampled_at_nanos: number;
  interval_millis: number;
  cpu_jiffies_total: number;
  clk_tck: number;
  host_rss_bytes: number;
  balloon_actual_bytes: number;
  balloon_max_bytes: number;
  drives: DriveIo[];
  nets: NetIo[];
}

/** Detail view returned by `/api/vms/{id}`. Mirrors
 * corvus_client.types.VmDetails. */
export interface VmDetails extends Omit<VmInfo, "last_healthcheck"> {
  created_at: string;
  monitor_socket: string;
  serial_socket: string;
  guest_agent_socket: string;
  drives: DriveInfo[];
  net_ifs: NetIfInfo[];
  shared_dirs: SharedDirInfo[];
  audio_devices: AudioDeviceInfo[];
  description: string | null;
  spice_port: number | null;
  vsock_cid: number | null;
  last_healthcheck: string | null;
  error_message: string | null;
  last_error_at: string | null;
  stats: VmStats | null;
}

export function getVmStatsHistory(id: number, signal?: AbortSignal): Promise<VmStats[]> {
  return apiGet<VmStats[]>(`/vms/${id}/stats/history`, signal);
}

export function listVms(signal?: AbortSignal): Promise<VmInfo[]> {
  return apiGet<VmInfo[]>("/vms", signal);
}

export function getVm(id: number, signal?: AbortSignal): Promise<VmDetails> {
  return apiGet<VmDetails>(`/vms/${id}`, signal);
}

/** Body for POST /api/vms — matches python/corvus_web/routes/vms.py VmCreateBody. */
export interface VmCreateBody {
  name: string;
  node?: string | null;
  cpu_count?: number;
  ram?: bigint;
  description?: string | null;
  headless?: boolean;
  guest_agent?: boolean;
  startup_timeout_sec?: number;
  tpm?: boolean;
  cloud_init?: boolean;
  autostart?: boolean;
  reboot_quirk?: boolean;
  cpu_model?: string;
  graphics_adapter?: GraphicsAdapter;
  vsock?: boolean;
  balloon?: boolean;
  rng?: boolean;
  audio_devices?: [AudioDeviceInfo["backend"], string, AudioDeviceModel][];
}

export function addAudioDevice(
  vmId: number,
  body: Pick<AudioDeviceInfo, "backend" | "options" | "model">,
): Promise<{ audio_device_id: number }> {
  return apiSend<{ audio_device_id: number }>("POST", `/vms/${vmId}/audio-devices`, body);
}

export function editAudioDevice(
  vmId: number,
  deviceId: number,
  body: Pick<AudioDeviceInfo, "backend" | "options" | "model">,
): Promise<{ status: string }> {
  return apiSend<{ status: string }>("PUT", `/vms/${vmId}/audio-devices/${deviceId}`, body);
}

export function removeAudioDevice(vmId: number, deviceId: number): Promise<{ status: string }> {
  return apiSend<{ status: string }>("DELETE", `/vms/${vmId}/audio-devices/${deviceId}`);
}

export function createVm(body: VmCreateBody): Promise<VmDetails> {
  return apiSend<VmDetails>("POST", "/vms", body);
}

// ---- attach / detach -----------------------------------------------------

export interface DriveAttachBody {
  disk_ref: string;
  interface?: string | null;
  media?: string | null;
  read_only?: boolean;
  cache_type?: string | null;
  discard?: boolean;
}

export function attachDrive(vmId: number, body: DriveAttachBody): Promise<{ drive_id: number }> {
  return apiSend<{ drive_id: number }>("POST", `/vms/${vmId}/drives`, body);
}

export function detachDrive(vmId: number, driveId: number): Promise<{ status: string }> {
  return apiSend<{ status: string }>("DELETE", `/vms/${vmId}/drives/${driveId}`);
}

export interface NetIfAddBody {
  type?: string | null;
  host_device?: string | null;
  mac_address?: string | null;
  network_ref?: string | null;
  model?: NetworkDeviceModel;
}

export function addNetIf(vmId: number, body: NetIfAddBody): Promise<{ net_if_id: number }> {
  return apiSend<{ net_if_id: number }>("POST", `/vms/${vmId}/net-ifs`, body);
}

export function editNetIf(
  vmId: number,
  netIfId: number,
  model: NetworkDeviceModel,
): Promise<{ status: string }> {
  return apiSend<{ status: string }>("PUT", `/vms/${vmId}/net-ifs/${netIfId}`, { model });
}

export function removeNetIf(vmId: number, netIfId: number): Promise<{ status: string }> {
  return apiSend<{ status: string }>("DELETE", `/vms/${vmId}/net-ifs/${netIfId}`);
}

/** Mirrors corvus_client.types.SshKeyInfo (subset surfaced on /api/vms/{id}/ssh-keys). */
export interface VmSshKey {
  id: number;
  name: string;
  public_key: string;
  created_at: string;
}

export function listVmSshKeys(vmId: number, signal?: AbortSignal): Promise<VmSshKey[]> {
  return apiGet<VmSshKey[]>(`/vms/${vmId}/ssh-keys`, signal);
}

export function attachVmSshKey(vmId: number, keyRef: string): Promise<{ status: string }> {
  return apiSend<{ status: string }>("POST", `/vms/${vmId}/ssh-keys`, { key_ref: keyRef });
}

export function detachVmSshKey(vmId: number, keyRef: string): Promise<{ status: string }> {
  return apiSend<{ status: string }>(
    "DELETE",
    `/vms/${vmId}/ssh-keys/${encodeURIComponent(keyRef)}`,
  );
}

export type VmAction = "start" | "stop" | "pause" | "reset" | "save" | "send-ctrl-alt-del";

export function vmAction(id: number, action: VmAction): Promise<{ status: string }> {
  return apiSend<{ status: string }>("POST", `/vms/${id}/${action}`);
}

export function deleteVm(id: number, keepDisks = false): Promise<{ status: string }> {
  const qs = keepDisks ? "?keep_disks=true" : "";
  return apiSend<{ status: string }>("DELETE", `/vms/${id}${qs}`);
}

// ---- SPICE console -------------------------------------------------------

export interface SpiceSession {
  session_id: string;
  password: string;
  ttl_seconds: number;
}

/** Mint a single-use SPICE console session. The daemon pushes a fresh
 * random password to QEMU via QMP and returns it here; the same call
 * stashes host:port server-side under ``session_id`` for the WS to
 * consume. */
export function createSpiceSession(vmId: number): Promise<SpiceSession> {
  return apiSend<SpiceSession>("POST", `/vms/${vmId}/spice`);
}
