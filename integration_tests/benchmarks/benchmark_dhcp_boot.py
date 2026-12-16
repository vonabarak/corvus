"""Opt-in DHCP boot benchmark. Run this file explicitly with pytest."""

from __future__ import annotations

import base64
import csv
import json
import os
import re
import shlex
import shutil
import statistics
import subprocess
import tempfile
import threading
import time
from collections.abc import Callable
from concurrent.futures import ThreadPoolExecutor
from contextlib import nullcontext
from datetime import datetime, timezone
from pathlib import Path

import pytest
from corvus_client.exceptions import CorvusError
from corvus_test_harness.base_images import (
    GUEST_BASE_IMAGES_PATH,
    HOST_BASE_IMAGES_DIR,
)
from corvus_test_harness.cases import SingleNodeCase
from corvus_test_harness.vm import Vm, _NetIfOptions
from tests.test_networking_managed import _bridge_name, _network

HERE = Path(__file__).resolve().parent
TRACE = "/run/corvus-dhcp-bench"
FILTER = "arp or icmp or (udp and (port 67 or 68))"
READINESS = {
    "qemu_started",
    "qga_first_ping",
    "qga_command",
    "vsock_ssh",
    "corvus_ipv4",
}
GUEST_EVENTS = {
    "kernel_boot_estimate",
    "service-enter",
    "client-start",
    "service-return",
    "carrier_up",
    "link_up",
    "dhcp_discover",
    "dhcp_offer",
    "dhcp_request",
    "dhcp_ack",
    "arp_probe",
    "ipv4_added",
    "default_route",
    "dns",
}
BRIDGE_EVENTS = {"bridge_discover", "bridge_offer", "bridge_request", "bridge_ack"}


def _instrument(source: Path, directory: Path) -> Path:
    """Build a disposable disk and bundle the host capture tool with its loader."""
    bundle = directory / "corvus-dhcp-bench"
    bundle.mkdir()
    binary = shutil.which("tcpdump")
    assert binary, "tcpdump is required on the test host"
    shutil.copy2(binary, bundle / "tcpdump")
    dependencies = subprocess.check_output(["ldd", binary], text=True)
    for library in re.findall(r"(/[\w./+\-]+) \(0x", dependencies):
        shutil.copy2(library, bundle / Path(library).name)
    loader = next(bundle.glob("ld-linux*.so.*")).name
    launcher = bundle / "capture"
    launcher.write_text(
        "#!/bin/sh\n"
        "root=${0%/*}\n"
        f'exec "$root/{loader}" --library-path "$root" "$root/tcpdump" "$@"\n'
    )
    launcher.chmod(0o755)
    image = directory / "instrumented.qcow2"
    subprocess.run(["qemu-img", "convert", "-O", "qcow2", source, image], check=True)
    shutil.copyfile(HERE / "dhcp-openrc.sh", bundle / "dhcp-openrc.sh")
    subprocess.run(
        [
            "guestfish",
            "-a",
            image,
            "-m",
            "/dev/sda3",
            "mkdir-p",
            "/opt",
            ":",
            "copy-in",
            bundle,
            "/opt",
            ":",
            "write-append",
            "/etc/conf.d/dhcpcd",
            (
                "\n"
                ". /opt/corvus-dhcp-bench/dhcp-openrc.sh\n"
            ),
        ],
        check=True,
    )
    return image


def _clock(read_clock: Callable[[], str | bytes]) -> tuple[float, float]:
    """Map remote epoch time to controller monotonic time using the best RTT."""
    samples = []
    for _ in range(5):
        before = time.monotonic()
        remote = float(read_clock().strip())
        after = time.monotonic()
        samples.append(((after - before) / 2, (after + before) / 2 - remote))
    return min(samples)


def _decode_capture(
    path: Path,
    offset: float,
    add: Callable[[str, float, str], None],
    *,
    bridge: bool = False,
) -> None:
    decoded = subprocess.check_output(
        ["tcpdump", "-nn", "-tt", "-vv", "-r", path],
        stderr=subprocess.DEVNULL,
        text=True,
    )
    path.with_suffix(".txt").write_text(decoded)
    for packet in re.split(r"(?m)(?=^\d+\.\d+ )", decoded):
        stamp = re.match(r"(\d+\.\d+) ", packet)
        if not stamp:
            continue
        kind = re.search(
            r"DHCP-Message (?:Option 53|\(53\)), length \d+: (\w+)", packet
        )
        xid = re.search(r"xid (0x[0-9a-f]+)", packet)
        if kind:
            add(
                ("bridge_" if bridge else "dhcp_") + kind[1].lower(),
                float(stamp[1]) + offset,
                xid[1] if xid else "",
            )
        elif re.search(r"ARP, .*?Request who-has .* tell 0\.0\.0\.0", packet):
            add(
                "bridge_arp_probe" if bridge else "arp_probe",
                float(stamp[1]) + offset,
                packet.strip(),
            )
        elif bridge and "ICMP echo request" in packet:
            add("bridge_ping", float(stamp[1]) + offset, packet.strip())


class TestDhcpBootBenchmark(SingleNodeCase):
    def _measure(
        self,
        vm: Vm,
        output: Path,
        bridge: str | None,
        capture: str,
        *,
        instrumented: bool,
        no_dhcp: bool,
    ) -> dict[str, float]:
        output.mkdir()
        cap = vm.cap
        vm_id = cap.show().id
        stop = threading.Event()
        events: list[tuple[float, str, str]] = []

        def add(event: str, timestamp: float, detail: str = "") -> None:
            events.append((timestamp, event, detail))

        node_error, node_offset = _clock(lambda: self.node.run("date +%s.%N").stdout)

        def observe(event: str, probe: Callable[[], str | None]) -> None:
            while not stop.is_set():
                try:
                    detail = probe()
                    if detail is not None:
                        add(event, time.monotonic(), detail)
                        return
                except (CorvusError, RuntimeError, subprocess.TimeoutExpired):
                    pass
                stop.wait(0.25)

        def ssh_probe() -> str | None:
            with self.vm_shell(cap) as shell:
                result = shell.run("true", check=False, timeout_sec=2)
                return "" if result.exit_code == 0 else None

        def qga_probe() -> str | None:
            result = cap.guest_exec("/bin/true")
            return "" if result.exit_code == 0 else None

        def ip_probe() -> str | None:
            return next(
                (
                    nic.guest_ip_addresses
                    for nic in cap.list_net_ifs()
                    if re.search(
                        r"\b\d+\.\d+\.\d+\.\d+/\d+\b", nic.guest_ip_addresses or ""
                    )
                ),
                None,
            )

        try:
            if bridge and instrumented:
                # Save on the node's writable storage, then stream to the controller.
                command = (
                    f"{shlex.quote(capture)} -i {bridge} -Z root -n -U "
                    f"-w /tmp/dhcp-bench-{vm_id}.pcap {shlex.quote(FILTER)}"
                )
                self.node.run(
                    f"sudo sh -c {shlex.quote(command + f' >/tmp/dhcp-bench-{vm_id}.log 2>&1 & echo $! >/tmp/dhcp-bench-{vm_id}.pid')}"
                )
                self.node.run(
                    f"for i in $(seq 1 50); do grep -q 'listening on' /tmp/dhcp-bench-{vm_id}.log && exit 0; sleep .1; done; exit 1"
                )

            # Subscribe immediately after sending start; waiting for QGA would
            # serialize the SSH and IP observations behind the agent.
            start = time.monotonic()
            add("start_request", start)
            cap.start(wait=False)
            with ThreadPoolExecutor(max_workers=3) as executor:
                futures = [
                    executor.submit(observe, event, probe)
                    for event, probe in (
                        ("qga_command", qga_probe),
                        ("vsock_ssh", ssh_probe),
                        ("corvus_ipv4", ip_probe),
                    )
                ]
                try:
                    while time.monotonic() - start < 60:
                        if not no_dhcp and all(future.done() for future in futures):
                            break
                        time.sleep(0.25)
                finally:
                    stop.set()
                for future in futures:
                    future.result()

            if instrumented and any(event == "vsock_ssh" for _, event, _ in events):
                with self.vm_shell(cap) as shell:
                    guest_error, guest_offset = _clock(
                        lambda: shell.run("date +%s.%N").stdout
                    )
                    shell.run(f"doas kill -INT $(cat {TRACE}/capture.pid)", check=False)
                    script = (
                        f"cd {TRACE} || exit; "
                        'for file in *; do printf "%s " "$file"; '
                        'base64 -w 0 "$file" || exit; echo; done'
                    )
                    dump = shell.run(f"doas sh -c {shlex.quote(script)}")
                    for line in dump.stdout.splitlines():
                        name, _, encoded = line.partition(" ")
                        (output / Path(name).name).write_bytes(
                            base64.b64decode(encoded)
                        )
                if (output / "guest.pcap").exists():
                    _decode_capture(output / "guest.pcap", guest_offset, add)
                for name in ("service-enter", "client-start", "service-return", "dns"):
                    if (output / name).exists():
                        add(name, float((output / name).read_text()) + guest_offset)
                if (output / "uptime").exists():
                    entered = float((output / "service-enter").read_text())
                    uptime = float((output / "uptime").read_text().split()[0])
                    add("kernel_boot_estimate", entered - uptime + guest_offset)
                netlink = output / "netlink"
                if netlink.exists():
                    stamp = None
                    for line in netlink.read_text().splitlines():
                        if line.startswith("Timestamp: "):
                            value, microseconds, _ = line.removeprefix(
                                "Timestamp: "
                            ).rsplit(maxsplit=2)
                            stamp = (
                                datetime.strptime(value, "%a %b %d %H:%M:%S %Y")
                                .replace(tzinfo=timezone.utc)
                                .timestamp()
                                + int(microseconds) / 1_000_000
                                + guest_offset
                            )
                        elif stamp is not None:
                            if re.search(r"\beth0\b.*LOWER_UP", line):
                                add("carrier_up", stamp, line)
                            if re.search(r"\beth0\b.*[<,]UP[,>]", line):
                                add("link_up", stamp, line)
                            if re.search(r"\beth0\b\s+inet ", line):
                                add("ipv4_added", stamp, line)
                            elif (
                                re.match(r"default via \d+\.", line)
                                and "dev eth0" in line
                            ):
                                add("default_route", stamp, line)
                (output / "clock.json").write_text(
                    json.dumps(
                        {"guest_half_rtt_s": guest_error, "node_half_rtt_s": node_error}
                    )
                )
        finally:
            if bridge and instrumented:
                self.node.run(
                    f"sudo kill -INT $(cat /tmp/dhcp-bench-{vm_id}.pid)", check=False
                )
                result = self.node.run(
                    f"sudo cat /tmp/dhcp-bench-{vm_id}.pcap", check=False
                )
                self.node.run(
                    f"sudo rm -f /tmp/dhcp-bench-{vm_id}.pid /tmp/dhcp-bench-{vm_id}.pcap /tmp/dhcp-bench-{vm_id}.log",
                    check=False,
                )
                if result.returncode == 0:
                    (output / "bridge.pcap").write_bytes(result.stdout)
                    _decode_capture(
                        output / "bridge.pcap", node_offset, add, bridge=True
                    )

        journal = self.node.run(
            "sudo -n journalctl _SYSTEMD_USER_UNIT=corvus-nodeagent.service _UID=$(id -u) -o json --no-pager"
        ).stdout
        for entry_line in journal.splitlines():
            entry = json.loads(entry_line)
            message = entry.get("MESSAGE", "")
            timestamp = int(entry["__REALTIME_TIMESTAMP"]) / 1_000_000 + node_offset
            if timestamp < start - node_error:
                continue
            if f"vm-{vm_id}: QEMU started pid=" in message:
                add("qemu_started", timestamp)
            if "qga event=startup_ready " in message and f" vm_id={vm_id} " in message:
                add("qga_first_ping", timestamp)

        with (output / "events.csv").open("w", newline="") as stream:
            writer = csv.writer(stream)
            writer.writerow(("seconds_since_request", "event", "detail"))
            writer.writerows(
                (round(stamp - start, 6), event, detail)
                for stamp, event, detail in sorted(events)
            )
        timings: dict[str, float] = {}
        for stamp, event, _ in sorted(events):
            timings.setdefault(event, stamp - start)
        for first, second in (
            ("qemu_started", "kernel_boot_estimate"),
            ("kernel_boot_estimate", "service-enter"),
            ("service-enter", "service-return"),
            ("client-start", "dhcp_discover"),
            ("carrier_up", "dhcp_discover"),
            ("dhcp_discover", "dhcp_offer"),
            ("dhcp_offer", "dhcp_request"),
            ("dhcp_request", "dhcp_ack"),
            ("bridge_discover", "bridge_offer"),
            ("bridge_request", "bridge_ack"),
            ("dhcp_ack", "arp_probe"),
            ("arp_probe", "ipv4_added"),
            ("dhcp_ack", "ipv4_added"),
            ("ipv4_added", "default_route"),
            ("ipv4_added", "dns"),
            ("ipv4_added", "corvus_ipv4"),
            ("service-return", "qga_first_ping"),
            ("service-return", "vsock_ssh"),
        ):
            if (
                first in timings
                and second in timings
                and timings[first] <= timings[second]
            ):
                timings[f"{first} → {second}"] = timings[second] - timings[first]
        return timings

    @pytest.mark.timeout(3600)
    def test_measure_dhcp_boot(self, tmp_path: Path) -> None:
        count = int(os.environ.get("CORVUS_DHCP_BOOT_COUNT", "10"))
        assert count > 0
        output = Path(
            os.environ.get("CORVUS_DHCP_BOOT_OUTPUT", str(tmp_path / "results"))
        )
        output.mkdir(parents=True, exist_ok=False)
        print(f"DHCP benchmark results: {output}", flush=True)
        source = self.registered_base_image("corvus-test-vm:latest").image
        (output / "run.json").write_text(
            json.dumps(
                {"repetitions": count, "source_image": str(source.host_path)},
                indent=2,
            )
            + "\n"
        )
        measurements = []
        with tempfile.TemporaryDirectory(
            prefix="dhcp-bench-", dir=HOST_BASE_IMAGES_DIR
        ) as temporary:
            directory = Path(temporary)
            directory.chmod(0o755)
            image = _instrument(source.host_path, directory)
            shared = GUEST_BASE_IMAGES_PATH / directory.name
            capture = str(shared / "corvus-dhcp-bench/capture")
            instrumented_disk = (
                self.client.disks.register(
                    "dhcp-bench-image", str(shared / image.name), format="qcow2"
                )
                .show()
                .id
            )
            for scenario, runs, instrumented in (
                ("slirp", count, True),
                ("managed", count, True),
                ("no-dhcp", min(5, count), True),
                ("slirp-control", min(3, count), False),
                ("managed-control", min(3, count), False),
            ):
                managed = scenario.startswith("managed") or scenario == "no-dhcp"
                network = (
                    _network(
                        lambda: self.client,
                        scenario,
                        "10.50.0.0/24",
                        dhcp=managed,
                        dns_servers=["10.50.0.1"],
                    )
                    if managed
                    else nullcontext()
                )
                with network as nw:
                    bridge = _bridge_name(nw.show().id) if nw else None
                    no_dhcp = scenario == "no-dhcp"

                    class BenchVm(Vm):
                        backing_override = instrumented_disk if instrumented else None
                        start_on_enter = False
                        network_ref = scenario if nw is not None else None

                        def _backing_disk(self) -> int | str:
                            if self.backing_override is not None:
                                return self.backing_override
                            return super()._backing_disk()

                        def _net_ifs(self) -> list[_NetIfOptions]:
                            if self.network_ref is not None:
                                return [
                                    {
                                        "type": "managed",
                                        "network_ref": self.network_ref,
                                    }
                                ]
                            return [{"type": "user"}]

                    # VM owns the disposable per-run overlay. Delay the first
                    # start so packet capture and the timers can be armed.
                    for index in range(runs):
                        with BenchVm(self) as vm:
                            if no_dhcp and index == 0:
                                assert nw is not None
                                result = self._measure(
                                    vm,
                                    output / "no-dhcp-seed",
                                    bridge,
                                    capture,
                                    instrumented=True,
                                    no_dhcp=False,
                                )
                                assert "dhcp_ack" in result, (
                                    "Could not seed a DHCP lease"
                                )
                                vm.cap.stop(wait=True)
                                nw.stop(force=True)
                                nw.edit(dhcp=False)
                                nw.start()
                            phases: tuple[str, ...] = ("cold",)
                            if instrumented and not no_dhcp:
                                phases = ("cold", "warm")
                            elif no_dhcp and index == 0:
                                phases = ("warm",)
                            for phase in phases:
                                result = self._measure(
                                    vm,
                                    output / f"{scenario}-{index + 1:02}-{phase}",
                                    bridge,
                                    capture,
                                    instrumented=instrumented,
                                    no_dhcp=no_dhcp,
                                )
                                measurements.append((scenario, phase, result))
                                vm.cap.stop(wait=True)
        with (output / "summary.csv").open("w", newline="") as stream:
            writer = csv.writer(stream)
            writer.writerow(
                (
                    "scenario",
                    "boot",
                    "stage",
                    "observations",
                    "missing",
                    "min_s",
                    "median_s",
                    "max_s",
                )
            )
            for scenario, phase, _ in dict.fromkeys(
                (scenario, phase, None) for scenario, phase, _ in measurements
            ):
                group = [
                    row
                    for name, boot, row in measurements
                    if (name, boot) == (scenario, phase)
                ]
                stages = READINESS.union(*group)
                if not scenario.endswith("-control"):
                    stages.update(GUEST_EVENTS)
                    if scenario != "slirp":
                        stages.update(BRIDGE_EVENTS)
                for stage in sorted(stages):
                    values = [row[stage] for row in group if stage in row]
                    writer.writerow(
                        (
                            scenario,
                            phase,
                            stage,
                            len(values),
                            len(group) - len(values),
                            min(values) if values else "",
                            statistics.median(values) if values else "",
                            max(values) if values else "",
                        )
                    )
