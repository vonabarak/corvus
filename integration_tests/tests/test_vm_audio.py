"""Boot each audio backend and verify its PCI card inside the guest."""

from __future__ import annotations

import secrets
import sys
from contextlib import suppress

import pytest
from corvus_test_harness import SingleNodeCase
from corvus_test_harness.cases import state_for


class TestVmAudio(SingleNodeCase):
    @pytest.fixture(scope="class")
    @classmethod
    def pulse_audio_options(cls, _class_topology: object) -> str:
        topology = state_for(cls).topology
        if topology is None:
            pytest.skip("class topology not initialised; upstream fixture failed")
        node = topology.nodes[0]
        uid = node.run("id -u").stdout.decode().strip()
        runtime_dir = f"/run/user/{uid}"
        env = (
            f"env XDG_RUNTIME_DIR={runtime_dir} "
            f"DBUS_SESSION_BUS_ADDRESS=unix:path={runtime_dir}/bus"
        )
        systemctl = f"{env} systemctl --user"
        units = [
            "pipewire.socket",
            "pipewire.service",
            "wireplumber.service",
            "pipewire-pulse.socket",
            "pipewire-pulse.service",
        ]
        unit_names = " ".join(units)
        link = "/run/corvus/pipewire-0"

        def wait_for(probe: str, description: str, attempts: int = 50) -> None:
            ready = node.run(
                f"for i in $(seq 1 {attempts}); do {probe} && exit 0; sleep 0.1; done; exit 1",
                check=False,
            )
            assert ready.returncode == 0, f"{description}: {ready.stderr.decode()}"

        def diagnostics() -> str:
            matches = " ".join(f"_SYSTEMD_USER_UNIT={unit}" for unit in units)
            result = node.run(
                f"{systemctl} --no-pager status {unit_names}; "
                f"sudo -n journalctl -b --no-pager -n 100 _UID={uid} {matches}; "
                f"sudo -n journalctl -b --no-pager -n 30 -u user@{uid}.service",
                check=False,
            )
            return (result.stdout + result.stderr).decode(errors="replace")

        try:
            node.run("sudo -n loginctl enable-linger corvus")
            wait_for(
                f"test -S {runtime_dir}/bus",
                "corvus user bus did not appear",
                attempts=300,
            )
            node.run(f"{systemctl} start {unit_names}")

            node.run(f"ln -sT {runtime_dir}/pipewire-0 {link}")
            wait_for(
                "PIPEWIRE_RUNTIME_DIR=/run/corvus timeout 1s pw-cli info 0 >/dev/null",
                "PipeWire did not respond at the QEMU socket",
            )

            # WirePlumber links QEMU's streams to the sink and its monitor.
            pulse_socket = f"{runtime_dir}/pulse/native"
            sink = "corvus_test"
            source = f"{sink}.monitor"
            pactl = f"timeout 1s pactl --server=unix:{pulse_socket}"
            wait_for(f"{pactl} info >/dev/null", "PulseAudio did not respond")
            node.run(f"{pactl} load-module module-null-sink sink_name={sink}")
            wait_for(
                f"{pactl} list short sinks | cut -f2 | grep -Fxq {sink} && "
                f"{pactl} list short sources | cut -f2 | grep -Fxq {source}",
                "PulseAudio did not expose the test sink and its monitor",
            )
            return f"server=unix:{pulse_socket},out.name={sink},in.name={source}"
        except Exception:
            with suppress(Exception):
                print(diagnostics(), file=sys.stderr)
            raise

    @pytest.mark.parametrize(
        ("backend", "model", "pci_id"),
        [
            ("pipewire", "virtio-sound", "1af4:1059"),
            ("pulse", "virtio-sound", "1af4:1059"),
            ("spice", "virtio-sound", "1af4:1059"),
            ("spice", "ich9-intel-hda", "8086:293e"),
        ],
    )
    def test_audio_card_is_visible_in_guest(
        self, backend: str, model: str, pci_id: str, pulse_audio_options: str
    ) -> None:
        qemu_backend = "pa" if backend == "pulse" else backend
        available = self.node.run("qemu-system-x86_64 -audiodev help").stdout.decode()
        assert qemu_backend in available.splitlines(), (
            f"QEMU lacks the {qemu_backend} audio driver; rebuild the test node with `make image-rebuild IMAGE=corvus-test-node`"
        )

        options = pulse_audio_options if backend == "pulse" else ""
        name = f"corvus-it-audio-{backend}-{model}-{secrets.token_hex(3)}"
        self.client.disks.create_overlay(name, "corvus-test-vm:latest", ephemeral=True)
        vm = self.client.vms.create(
            name,
            cpu_count=2,
            ram=1073741824,
            headless=backend != "spice",
            guest_agent=True,
            audio_devices=[(backend, options, model)],
        )
        vm.attach_disk(name, interface="virtio")
        vm.start(wait=True)

        result = vm.guest_exec("/usr/bin/lspci -n")
        assert result.exit_code == 0, result.stderr
        assert any(pci_id in line for line in result.stdout.splitlines()), (
                f"{model} card missing from guest lspci:\n"
                f"{result.stdout}"
            )

        if backend == "pulse":
            # Exercise QEMU shutdown while the PulseAudio streams are connected.
            vm.reset()
            self.wait_for_vm_status(vm, "stopped")
