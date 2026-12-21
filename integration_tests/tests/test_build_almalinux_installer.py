"""Install the real AlmaLinux desktop recipe, then boot its captured disk twice.

Prepare only the official media with `make image-ensure IMAGE=almalinux-10-media`.
The test must perform its own fresh installation, not reuse a prebuilt desktop.
"""

from __future__ import annotations

import shlex
import shutil
import subprocess
import tempfile
import time
import uuid
from pathlib import Path
from typing import ClassVar

import pytest
from corvus_client._sync.vm import SyncVm
from corvus_client.types import BuildPipelineEnd
from corvus_test_harness import SingleNodeCase
from corvus_test_harness.host_binary import REPO_ROOT

_RECIPE = REPO_ROOT / "yaml/almalinux-10-desktop"

_DESKTOP_PROBE = (
    "\n"
    "set -eu\n"
    "systemctl is-active qemu-guest-agent gdm\n"
    "pgrep -u corvus -x gnome-shell\n"
    "graphical_session=false\n"
    "for session in $(loginctl list-sessions --no-legend | awk '$3 == \"corvus\" {print $1}'); do\n"
    '    case $(loginctl show-session "$session" -p Type --value) in\n'
    "        wayland|x11)\n"
    '            if [ "$(loginctl show-session "$session" -p Active --value)" = yes ]; then\n'
    "                graphical_session=true\n"
    "                break\n"
    "            fi ;;\n"
    "    esac\n"
    "done\n"
    "$graphical_session\n"
    "ls -d /sys/bus/virtio/drivers/virtio_gpu/virtio*\n"
    "ls /sys/class/drm/card*/dev\n"
    "ls /sys/bus/virtio/drivers/virtio_snd/virtio*/sound/card*/id\n"
    "cat /proc/asound/cards\n"
    "export XDG_RUNTIME_DIR=/run/user/$(id -u)\n"
    "wpctl inspect @DEFAULT_AUDIO_SINK@\n"
    "pw-play /usr/share/sounds/alsa/Front_Center.wav\n"
)


def _create_answer_media(directory: Path, marker: str) -> None:
    """Build a temporary Kickstart ISO on the test host for recipe upload."""
    answer_dir = directory / "answer-media"
    answer_dir.mkdir()
    kickstart = (_RECIPE / "ks.cfg").read_text(encoding="utf-8")
    marker_path = "/var/lib/corvus/installer-complete"
    marker_line = (
        f"\n"
        f"touch {marker_path}\n"
    )
    assert kickstart.count(marker_line) == 1, "Expected one Kickstart marker command"
    kickstart = kickstart.replace(
        marker_line,
        (
            f"\n"
            f"printf '%s\\n' {shlex.quote(marker)} > {marker_path}\n"
            f"chmod 0644 {marker_path}\n"
        ),
    )
    (answer_dir / "ks.cfg").write_text(kickstart, encoding="utf-8")
    build_dir = directory / "build"
    build_dir.mkdir()
    answer_iso = build_dir / "kickstart.iso"
    iso_tool = shutil.which("mkisofs") or shutil.which("genisoimage")
    assert iso_tool, "mkisofs or genisoimage is required for answer media"
    subprocess.run(
        [iso_tool, "-R", "-J", "-V", "OEMDRV", "-o", str(answer_iso), str(answer_dir)],
        check=True,
        capture_output=True,
    )


@pytest.mark.slow
@pytest.mark.timeout(1800)
class TestBuildAlmaLinuxInstaller(SingleNodeCase):
    base_images: ClassVar[list[str]] = ["almalinux-10-dvd-iso:latest"]

    def test_unattended_desktop_installation(self) -> None:
        marker = uuid.uuid4().hex
        artifact_name = "almalinux-10-desktop-base"
        end: BuildPipelineEnd | None = None
        with tempfile.TemporaryDirectory(prefix="corvus-almalinux-") as temp_dir:
            directory = Path(temp_dir)
            _create_answer_media(directory, marker)
            pipeline_path = directory / "almalinux-10-desktop.yml"
            shutil.copyfile(_RECIPE / pipeline_path.name, pipeline_path)
            for event in self.client.build_stream(str(pipeline_path)):
                print(event, flush=True)
                if isinstance(event, BuildPipelineEnd):
                    end = event
        assert end is not None, "Pipeline did not report completion"
        assert not [build for build in end.builds if build.error_message], end
        artifacts = [build for build in end.builds if build.name == artifact_name]
        assert len(artifacts) == 1, end
        artifact = artifacts[0]
        assert artifact.artifact_disk_id is not None, artifact
        disk = self.client.disks.get(artifact.artifact_disk_id).show()
        assert disk.name == artifact_name
        assert disk.format == "qcow2" and disk.backing_image is None, disk
        placement = disk.placements
        assert len(placement) == 1
        assert placement[0].node.name == self.node.short_name
        assert placement[0].file_path.startswith(
            "/home/corvus/VMs/BaseImages/AlmaLinux/"
        )

        assert not [
            item.name
            for item in self.client.vms.list()
            if item.name.startswith("__build_")
        ]
        template = self.client.templates.get("almalinux-10-desktop")
        details = template.show()
        assert details.guest_agent and not details.cloud_init
        assert len(details.drives) == 1, "Runtime must not retain installer media"
        drive = details.drives[0]
        assert drive.clone_strategy == "overlay"
        assert drive.disk_image is not None and drive.disk_image.id == disk.id

        vm = template.instantiate("almalinux-desktop-verify")

        # Boot the VM twice to check it survives a reboot
        for boot in range(2):
            vm.start(wait=True)
            marker_result = vm.guest_exec("cat /var/lib/corvus/installer-complete")
            assert marker_result.exit_code == 0, marker_result
            assert marker_result.stdout == f"{marker}\n", marker_result
            if boot == 0:
                self._assert_installed_system(vm)
            self._assert_desktop(vm)
            if boot == 0:
                vm.stop(wait=True)

    def _assert_installed_system(self, vm: SyncVm) -> None:
        result = vm.guest_exec(
            "set -eu\n"
            ". /etc/os-release\n"
            'test "$ID" = almalinux\n'
            'test "${VERSION_ID%%.*}" = 10\n'
            'test "$(systemctl get-default)" = graphical.target\n'
            "if rpm -q cloud-init; then exit 1; fi\n"
        )
        assert result.exit_code == 0, result

    def _assert_desktop(self, vm: SyncVm) -> None:
        # QGA becomes ready before GDM and the user's PipeWire session.
        deadline = time.monotonic() + 180
        last_output = ""
        while True:
            result = vm.guest_exec(
                f"runuser -u corvus -- /bin/sh -c {shlex.quote(_DESKTOP_PROBE)}"
            )
            if result.exit_code == 0:
                return
            last_output = (
                f"exit={result.exit_code}\n"
                f"stdout={result.stdout}\n"
                f"stderr={result.stderr}"
            )
            assert time.monotonic() < deadline, f"Desktop not ready: {last_output}"
            time.sleep(2)
