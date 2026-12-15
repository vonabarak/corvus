# Disk images used by integration tests

The table lists the additional images each test consumes. It omits
`corvus-test-node`, `corvus-test-vm`, routine scratch disks and overlays,
and cloud-init seed media. Shared images are requested by the exact selectors
shown in the table. Class setup registers every image declared by the class,
including when pytest selects only one method.
`ovmf-code` and `ovmf-vars` come from the test node’s installed firmware.
See [Required Images](README.md#required-images) for fixture setup.

| Test | Additional pre-existing images | Use |
| --- | --- | --- |
| [`TestApply::test_deploys_ssh_key_via_cloud_init`](tests/test_apply.py#L157) | `gentoo-glibc-systemd-headless-cloudinit:stable` | Boots a VM with an injected SSH key. |
| [`TestApply::test_custom_cloud_init_creates_deployer_user`](tests/test_apply.py#L237) | `gentoo-glibc-systemd-headless-cloudinit:stable` | Boots a VM with custom cloud-init user data. |
| [`TestBuildAlmaLinuxInstaller::test_unattended_desktop_installation`](tests/test_build_almalinux_installer.py#L86) | `almalinux-10-dvd-iso:latest` | Generates a Kickstart ISO, installs a desktop disk, and boots the captured disk twice. |
| [`TestBuildInstaller::test_installer_strategy_roundtrip`](tests/test_build_installer.py#L67) | `corvus-test-installer-iso:latest` | Generates a marker ISO and reads back the marker from the captured installer disk. |
| [`TestBuildPipeline::test_builds_alpine_test_vm_image`](tests/test_build_pipeline.py#L421) | `debian-generic:12`, `ovmf-code`, `ovmf-vars` | Boots the Debian builder and publishes a per-run Alpine image. |
| [`TestCloudInit::test_alpine`](tests/test_cloud_init.py#L132) | `alpine:3.21` | Boots the Alpine cloud image. |
| [`TestCloudInit::test_almalinux`](tests/test_cloud_init.py#L139) | `almalinux:10` | Boots the AlmaLinux cloud image. |
| [`TestCloudInit::test_ubuntu`](tests/test_cloud_init.py#L146) | `ubuntu-server:26.04` | Boots the Ubuntu cloud image. |
| [`TestCloudInit::test_debian`](tests/test_cloud_init.py#L153) | `debian-generic:12` | Boots the Debian cloud image. |
| [`TestCloudInit::test_freebsd`](tests/test_cloud_init.py#L160) | `freebsd:15` | Boots the FreeBSD cloud image. |
| [`TestCloudInit::test_gentoo`](tests/test_cloud_init.py#L171) | `gentoo-glibc-systemd-headless-cloudinit:stable` | Boots the Gentoo cloud-init image. |
| [`TestCloudInit::test_multiple_ssh_keys`](tests/test_cloud_init.py#L184) | `gentoo-glibc-systemd-headless-cloudinit:stable` | Boots a VM with multiple injected SSH keys. |
| [`TestCloudInit::test_custom_user_data_with_ssh_injection`](tests/test_cloud_init.py#L304) | `gentoo-glibc-systemd-headless-cloudinit:stable` | Boots a VM with custom user data and injected SSH keys. |
| [`TestVmBootBasics::test_uefi_vm_lists_efi_boot_entries`](tests/test_vm_lifecycle.py#L524) | `ovmf-code`, `ovmf-vars` | Attaches per-VM firmware overlays for UEFI boot. |
| [`TestWindows::test_lifecycle_cloud_init_and_shared_directory`](tests/test_windows.py#L192) | `windows-server-2025-eval:latest`, `ovmf-code`, `ovmf-vars` | Boots the Windows Server 2025 guest with UEFI firmware. |
| [`TestWindows::test_guest_file_binary_round_trip`](tests/test_windows.py#L413) | `windows-server-2025-eval:latest`, `ovmf-code`, `ovmf-vars` | Boots the Windows guest and exercises guest file I/O. |
| All other tests in `integration_tests/tests/` | None | |
