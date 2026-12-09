# Image builds

Every image recipe owns a Makefile in its `yaml/` directory. The root Makefile
only forwards image commands to `yaml/Makefile`. Build every managed image
with `make images`, remove local intermediates with `make images-clean`, or publish new versions with
`make images-rebuild`. The commands below select one image:

```sh
make image-list
make image IMAGE=corvus-test-node
make image-ensure IMAGE=corvus-test-node
make image-check IMAGE=corvus-test-node
make image-clean IMAGE=corvus-test-node
make image-rebuild IMAGE=corvus-test-node
make image-cache-clean IMAGE=installer
```

Normal builds of managed images use conditional `update`. Imports reuse
verified source identities when upstream checksums match. Derived images skip
when the recipe and resolved source versions match their stored metadata;
changed imports or rebuilt dependencies cause their consumers to rebuild.
`image-rebuild` always uses `overwrite`.
Existing versions, backing files, overlays, VMs, and templates remain usable.
Unqualified image selectors resolve the current `latest`; templates are updated
in place so subsequent VM creation uses it. Already-created disks keep their
original backing version.

Converted YAML recipes default `image_if_exists` to `update`; Make passes
`skip` for ensure operations. Uploaded installation and answer media reuse
verified SHA-256 identities when the file bytes and disk format match. The Python build
API expands declared defaults before submission too. For recipes with required
variables, set their values in the YAML `vars` mapping before calling the Python
API.

`image-ensure` checks the declared disks and templates, creates missing outputs
with `skip`, and reuses existing versions. Ensure operations use this target
for dependencies too. Normal builds refresh the upstream chain with `update`;
forced builds propagate `overwrite`. Aggregate builds prepare shared dependencies
once before evaluating their consumers.
`images-ensure` ensures all recipes.
Operational errors stop the build; only a missing-resource response triggers
publication. `image-check` checks every declared output without publishing.

`image-clean` removes only local `build/` intermediates. `image-cache-clean`
removes reusable download caches where declared. Published resources, runtime
VMs, writable disks, SSH keys, and caches survive ordinary cleanup.

Corvus imports the reusable builders, headless disks, and shared
`corvus-test-node-base` from [gentoo-rescue](https://github.com/vonabarak/gentoo-rescue).
Each import resolves the published SHA-256 manifest and reuses the registered
disk when the checksum matches. Headless imports also register BIOS and UEFI
runtime templates.

```sh
make image IMAGE=gentoo-glibc-systemd-headless-cloudinit
make image IMAGE=corvus-test-node
make image IMAGE=corvus-test-vm
```

The test node prepares the glibc builder and shared node base. The test VM
prepares the musl builder and minimal base. Derived builds skip when stored
metadata matches the recipe and resolved source versions.
See [build metadata comparison](image-builds.md#how-update-compares-metadata).

Both headless image flavors support BIOS and UEFI boot. The
`gentoo-glibc-systemd-headless-uefi` and `gentoo-glibc-systemd-headless-cloudinit-uefi` templates share the
same OS images as their respective BIOS templates and use independent clones
of the registered `ovmf-vars` firmware image alongside read-only `ovmf-code`.
Each OS disk uses GPT: partition 1 is a 1 MiB BIOS boot partition, partition 2
is a 512 MiB FAT32 EFI System Partition mounted at `/boot/efi`, and partition 3
is the ext4 root filesystem occupying the remaining space. Cloud-init grows
partition 3 and its filesystem when the virtual disk is enlarged. GRUB is
installed for both firmware types, with an EFI fallback executable that does
not require preconfigured firmware boot entries.

Use `make image IMAGE=gentoo-musl-openrc-headless` to import the plain musl
disk, or `IMAGE=gentoo-musl-openrc-headless-cloudinit` for the NoCloud variant.
The matching native builder is available under
`IMAGE=gentoo-musl-openrc-builder`.

`gentoo-musl-openrc-headless` contains OpenRC/sysvinit, DHCP networking, DNS and CA support,
OpenSSH, a system logger, and QEMU guest agent. Root starts locked and there is
no preset SSH credential; provision users and keys through the guest agent or
use the cloud-init flavor. `gentoo-musl-openrc-headless-cloudinit` adds NoCloud
cloud-init in an offline overlay. Its distribution default user is
`gentoo`; Corvus-generated user-data can override this. Inject SSH keys through
NoCloud or the template. Networking stays under dhcpcd
(DHCP); cloud-init network rendering is disabled because it has no dhcpcd
renderer. Both flavors retain package records, licenses, documentation, and
development files, clean build residue, and use the same kernel configuration
and dual BIOS/UEFI GPT layout as the glibc image. Their BIOS templates use the
image names; UEFI templates add
`-uefi`. Runtime defaults are 1 vCPU, 512 MiB RAM, and a 4 GiB virtual disk.
The cloud-init flavor grows root partition 3 when the disk is enlarged. musl
provides UTF-8 without glibc's `locale-gen`; the locale-generation module is
disabled. The Gentoo cloud-init backend calls OpenRC's `rc-service` directly.

To compare footprint, build current `gentoo-glibc-systemd-headless` and `gentoo-musl-openrc-headless` with the
same kernel, boot both at 512 MiB with identical disks and no user workload,
and wait for startup services to settle. Record allocated image bytes on the
storage node (`du -B1`), root filesystem usage (`df -B1 /`), and
`MemTotal - MemAvailable` from `/proc/meminfo`; repeat for both cloud-init
flavors after `cloud-init status --wait`. Virtual disk capacity alone does not
measure image footprint. Check BIOS and UEFI boot, guest-agent access, DHCP/DNS,
SSH key provisioning, and cloud-init disk growth before using the images.
Build-time RAM remains 8 GiB, separate from the runtime target.

A local smoke test on 2026-10-30, before musl installed `@system` and the shared
extras, recorded these settled base-image measurements using 1 vCPU, 512 MiB RAM,
and kernel `6.18.57-gentoo-corvus`:

| Image | Allocated qcow2 | Root filesystem used | RAM used |
|---|---:|---:|---:|
| `gentoo-glibc-systemd-headless` | 1453.0 MiB | 1303.2 MiB | 58.6 MiB |
| `gentoo-musl-openrc-headless` | 358.0 MiB | 236.7 MiB | 48.1 MiB |

These historical observations do not describe the current musl package policy
and are not size limits. The existing regular image had a
20 GiB virtual disk and musl had 4 GiB, so filesystem metadata also differs.

Build-time Portage caches and package selection are managed in gentoo-rescue.
Its `corvus-test-node-full` recipe builds the development image and registers
its Cloud-init runtime template.

## Import ownership

Managed image builds use dedicated import recipes, with one owning declaration
for each source image or installation medium. Keep its download URL, checksum,
storage settings, and import policy there. Derivative build YAML consumes the
registered image; its Makefile prepares dependencies before invoking the build
and propagates the selected image policy. Presence-only `ensure` fills missing
outputs, while update and forced builds evaluate or refresh upstream images.

This gives shared inputs one source of truth and avoids drift between consumer
recipes. Importing inside each consumer would allow one CLI invocation and one
daemon task hierarchy for the full operation, but would repeat source settings
across consumers. With dedicated recipes, Make orders separate daemon tasks;
successful upstream publications remain available if a downstream command fails.

The multi-OS library owns all five cloud-image imports and their templates.
VM, nginx, and monitor pipelines consume those registered images through their
existing templates. Their Make build targets resolve current upstream checksums
before submitting the derivative. Existing source versions are retained when
checksums match; the import URL alone does not trigger an update.

Conditional builds do not detect changes in external package repositories or
host-mounted directories. Use `image-rebuild` when those undeclared inputs
must be refreshed. Direct CLI invocation requires preparing dependencies first.

For direct Gentoo CLI use, import the matching builder first with
`make image IMAGE=gentoo-glibc-systemd-builder` or
`make image IMAGE=gentoo-musl-openrc-builder`. The test-node recipe needs
`make image IMAGE=corvus-test-node-base`. The inner test VM needs
`make image IMAGE=gentoo-musl-openrc-minimal`.

The shared VirtIO-Win medium belongs to `yaml/virtio-win/`; the Windows Server
installation ISO belongs to `yaml/windows-server-media/`. Both Windows recipes
prepare those dependencies through Make. Windows 11 installation media remains
a manual prerequisite. For direct CLI use, prepare the required import owners
and local answer ISO first.

The AlmaLinux DVD belongs to `yaml/almalinux-10-media/`. Its desktop consumer
uses a separate `OEMDRV` answer ISO containing the predefined Kickstart file.

Windows and AlmaLinux answer media and the synthetic installer ISO are persistent
uploads with `update`. Make regenerates each local ISO only when its declared files,
Makefile, generation script, or selected packages change. This preserves the
exact ISO bytes across unchanged runs, including their embedded timestamps;
it does not promise reproducible output after regeneration. The synthetic
installer script only creates a local ISO; its Makefile owns publication.
Unchanged uploaded media retain their image IDs, so dependent builds skip when
all their other metadata matches. Changed media publish new IDs and rebuild
consumers. `image-rebuild` uses `overwrite` for imports, uploads, and builds;
`image-ensure` checks presence without regenerating media that already exists.

## Recipe catalogue

| Image | Directory | Artifact and use |
| --- | --- | --- |
| `corvus-test-node-base` | `yaml/gentoo/` | Shared Gentoo node image imported from gentoo-rescue with SHA-256 verification. |
| `corvus-test-node` | `yaml/corvus-test-node/` | `corvus-test-node`, the Gentoo outer node used by every topology. Imports the glibc builder and shared node base. |
| `corvus-test-vm` | `yaml/corvus-test-vm/` (`IMAGE=corvus-test-vm`) | `BaseImages/Gentoo/<id>-corvus-test-vm.qcow2`, the inner musl/OpenRC VM used by Linux lifecycle, storage, network, and virtiofs tests. Imports the musl/OpenRC builder and minimal base. |
| `freebsd` | `yaml/freebsd/` | FreeBSD 15.1 NoCloud source and `freebsd15` template. |
| `freebsd-headless` | `yaml/freebsd/` | [Serial-console FreeBSD with preinstalled QGA](../yaml/freebsd/README.md); prepares `freebsd` first. |
| `multi-os` | `yaml/multi-os/` | Debian 12, Ubuntu 26.04, AlmaLinux 10, and Alpine 3.21 base disks used by cloud-init tests and as the Alpine recipe-build fixture’s bake host. |
| `virtio-win` | `yaml/virtio-win/` | Shared, pinned `virtio-win-iso` installation medium. |
| `almalinux-10-media` | `yaml/almalinux-10-media/` | Official AlmaLinux 10 `x86_64_v2` DVD, verified against its current SHA256; shared with nested tests under `BaseImages/AlmaLinux10/Media/`. |
| `almalinux-10-desktop` | [yaml/almalinux-10-desktop/](../yaml/almalinux-10-desktop/README.md) | Offline Kickstart installation of GNOME with automatic login, VirtIO graphics/sound, and QEMU guest agent; no cloud-init. Publishes `almalinux-10-desktop-base` and its runtime template. |
| `windows-server-media` | `yaml/windows-server-media/` | Pinned `windows-server-2025-iso` evaluation installation medium. |
| `windows` | `yaml/windows-server-2025/` | `BaseImages/WindowsServer2025/<id>-windows-server-2025-eval.qcow2`, used by Windows and cloudbase-init integration coverage. (Image ID `windows` is a Make selector; the registered disk is `windows-server-2025-eval`.) |
| `installer` | `yaml/corvus-test-installer/` | `BaseImages/SyntheticInstaller/<id>-corvus-test-installer-iso.raw`, a small ISO used by `test_build_installer.py` to exercise the installer strategy. Its download cache is `yaml/corvus-test-installer/cache/`. |
| `key` | `integration_tests/keys/` | The SSH keypair embedded in the node and inner-VM images, used by the harness tunnel. |
| `gentoo-glibc-systemd-builder` | `yaml/gentoo/` | Native tool overlay of the registered glibc/systemd headless cloud-init image. |
| `gentoo-musl-openrc-builder` | `yaml/gentoo/` | Native tool overlay of the registered musl/OpenRC headless cloud-init image. |
| `gentoo-glibc-systemd-headless` | `yaml/gentoo/` | `gentoo-glibc-systemd-headless` and `gentoo-glibc-systemd-headless-cloudinit`. The plain disk is the upstream parent of `corvus-test-node-base`. |
| `gentoo-musl-openrc-headless` | `yaml/gentoo/` | `gentoo-musl-openrc-headless` and `gentoo-musl-openrc-headless-cloudinit`, Imported musl/OpenRC runtimes with BIOS/UEFI templates. |
| `windows-11` | [yaml/windows-11/](../yaml/windows-11/README.md) | `BaseImages/Windows11/<id>-windows-11-pro-base.qcow2`, a generalized, decrypted Windows 11 Pro overlay base. The runtime template gives each VM its own TPM. Requires registered `windows-11-iso` media; missing VirtIO-Win media is downloaded automatically. |
| `windows-11-desktop` | [yaml/windows-11-desktop/](../yaml/windows-11-desktop/README.md) | Generalized Windows 11 desktop with Total Commander, Firefox, PDF-XChange Editor and Process Explorer; consumes the Windows 11 base and publishes `windows-11-desktop`. |
| `debian-nginx` | `yaml/debian-nginx/` | `debian-12-nginx`, an example Debian 12 nginx derivative built from the multi-OS Debian base. |
| `ubuntu-nginx` | `yaml/ubuntu-nginx/` | `ubuntu26-nginx`, an example Ubuntu 26.04 nginx derivative built from the multi-OS Ubuntu base. |
| `monitor` | `yaml/corvus-monitor/` | `corvus-monitor`, a Debian 12 Prometheus and Grafana image. Set `CORVUS_WEB_TARGET=host:port` when building to bake a Corvus metrics endpoint into its dashboard configuration. |

The [test-node recipe](../yaml/corvus-test-node/corvus-test-node.yml)
adds the `corvus` account, passwordless sudo for the integration harness, and
its local SSH public key to an offline overlay of `corvus-test-node-base`.
Build it with `make image IMAGE=corvus-test-node`. The runtime template and
integration harness use the inherited services and host fixture shares.

The test-node exposes the host `~/VMs/BaseImages` tree to the inner daemon.
The harness snapshots the outer daemon's `latest` catalogue once per test
class and registers its exact backing paths with the inner daemon. Secondary
nodes use the same snapshot and inner image IDs. Retained versions and
unregistered files are ignored; IDs or filenames never select the latest.
Missing published files or ambiguous local placements fail registration.

The integration suite requires `node`, `vm`, `multi-os`, `freebsd`, `windows`,
`installer`, `almalinux-10-media`, and `key`. Run `make image-ensure IMAGE=<name>`
before running the suite; dependencies are ensured automatically. Use `make image IMAGE=<name>`
when deliberately publishing a replacement fixture.

### Default integration-test guest

`make image IMAGE=corvus-test-vm` uses the native musl builder to apply an
offline overlay to `gentoo-musl-openrc-minimal`. The base provides the 1 GiB
BIOS/UEFI disk, ext4 root, BusyBox shell, SSH over TCP and VSock, QGA, ACPI
shutdown, DHCPv4, DNS, TPM and hardware tools, and the doas executable.
The overlay sets the `corvus-test-vm` hostname, creates the `corvus` account
with the serial password `corvus`, installs the shared harness SSH public
key, and grants the account passwordless doas. SSH accepts public-key
authentication and generates host keys on first boot.

The full recipe-build integration test deliberately builds the separate Alpine
fixture under `yaml/corvus-test-vm-alpine/`, not a nested Gentoo toolchain. It
uses unique disposable output names and does not replace the default guest.
To publish that fixture manually, run `make -C yaml/corvus-test-vm-alpine build`.
