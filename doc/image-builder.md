# Corvus Gentoo image recipes

Corvus uses Imgkiln for the Python stages in its Gentoo recipes. Corvus
orchestrates the builder VM, input uploads, target disk allocation,
compaction, and image publication. The standalone reference covers the
Python API, Gentoo stages, recipe authoring, and bundling.
[Imgkiln image builder reference](https://github.com/vonabarak/imgkiln/blob/main/docs/image-builder.md)

See [image builds](image-builds.md) for the Corvus pipeline format and
[managed image recipes](test-images.md#import-ownership) for dependency ownership.

## Build an existing flavor

Check out Imgkiln at `../imgkiln` beside Corvus. The tracked `imgkiln`
symlink points to its Python source, which the Gentoo Makefile bundles
directly. Run these commands from the Corvus root after registering the
matching headless cloud-init seeds:

```sh
make image IMAGE=gentoo-glibc-systemd-builder
make image IMAGE=gentoo-musl-openrc-builder
```

Each builder overlays its matching seed, uses its existing QEMU guest
agent, and adds native build tools. The Portage tree lives in the shared
cache and is mounted when the recipe runs. Published builders have an
empty local tree. An initial seed for each flavor is required.

To build the runtime images:

```sh
make -C yaml/gentoo plan IMAGE=glibc-systemd-headless
make -C yaml/gentoo build IMAGE=glibc-systemd-headless

make -C yaml/gentoo plan IMAGE=musl-openrc-headless
make -C yaml/gentoo build IMAGE=musl-openrc-headless
```

`glibc-systemd-headless` is the default `IMAGE`. `plan` bundles the script and
prints its stage order without requiring Gentoo, root, or a running Corvus daemon.
`build` bundles it, checks for the registered builder dependency, and invokes `crv build` on the selected YAML. A working
Corvus installation and the resources named in the YAML, including the `corvus`
network and OVMF images, are required for actual builds. Top-level image targets dispatch to these same recipes.

| Flavor | Registered builder dependency | Published image |
|---|---|---|
| `glibc-systemd-headless` | `gentoo-glibc-systemd-builder` | `gentoo-glibc-systemd-headless` |
| `musl-openrc-headless` | `gentoo-musl-openrc-builder` | `gentoo-musl-openrc-headless` |
| `corvus-test` | `gentoo-glibc-systemd-builder` | `gentoo-corvus-test` |
| `corvus-test-node` | `gentoo-glibc-systemd-builder` | `corvus-test-node` |
| `corvus-test-vm` | `gentoo-musl-openrc-builder` | `corvus-test-vm` |

Each headless YAML also registers BIOS and UEFI runtime templates named after its
published image, with `-uefi` appended for UEFI. The musl target disk is 4 GiB;
the glibc target is 20 GiB. Each recipe also builds a separate cloud-init image
and registers its BIOS and UEFI templates. The legacy shell recipes have been
replaced by these Python pipelines.

Local Makefile variables include `GENTOO_CACHE_DIR` (default `/data/corvus-cache` on the
Corvus node), `IMAGE_POLICY` (default `update`), `USEPKG`, and `GETBINPKG` (both
default `true`). Binary preference permits source builds when needed. For example:

```sh
make -C yaml/gentoo build IMAGE=musl-openrc-headless USEPKG=false GETBINPKG=false
```

`GENTOO_KEYSERVER` selects the repository keyserver (default
`hkps://keys.gentoo.org`) for both builder and runtime recipes.
Select another server if the default server cannot refresh a release key.

```sh
make -C yaml/gentoo build IMAGE=musl-openrc-headless GENTOO_KEYSERVER=hkps://keyserver.ubuntu.com
```

The node cache is shared into the builder as virtiofs tag `corvus-cache`, mounted
by default at `/mnt/corvus-cache`.

## Add a Corvus recipe

Each recipe directory under [`yaml/gentoo`](../yaml/gentoo/) owns its
Python entry points, build YAML, and private assets. Shared kernel
configuration lives in `common/kernel/`. Select the native Gentoo builder
in the YAML, upload the generated archive and kernel configuration, and
invoke the archive with Python. Add the recipe and builder mapping to
`IMAGES` and `BUILDER_<flavor>` in the Gentoo Makefile. Keep dependency
imports in their owning recipes. Use `cleanup: onSuccess` to retain failed
builder VMs for diagnosis.

Existing scripts read `IMAGE_ROOT`, `TARGET_DISK`, `IMAGE_CACHE`, `KERNEL_CONFIG`,
`USEPKG`, and `GETBINPKG` environment overrides. The boolean overrides use the
literal string `true`. `IMAGE_BUILD_PLAN=1` selects planning. `PORTAGE_KEYSERVER`
overrides the repository keyserver; YAML exposes it as `portage_keyserver`.
New recipe scripts can choose their own environment interface.

## Integration-test images

The recipe directories also build the outer test node and minimal nested guest.

```sh
make -C yaml/gentoo plan IMAGE=corvus-test-node
make -C yaml/gentoo build IMAGE=corvus-test-node
make -C yaml/gentoo plan IMAGE=corvus-test-vm
make -C yaml/gentoo build IMAGE=corvus-test-vm
```

Both builds prepare the existing harness SSH key without rotating it. Planning
only bundles the selected script and checks stage dependencies; it does not
require the key, root, Gentoo, or a Corvus connection.

The Python recipes publish the existing canonical image and runtime template
names, including the headless cloud-init and UEFI variants. Root image commands
and the integration harness use these recipes directly.

### Outer node: customize, do not bootstrap

`corvus-test-node/build.py` defines an ordered overlay recipe:

1. Prepare the native glibc workspace, configure the node's Git overlays and
   package policy, and synchronize repositories.
2. `ExistingImageStage` validates and mounts the inherited root and ESP without
   repartitioning, formatting, compiling a kernel, or reinstalling GRUB.
3. `ChrootEnvironmentStage` supplies private runtime interfaces and package
   inputs. `NodePackages` extends the existing system, then rebuilds pycapnp
   from source against the installed capnproto library.
4. `NodeDatabase` initializes PostgreSQL 18, creates the role/database using a
   Unix-socket-only server, and stops that server on success or failure.
5. `NodeConfiguration` installs VDE/DHCP/NAT, harness access and static units;
   Corvus daemon services remain disabled until certificate deployment.
6. `NodeFinalize` resets first-boot identity, cleans residue and records tool
   versions while retaining runtime Portage policy and package records.

The Makefile first evaluates the **local Python glibc headless build**, forwarding
`IMAGE_POLICY`, `GENTOO_CACHE_DIR`, binary preferences and the keyserver. The node
uses `offline-overlay` and retains the headless base's disk size and boot files.
Static systemd units are uploaded from the recipe’s `assets/systemd/` directory; no old
build shell script is executed.

### Nested guest: an explicit minimal runtime

`corvus-test-vm/build.py` assembles the normal fresh-disk, package, kernel, OpenRC and
bootloader stages with test-specific subclasses. Its package bootstrap uses an
explicit atom list, **not `@system`**, so the artifact contains no compiler,
Python, Portage, glibc, systemd or sudo. Required C++ runtime DSOs are copied from
the native musl toolchain without installing GCC into the target.

The image is 1 GiB with a 64 MiB ESP and `net.ifnames=0`. It preserves the harness
user/password, SSH key, passwordless `doas`, DHCPv4 boot, BusyBox DNS lookup, TPM
utilities, VSOCK forwarding, QGA and ACPI shutdown contracts. The finalizer checks
for forbidden packages **before** deleting package records, development files,
documentation and non-English locales. Runtime shared libraries and licenses
remain.

### Corvus development overlay

Run `make -C yaml/gentoo plan IMAGE=corvus-test` to inspect the
stages and `make -C yaml/gentoo build IMAGE=corvus-test` to build.
The recipe first evaluates the Python glibc headless base, installs cloud-init
and live Corvus with build dependencies, and initializes PostgreSQL and VDE.
It publishes the canonical `gentoo-corvus-test` image and retains the development
VM's NoCloud configuration and optional virtiofs package caches. Legacy recipes
remain available; both workflows publish the same image name.

`PostgreSQLInitializationStage` owns and stops its socket-only temporary server
before runtime mounts are released. `VdeNetworkConfigurationStage` provides the
shared isolated subnet, DHCP, and outbound NAT used by development and node images.

### Removable rescue media

The standalone gentoo-rescue project uses Imgkiln and the shared Corvus
glibc/systemd builder recipe. Its README covers build, export, and boot tests.
[gentoo-rescue](https://github.com/vonabarak/gentoo-rescue)
