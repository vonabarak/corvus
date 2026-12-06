"""Build the small immutable musl/OpenRC guest used by the integration harness."""

import os
import shutil
import subprocess
from pathlib import Path

from imgkiln.core import BuildContext, BuildManager, ImageRecipe
from imgkiln.gentoo import (
    CachedRepositoryStage,
    CachedWorkspaceStage,
    ChrootEnvironmentStage,
    FinalizeStage,
    GentooStage,
    NativeBuilderProfileStage,
    Settings,
    remove,
    validate_disk,
    validate_kernel,
    write,
)
from imgkiln.gentoo.disk import mount_image, partition_device
from imgkiln.gentoo.mounts import Mounts
from imgkiln.portage import PortageBackend

ASSETS = Path("/run/corvus-test-vm-assets")


def install_asset(source: str, destination: Path, mode: int = 0o644) -> None:
    destination.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(ASSETS / source, destination)
    destination.chmod(mode)


class TestVmRepository(CachedRepositoryStage):
    """Apply the minimal guest's feature policy before resolving any packages."""

    def execute(self, context: BuildContext) -> None:
        for directory in ("package.use", "package.accept_keywords"):
            install_asset(
                f"portage/{directory}",
                Path("/etc/portage") / directory / "corvus-test-vm",
            )
        super().execute(context)


class TestVmBase(GentooStage):
    """Mount the published minimal image and discover its inherited boot files."""

    requires = frozenset({"repository"})
    produces = frozenset({"disk", "kernel", "bootloader"})

    def validate(self, context: BuildContext) -> None:
        validate_disk(self.settings.disk)
        for number, expected in ((2, "vfat"), (3, "ext4")):
            actual = subprocess.check_output(
                [
                    "blkid",
                    "-s",
                    "TYPE",
                    "-o",
                    "value",
                    str(partition_device(self.settings.disk, number)),
                ],
                text=True,
            ).strip()
            if actual != expected:
                raise ValueError(
                    f"Expected {expected} on partition {number}, got {actual}"
                )

        root = context.root
        mounts = Mounts(self, context)
        disk = self.settings.disk
        try:
            mounts.mount(root, "-o", "ro", str(partition_device(disk, 3)))
            mounts.mount(root / "boot/efi", "-o", "ro", str(partition_device(disk, 2)))
            kernel = (root / "boot/vmlinuz").readlink()
            if kernel.name != str(kernel) or not kernel.name.startswith("vmlinuz-"):
                raise ValueError("Expected a local versioned kernel symlink")
            version = kernel.name.removeprefix("vmlinuz-")
            validate_kernel(version)
            for path in (
                root / "boot" / kernel,
                root / "lib/modules" / version,
                root / "boot/grub/grub.cfg",
                root / "boot/efi/EFI/BOOT/BOOTX64.EFI",
            ):
                if not path.exists():
                    raise ValueError(f"Inherited boot artifact is missing: {path}")
        finally:
            mounts.close()

    def execute(self, context: BuildContext) -> None:
        mount_image(self, context, self.settings.disk)
        root = context.root
        context.artifacts["kernel"] = (root / "boot/vmlinuz").readlink().name
        context.artifacts["bootloader"] = root / "boot/grub/grub.cfg"


class TestVmPackages(GentooStage):
    """Install explicit musl runtime atoms, never @system or a target toolchain."""

    requires = frozenset({"disk", "interfaces"})
    produces = frozenset({"system"})
    atoms = (
        "virtual/udev",
        "sys-apps/util-linux",
        "sys-apps/kmod",
        "net-dns/cares-tools",
        "sys-apps/coreutils",
        "sys-apps/findutils",
        "sys-apps/grep",
        "sys-apps/sed",
        "sys-apps/gawk",
        "app-alternatives/awk",
        "sys-apps/kbd",
        "sys-apps/shadow",
        "sys-process/procps",
        "sys-apps/iproute2",
        "net-misc/dhcpcd",
        "net-misc/openssh",
        "net-misc/socat",
        "app-admin/sysklogd",
        "app-misc/ca-certificates",
        "app-emulation/qemu-guest-agent",
        "sys-fs/e2fsprogs",
        "sys-fs/dosfstools",
        "app-admin/doas",
        "app-crypt/tpm2-tools",
        "app-crypt/tpm2-tss",
        "sys-power/acpid",
        "sys-apps/diffutils",
        "sys-apps/pciutils",
        "sys-apps/lshw",
        "sys-boot/efibootmgr",
        "net-misc/iputils",
    )

    def execute(self, context: BuildContext) -> None:
        self.packages(context, self.atoms)
        for library in ("libstdc++.so.6", "libgcc_s.so.1"):
            source = Path(
                subprocess.check_output(
                    ["gcc", f"-print-file-name={library}"], text=True
                ).strip()
            )
            if not source.is_file():
                raise ValueError(f"Native compiler runtime is missing: {library}")
            destination = context.root / "usr/lib" / library
            shutil.copyfile(source, destination)
            destination.chmod(0o755)
        self.chroot_string(context, "/usr/sbin/lshw -version")
        self.chroot(
            context,
            "/bin/sh",
            "-ec",
            'test "$(readlink /bin/sh)" = busybox && command -v nslookup',
        )
        context.artifacts["system"] = context.root

    def verify(self, context: BuildContext) -> None:
        super().verify(context)
        backend = PortageBackend(context.runner, context.root)
        missing = [atom for atom in self.atoms if not backend.installed(atom)]
        if missing:
            raise RuntimeError(f"Minimal runtime packages are missing: {missing}")


class TestVmConfiguration(GentooStage):
    """Add harness credentials, DHCPv4 boot, doas and ACPI power-button support."""

    requires = frozenset({"system", "bootloader"})
    produces = frozenset({"configured"})

    def validate(self, context: BuildContext) -> None:
        if not Path("/run/corvus-test-key.pub").is_file():
            raise ValueError("Missing integration harness SSH public key")

    def execute(self, context: BuildContext) -> None:
        root = context.root
        hostname = (ASSETS / "fragments/etc/conf.d/hostname").read_text()
        write(root / "etc/conf.d/hostname", hostname.format(name=self.settings.name))
        (root / "etc/resolv.conf").unlink(missing_ok=True)
        for relative, mode in (
            ("etc/hosts", 0o644),
            ("etc/env.d/02locale", 0o644),
            ("etc/locale.conf", 0o644),
            ("etc/env.d/00timezone", 0o644),
            ("etc/resolv.conf", 0o644),
            ("etc/init.d/vsock-sshd", 0o755),
            ("etc/doas.conf", 0o400),
            ("etc/profile.d/corvus-test.sh", 0o644),
            ("etc/dhcpcd.conf", 0o644),
            ("etc/acpi/events/corvus-power-button", 0o644),
            ("etc/acpi/actions/corvus-power-button.sh", 0o755),
        ):
            install_asset(f"root/{relative}", root / relative, mode)
        (root / "var/log").mkdir(parents=True, exist_ok=True)
        # The minimal base strips this service even though root and localmount need it.
        fsck = root / "etc/init.d/fsck"
        if not fsck.exists():
            shutil.copy2("/etc/init.d/fsck", fsck)
        for relative in ("etc/conf.d/qemu-guest-agent", "etc/conf.d/sysklogd"):
            with (root / relative).open("a") as stream:
                stream.write((ASSETS / "fragments" / relative).read_text())
        clock = root / "etc/conf.d/hwclock"
        write(
            clock,
            "\n".join(
                line
                for line in clock.read_text().splitlines()
                if not line.lstrip(" #\t").startswith("clock_hctosys=")
            )
            + (ASSETS / "fragments/etc/conf.d/hwclock").read_text(),
        )
        ssh = root / "etc/ssh/sshd_config"
        write(
            ssh,
            (ASSETS / "fragments/etc/ssh/sshd_config").read_text() + ssh.read_text(),
        )
        for level, services in (
            ("sysinit", ("devfs", "sysfs", "dmesg", "udev", "udev-trigger")),
            (
                "boot",
                (
                    "hwclock",
                    "modules",
                    "sysctl",
                    "fsck",
                    "hostname",
                    "bootmisc",
                    "root",
                    "loopback",
                    "localmount",
                    "sysklogd",
                ),
            ),
            ("default", ("dhcpcd", "sshd", "vsock-sshd", "qemu-guest-agent")),
            ("shutdown", ("savecache", "killprocs", "mount-ro")),
        ):
            for service in services:
                self.command(
                    context,
                    "chroot",
                    str(root),
                    "rc-update",
                    "add",
                    str(service),
                    str(level),
                )
        self.configure_serial_console(context)
        self.chroot_string(context, "useradd --create-home --shell /bin/sh corvus")
        self.chroot_string(context, "chpasswd", input=b"corvus:corvus\n")
        (root / "home/corvus/.ssh").mkdir(parents=True, exist_ok=True)
        (root / "home/corvus/.ssh").chmod(0o700)
        shutil.copyfile(
            "/run/corvus-test-key.pub", root / "home/corvus/.ssh/authorized_keys"
        )
        (root / "home/corvus/.ssh/authorized_keys").chmod(0o600)
        self.chroot_string(context, "chown -R corvus:corvus /home/corvus")
        self.chroot_string(context, "doas -C /etc/doas.conf")
        (root / "etc/acpi/events/default").unlink(missing_ok=True)
        self.chroot_string(context, "rc-update add acpid default")

        context.artifacts["configured"] = root

    def configure_serial_console(self, context: BuildContext) -> None:
        root = context.root
        inittab = root / "etc/inittab"
        lines = inittab.read_text().splitlines()
        if sum(line.startswith("s0:") for line in lines) != 1:
            raise ValueError("Expected one inherited serial console entry")
        serial = (ASSETS / "fragments/etc/inittab").read_text().rstrip("\n")
        write(
            inittab,
            "\n".join(serial if line.startswith("s0:") else line for line in lines)
            + "\n",
        )
        (root / "bin/serial-shell").unlink(missing_ok=True)


class TestVmFinalize(FinalizeStage):
    """Reject unwanted runtimes before stripping package records and build files."""

    requires = FinalizeStage.requires | {"configured"}

    forbidden = (
        "app-shells/bash",
        "sys-devel/gcc",
        "sys-devel/binutils",
        "llvm-core/clang",
        "dev-lang/rust",
        "dev-lang/rust-bin",
        "dev-lang/go",
        "sys-apps/portage",
        "sys-libs/glibc",
        "sys-apps/systemd",
        "app-admin/sudo",
        "dev-lang/python",
    )

    def clean(self, context: BuildContext) -> None:
        backend = PortageBackend(context.runner, context.root)
        unexpected = [atom for atom in self.forbidden if backend.installed(atom)]
        if unexpected:
            raise RuntimeError(f"Unexpected runtime packages: {unexpected}")
        super().clean(context)
        for relative in (
            "usr/share/doc",
            "usr/share/man",
            "usr/share/info",
            "usr/src",
            "usr/include",
            "etc/portage",
            "var/db/pkg",
            "var/lib/portage",
        ):
            remove(context.root, relative)
        for directory in ("usr/lib", "usr/lib64"):
            for path in (context.root / directory).rglob("*"):
                if path.is_file() and path.suffix in (".a", ".la", ".pc"):
                    remove(context.root, str(path.relative_to(context.root)))
        for directory in ("usr/share/locale", "usr/lib/locale"):
            base = context.root / directory
            if not base.exists():
                continue
            for path in base.iterdir():
                if path.name not in (
                    "en",
                    "C",
                    "C.utf8",
                    "C.UTF-8",
                ) and not path.name.startswith(("en_", "en@")):
                    remove(context.root, str(path.relative_to(context.root)))


def build_recipe(settings: Settings) -> ImageRecipe:
    """Compose a minimal offline overlay without requiring Gentoo for planning."""
    return ImageRecipe(
        [
            stage(settings)
            for stage in (
                CachedWorkspaceStage,
                TestVmRepository,
                NativeBuilderProfileStage,
                TestVmBase,
                ChrootEnvironmentStage,
                TestVmPackages,
                TestVmConfiguration,
                TestVmFinalize,
            )
        ]
    )


if __name__ == "__main__":
    settings = Settings(
        name="corvus-test-vm",
        libc="musl",
        init="openrc",
        disk=Path(os.environ.get("TARGET_DISK", "/dev/vdb")),
        cache=Path(os.environ.get("IMAGE_CACHE", "/mnt/corvus-cache")),
        kernel_config=None,
        use_binary=os.environ.get("USEPKG", "true") == "true",
        fetch_binary=os.environ.get("GETBINPKG", "true") == "true",
    )
    context = BuildContext(Path(os.environ.get("IMAGE_ROOT", "/mnt/sysroot")).resolve())
    manager = BuildManager()
    recipe = build_recipe(settings)
    if os.environ.get("IMAGE_BUILD_PLAN") == "1":
        print("\n".join(manager.plan(recipe, context)))
    else:
        manager.run(recipe, context)
