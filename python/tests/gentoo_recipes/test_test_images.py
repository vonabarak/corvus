"""Regression checks for overlay safety and the immutable guest contract."""

import importlib
import os
import runpy
import subprocess
import sys
from pathlib import Path
from unittest.mock import Mock, call, patch

import pytest

import yaml
from imgkiln.bundle import bundle
from imgkiln.core import BuildContext, CommandRunner
from imgkiln.gentoo import (
    ChrootEnvironmentStage,
    ExistingImageStage,
    FinalizeStage,
    Settings,
    WorkspaceStage,
    remove,
)
from imgkiln.gentoo.mounts import Mounts
from imgkiln.portage import InstallRequest, PortageBackend

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "yaml/gentoo"


@pytest.mark.parametrize("failed", [False, True])
def test_workspace_normalizes_restrictive_umask_and_restores_it(
    tmp_path: Path, failed: bool
) -> None:
    original = os.umask(0o077)
    context = BuildContext(tmp_path / "image", Mock(spec=CommandRunner))
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    try:
        with (
            patch("shutil.which", return_value=None),
            patch("tempfile.mkdtemp", return_value=str(scratch)),
        ):
            WorkspaceStage(
                Settings(Path("/dev/vdb"), tmp_path / "cache", None)
            ).execute(context)
        runtime = context.root / "usr/bin"
        runtime.mkdir(parents=True)
        assert runtime.stat().st_mode & 0o777 == 0o755
        context.close(failed=failed)
        assert os.umask(0o077) == 0o077
    finally:
        os.umask(original)


def test_standalone_bundle_and_recipe_contract(tmp_path: Path) -> None:
    flavor = "corvus-test-node"
    first, second = tmp_path / "first.pyz", tmp_path / "second.pyz"
    modules = ("development.py",)
    bundle(DIRECTORY / flavor / "build.py", first, include_modules=modules)
    bundle(DIRECTORY / flavor / "build.py", second, include_modules=modules)
    assert first.read_bytes() == second.read_bytes()
    result = subprocess.run(
        [sys.executable, "-I", str(first)],
        cwd=tmp_path,
        env={**os.environ, "IMAGE_BUILD_PLAN": "1"},
        capture_output=True,
        text=True,
        check=True,
    )
    recipe = yaml.safe_load((DIRECTORY / flavor / f"{flavor}.yml").read_text())
    build = recipe["pipeline"][1]["build"]
    assert build["name"] == flavor
    assert not any(
        ".sh" in p.get("file", {}).get("from", "") for p in build["provisioners"]
    )
    assert build["provisioners"][-1]["shell"]["inline"] == f"python3 /run/{flavor}.pyz"
    stages = result.stdout.splitlines()
    assert "ChrootEnvironmentStage" in stages
    assert "ExistingImageStage" in stages and "DiskStage" not in stages
    assert "KernelStage" not in stages and "BootloaderStage" not in stages
    assert build["sourceImage"] == "gentoo-glibc-systemd-headless"
    assert build["strategy"] == "offline-overlay"


def test_vm_recipe_only_sets_guest_identity() -> None:
    recipe = yaml.safe_load(
        (DIRECTORY / "corvus-test-vm/corvus-test-vm.yml").read_text()
    )
    build = recipe["pipeline"][1]["build"]
    assert build["strategy"] == "offline-overlay"
    assert build["sourceImage"] == "gentoo-musl-openrc-minimal"
    assert "size" not in build["target"]
    key, provision = build["provisioners"]
    assert key["file"]["from"].endswith("/corvus-test-key.pub")
    shell = provision["shell"]["inline"]
    subprocess.run(["bash", "-n"], input=shell, text=True, check=True)
    for setting in (
        "useradd",
        "chpasswd",
        "authorized_keys",
        "/etc/conf.d/hostname",
        "/etc/hosts",
        '"$root/etc/doas.conf"',
        "permit nopass setenv { PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin } corvus",
    ):
        assert setting in shell
    for command in ("emerge", "python3", "rc-update", "mkfs", "grub-install"):
        assert command not in shell


def test_overlay_validates_and_mounts_without_destructive_commands(
    tmp_path: Path,
) -> None:
    root = tmp_path / "image"
    for relative in ("boot/efi/EFI/BOOT", "lib/modules/test"):
        (root / relative).mkdir(parents=True)
    for relative in (
        "boot/vmlinuz-test",
        "boot/config-test",
        "boot/grub/grub.cfg",
        "boot/efi/EFI/BOOT/BOOTX64.EFI",
    ):
        path = root / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("inherited")
    (root / "boot/vmlinuz").symlink_to("vmlinuz-test")
    runner = Mock(spec=CommandRunner)
    context = BuildContext(root, runner)
    stage = ExistingImageStage(Settings(Path("/dev/nvme0n1"), tmp_path, None))
    with patch("subprocess.check_output", side_effect=["vfat\n", "ext4\n"]):
        stage.validate(context)
    stage.execute(context)
    stage.verify(context)
    context.close(failed=False)
    commands = [call.args[0] for call in runner.run.call_args_list]
    assert commands == [
        ("mount", "/dev/nvme0n1p3", str(root)),
        ("mount", "/dev/nvme0n1p2", str(root / "boot/efi")),
        ("umount", str(root / "boot/efi")),
        ("umount", str(root)),
    ]
    assert (root / "boot/grub/grub.cfg").read_text() == "inherited"


def test_overlay_rejects_wrong_filesystem_before_mounting(tmp_path: Path) -> None:
    runner = Mock(spec=CommandRunner)
    context = BuildContext(tmp_path, runner)
    with (
        patch("subprocess.check_output", return_value="xfs\n"),
        pytest.raises(ValueError, match="vfat"),
    ):
        ExistingImageStage(Settings(Path("/dev/vdb"), tmp_path, None)).validate(context)
    runner.run.assert_not_called()


def test_private_chroot_unmounts_before_cleanup(tmp_path: Path) -> None:
    runner = Mock(spec=CommandRunner)
    context = BuildContext(tmp_path, runner, artifacts={"kernel": "vmlinuz-test"})
    settings = Settings(Path("/dev/vdb"), tmp_path / "cache", None)
    ChrootEnvironmentStage(settings).execute(context)
    mounts = context.artifacts["chroot-mounts"]
    assert isinstance(mounts, Mounts)
    assert mounts.paths[-1] == tmp_path / "var/cache/binhost"
    with patch.object(FinalizeStage, "clean") as clean:
        clean.side_effect = lambda ctx: (
            pytest.fail("mounts still active") if mounts.paths else None
        )
        FinalizeStage(settings).execute(context)
    commands = [call.args[0] for call in runner.run.call_args_list]
    assert ("mount", "-t", "tmpfs", "tmpfs", str(tmp_path / "run")) in commands
    assert ("mount", "--bind", "/run", str(tmp_path / "run")) not in commands
    unmounts = [command[-1] for command in commands if command[0] == "umount"]
    assert unmounts[-1] == str(tmp_path / "dev")


def test_failed_cached_chroot_keeps_mounts(tmp_path: Path) -> None:
    runner = Mock(spec=CommandRunner)
    repository = tmp_path / "native-gentoo"
    context = BuildContext(
        tmp_path / "root", runner, artifacts={"cached-repository": repository}
    )
    settings = Settings(Path("/dev/vdb"), tmp_path / "cache", None)
    ChrootEnvironmentStage(settings).execute(context)
    mounts = context.artifacts["chroot-mounts"]
    assert isinstance(mounts, Mounts)
    assert context.root / "var/db/repos/gentoo" in mounts.paths
    assert context.root / "var/cache/distfiles" in mounts.paths

    runner.reset_mock()
    context.close(failed=True)

    runner.run.assert_not_called()


@pytest.mark.parametrize("keep_directory", [False, True])
def test_cleanup_rejects_cache_mounts_and_symlink_ancestors(
    tmp_path: Path, keep_directory: bool
) -> None:
    cache = tmp_path / "image/var/cache/distfiles"
    cache.mkdir(parents=True)
    payload = cache / "shared.tar"
    payload.write_text("must survive")
    mountinfo = f"1 0 0:1 / {cache} rw - virtiofs shared rw\n"
    with (
        patch.object(Path, "read_text", return_value=mountinfo),
        pytest.raises(RuntimeError, match="mounted"),
    ):
        remove(tmp_path / "image", "var/cache", keep_directory=keep_directory)
    assert payload.read_text() == "must survive"
    (tmp_path / "image/alias").symlink_to(cache, target_is_directory=True)
    with pytest.raises(RuntimeError, match="Unsafe"):
        remove(tmp_path / "image", "alias/shared.tar", keep_directory=keep_directory)
    assert payload.exists()


def test_install_source_rebuild_options_and_helper_scratch(tmp_path: Path) -> None:
    runner = Mock(spec=CommandRunner)
    backend = PortageBackend(runner)
    with patch("importlib.import_module", return_value=Mock()):
        backend.install(
            InstallRequest(
                ("dev-python/pycapnp",),
                tmp_path,
                usepkg_exclude=("dev-python/pycapnp",),
                reinstall_atoms=("dev-python/pycapnp",),
                tmpdir=tmp_path / "helper-scratch",
            )
        )
    argv = runner.run.call_args.args[0]
    assert "--usepkg-exclude=dev-python/pycapnp" in argv
    assert "--reinstall-atoms=dev-python/pycapnp" in argv
    assert "--noreplace" not in argv
    assert runner.run.call_args.kwargs["env"]["PORTAGE_TMPDIR"] == str(
        tmp_path / "helper-scratch"
    )


@pytest.mark.parametrize("fail", [False, True])
def test_postgresql_preserves_runtime_on_failure(tmp_path: Path, fail: bool) -> None:
    script = runpy.run_path(str(DIRECTORY / "common/development.py"))
    runner = Mock(spec=CommandRunner)
    context = BuildContext(tmp_path, runner)
    stopped: list[object] = []

    def run(argv: tuple[str, ...], **kwargs: object) -> None:
        if "start" in argv:
            pid = tmp_path / "var/lib/postgresql/18/data/postmaster.pid"
            pid.parent.mkdir(parents=True)
            pid.write_text("123")
            assert "listen_addresses=''" in argv[-1]
        if "psql" in str(argv):
            assert "input" in kwargs
            if fail:
                raise subprocess.CalledProcessError(1, argv)
        if "stop" in argv:
            stopped.append(True)

    runner.run.side_effect = run
    context.own(lambda: stopped.append("unmounted"))
    stage = script["PostgreSQLInitializationStage"](Settings(tmp_path, tmp_path, None))
    if fail:
        with pytest.raises(subprocess.CalledProcessError):
            stage.execute(context)
    else:
        stage.execute(context)
    context.close(failed=fail)
    assert stopped == ([] if fail else [True, "unmounted"])


@pytest.mark.parametrize(
    ("image", "dependencies"),
    [
        ("corvus-test-node", "glibc-systemd-builder glibc-systemd-headless"),
        ("corvus-test-vm", "musl-openrc-builder musl-openrc-minimal"),
    ],
)
def test_make_imports_dependencies_and_forwards_policy(
    image: str, dependencies: str
) -> None:
    result = subprocess.run(
        [
            "make",
            "--no-print-directory",
            "-n",
            "build",
            "MAKE=echo",
            f"IMAGE={image}",
            "IMAGE_POLICY=overwrite",
            "CACHE_DIR=/tmp/cache",
            "USEPKG=false",
            "GETBINPKG=false",
        ],
        cwd=DIRECTORY,
        capture_output=True,
        text=True,
        check=True,
    )
    assert "build IMAGE=$dependency IMAGE_POLICY=overwrite" in result.stdout
    publication = subprocess.run(
        [
            "make",
            "--no-print-directory",
            "-n",
            "publish",
            "MAKE=echo",
            f"IMAGE={image}",
            "IMAGE_POLICY=overwrite",
            "GENTOO_CACHE_DIR=/tmp/cache",
            "USEPKG=false",
            "GETBINPKG=false",
        ],
        cwd=DIRECTORY,
        capture_output=True,
        text=True,
        check=True,
    )
    assert dependencies in result.stdout
    assert "../../integration_tests/keys build" in publication.stdout
    for argument in ('cache_dir="/tmp/cache"', 'USEPKG="false"', 'GETBINPKG="false"'):
        assert (f"--var {argument}" in publication.stdout) == (
            image == "corvus-test-node"
        )
    if image == "corvus-test-vm":
        assert "imgkiln.bundle" not in publication.stdout
    assert "../gentoo IMAGE=gentoo-glibc-systemd-headless" not in result.stdout


def test_overlay_sync_after_cached_tree(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.syspath_prepend(str(DIRECTORY / "common"))
    development = importlib.import_module("development")

    calls = Mock()
    monkeypatch.setattr(
        development.CachedRepositoryStage, "execute", calls.cached_stage
    )
    monkeypatch.setattr("development.write", calls.write)
    stage = development.OverlayRepositoryStage(
        Settings(Path("/dev/vdb"), tmp_path, None)
    )
    monkeypatch.setattr(stage, "command", calls.command)
    context = BuildContext(tmp_path)

    stage.execute(context)

    config = calls.write.call_args.args[1]
    assert config.count("auto-sync = no") == 2
    assert calls.mock_calls[1:] == [
        call.cached_stage(context),
        call.command(context, "emaint", "sync", "--repo", "vonabarak"),
        call.command(context, "emaint", "sync", "--repo", "haskell"),
    ]
