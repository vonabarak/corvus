"""Contracts for the Corvus-owned Gentoo test account overlays."""

import subprocess
from pathlib import Path

import pytest

import yaml

DIRECTORY = Path(__file__).resolve().parents[3] / "yaml/gentoo"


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


@pytest.mark.parametrize(
    ("image", "dependencies"),
    [
        ("corvus-test-node", "glibc-systemd-builder corvus-test-node-base"),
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
        assert f"--var {argument}" not in publication.stdout
    assert "imgkiln.bundle" not in publication.stdout
    assert "../gentoo IMAGE=gentoo-glibc-systemd-headless" not in result.stdout


def test_node_recipe_only_sets_guest_identity() -> None:
    directory = DIRECTORY / "corvus-test-node"
    recipe = yaml.safe_load((directory / "corvus-test-node.yml").read_text())
    build = recipe["pipeline"][1]["build"]
    assert build["strategy"] == "offline-overlay"
    assert build["sourceImage"] == "corvus-test-node-base:latest"
    assert "size" not in build["target"]
    key, sudoers, account = build["provisioners"]
    assert key["file"]["from"].endswith("/corvus-test-key.pub")
    assert (directory / sudoers["file"]["from"]).is_file()
    shell = directory / account["shell"]["script"]
    subprocess.run(["sh", "-n", shell], check=True)
    content = shell.read_text()
    assert "useradd" in content
    assert "authorized_keys" in content
    for command in ("emerge", "python3", "systemctl", "mkfs", "grub-install"):
        assert command not in content
