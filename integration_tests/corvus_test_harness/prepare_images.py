"""Prepare the standalone images required by the integration suite."""

from __future__ import annotations

import subprocess
import sys
from pathlib import Path

from .base_images import ImageMissing, ImageUnavailable, resolve_image
from .images import DISK_NAME
from .outer import Crv

IMAGE_RECIPES = {
    DISK_NAME: "corvus-test-node",
    "gentoo-musl-openrc-builder:stable": "gentoo-musl-openrc-builder",
    "corvus-test-vm:latest": "corvus-test-vm",
    "gentoo-glibc-systemd-headless-cloudinit:stable": "gentoo-glibc-systemd-headless-cloudinit",
    "debian-generic:12": "multi-os",
    "ubuntu-server:26.04": "multi-os",
    "almalinux:10": "multi-os",
    "alpine:3.21": "multi-os",
    "freebsd:15": "freebsd",
    "windows-server-2025-eval:latest": "windows",
    "almalinux-10-dvd-iso:latest": "almalinux-10-media",
}


def prepare_images(crv: Crv) -> None:
    repairs: dict[str, bool] = {}
    for selector, recipe in IMAGE_RECIPES.items():
        try:
            resolve_image(crv, selector, standalone=True)
        except ImageUnavailable as error:
            print(error, file=sys.stderr)
            repairs[recipe] = repairs.get(recipe, False) or not isinstance(
                error, ImageMissing
            )

    repo = Path(__file__).resolve().parents[2]
    for recipe, rebuild in repairs.items():
        target = "image-rebuild" if rebuild else "image-ensure"
        subprocess.run(
            [
                "make",
                target,
                f"IMAGE={recipe}",
                "BUILD_DEPENDENCIES=dependencies",
                f"CRV={crv.binary}",
            ],
            cwd=repo,
            check=True,
        )
        for selector, owner in IMAGE_RECIPES.items():
            if owner == recipe:
                resolve_image(crv, selector, standalone=True)


def main() -> int:
    try:
        prepare_images(Crv.autodetect())
    except (RuntimeError, ValueError, OSError, subprocess.SubprocessError) as error:
        print(f"integration-tests-images: {error}", file=sys.stderr)
        if isinstance(error, subprocess.CalledProcessError) and error.stderr:
            print(error.stderr, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
