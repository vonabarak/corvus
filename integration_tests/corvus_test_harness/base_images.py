"""Register explicitly selected outer images on the inner daemon."""

from __future__ import annotations

import json
import os
import subprocess
from dataclasses import dataclass
from pathlib import Path

from corvus_client import Client, DiskNotFound

from .outer import Crv, CrvError

HOST_BASE_IMAGES_DIR = Path(os.path.expanduser("~/VMs/BaseImages"))
GUEST_BASE_IMAGES_PATH = Path("/home/corvus/VMs/BaseImagesRO")
BASE_IMAGES_TAG = "base_images"
_IMAGE_SUFFIXES = (".qcow2", ".img", ".raw", ".iso")


class ImageUnavailable(RuntimeError):
    """The requested outer version has no usable shared backing file."""


class ImageMissing(ImageUnavailable):
    """The exact outer selector has not been published."""


@dataclass(frozen=True)
class BaseImage:
    selector: str
    host_path: Path
    guest_path: Path
    format: str
    outer_id: int


@dataclass(frozen=True)
class RegisteredImage:
    image: BaseImage
    disk_id: int


def resolve_image(
    crv: Crv,
    selector: str,
    host_dir: Path = HOST_BASE_IMAGES_DIR,
    *,
    standalone: bool = False,
) -> BaseImage:
    name, sep, tag = selector.partition(":")
    if not sep or not name or name.isdecimal() or not tag or ":" in tag:
        raise ValueError(f"Expected an explicit name:tag selector, got {selector!r}")
    try:
        disk = crv.disk_show(selector)
    except CrvError as error:
        if (error.code or error.kind) != "disk_not_found":
            raise
        raise ImageMissing(f"Outer image {selector} is missing") from error
    version, fmt, placements = (
        disk.get("id"),
        disk.get("format"),
        disk.get("placements"),
    )
    if (
        disk.get("name") != name
        or not isinstance(version, int)
        or not isinstance(fmt, str)
        or not isinstance(placements, list)
    ):
        raise ValueError(f"Invalid outer image metadata for {selector}: {disk}")
    host_dir = host_dir.resolve()
    paths = set()
    for placement in placements:
        raw_path = placement.get("file_path") if isinstance(placement, dict) else None
        if not isinstance(raw_path, str):
            raise ValueError(f"Invalid placement for {selector}: {placement}")
        path = Path(raw_path)
        if not path.is_absolute():
            raise ValueError(f"Relative placement path for {selector}: {path}")
        path = path.resolve()
        if (
            path.is_relative_to(host_dir)
            and path.suffix.lower() in _IMAGE_SUFFIXES
            and path.is_file()
        ):
            paths.add(path)
    if not paths:
        raise ImageUnavailable(
            f"Outer image {selector} has no usable file under {host_dir}"
        )
    if len(paths) != 1:
        raise ValueError(f"Ambiguous local placements for {selector}: {sorted(paths)}")
    path = paths.pop()
    if standalone:
        if disk.get("backing_image") is not None:
            raise ImageUnavailable(f"Outer image {selector} is an overlay")
        if fmt == "qcow2":
            result = subprocess.run(
                ["qemu-img", "info", "--output=json", "-U", "-f", fmt, str(path)],
                check=True,
                capture_output=True,
                text=True,
            )
            info = json.loads(result.stdout)
            if "backing-filename" in info:
                raise ImageUnavailable(f"Outer image {selector} is an overlay ({path})")
    return BaseImage(
        selector,
        path,
        GUEST_BASE_IMAGES_PATH / path.relative_to(host_dir),
        fmt,
        version,
    )


def resolve_test_image(crv: Crv, selector: str) -> BaseImage:
    try:
        return resolve_image(crv, selector, standalone=True)
    except ImageUnavailable as error:
        raise ImageUnavailable(
            f"{error}. Run `make integration-tests-images`."
        ) from error


def ensure_mounted(crv: Crv, node_name: str) -> None:
    """Ensure the host fixture share is mounted read-only inside the node."""
    script = (
        f"set -eu; "
        f"mkdir -p {GUEST_BASE_IMAGES_PATH}; "
        f"mountpoint -q {GUEST_BASE_IMAGES_PATH} || "
        f"mount -t virtiofs -o ro {BASE_IMAGES_TAG} {GUEST_BASE_IMAGES_PATH}; "
        f'test "$(findmnt -n -o FSTYPE {GUEST_BASE_IMAGES_PATH})" = virtiofs; '
        f"findmnt -n -o OPTIONS {GUEST_BASE_IMAGES_PATH} | "
        f"grep -Eq '(^|,)ro(,|$)'"
    )
    result = crv.vm_exec(node_name, script, timeout_sec=30.0)
    if result.get("exitcode") != 0:
        raise RuntimeError(f"BaseImages mount failed on {node_name}: {result}")


def register_image(
    client: Client, image: BaseImage, *, node: str | None = None
) -> RegisteredImage:
    """Register the backing file or reuse its existing version in this family."""
    name, tag = image.selector.split(":")
    path = str(image.guest_path)
    try:
        current = client.disks.get(image.selector).show()
    except DiskNotFound:
        current = None
    if current is not None and any(p.file_path == path for p in current.placements):
        return RegisteredImage(image, current.id)
    for version in client.disks.list():
        if version.name == name and any(
            p.file_path == path for p in version.placements
        ):
            disk = client.disks.get(version.id)
            disk.tag(tag)
            return RegisteredImage(image, version.id)
    disk = client.disks.register(image.selector, path, format=image.format, node=node)
    return RegisteredImage(image, disk.show().id)


def stage_on_node(
    client: Client, inner_node_name: str, registered: RegisteredImage
) -> None:
    disk = client.disks.get(registered.disk_id)
    path = str(registered.image.guest_path)
    for placement in disk.show().placements:
        if placement.node.name == inner_node_name:
            if placement.file_path != path:
                raise ValueError(
                    f"Image {registered.image.selector} has another path on {inner_node_name}"
                )
            return
    disk.register_placement(path, node=inner_node_name)
