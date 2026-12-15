"""Register the host's published base images with a configured manual node."""

from __future__ import annotations

import argparse
import sys

from . import base_images
from .host_access import certificate_directory, resolve_vm
from .inner import open_client
from .outer import Crv
from .transport import VsockTcpRelay

DEV_NODE_IMAGES = (
    "debian-generic:12",
    "ubuntu-server:26.04",
    "almalinux:10",
    "freebsd:15",
    "alpine:3.21",
    "corvus-test-vm:latest",
    "corvus-test-node:latest",
    "gentoo-glibc-systemd-headless:stable",
    "gentoo-glibc-systemd-headless-cloudinit:stable",
    "windows-server-2025-eval:latest",
    "windows-11-pro-base:latest",
    "windows-11-desktop:latest",
)


def register_images(vm: str) -> None:
    crv = Crv.autodetect()
    details = resolve_vm(crv, vm)
    cid = details.get("vsock_cid")
    if not isinstance(cid, int) or isinstance(cid, bool) or cid <= 2:
        raise RuntimeError(f"VM {vm!r} has no usable VSOCK CID")
    cert_dir = certificate_directory(details)
    with VsockTcpRelay.start(cid) as relay:
        client = open_client(relay, cert_dir=cert_dir, tls=True, ensure_self_node=False)
        try:
            mounted = False
            for selector in DEV_NODE_IMAGES:
                try:
                    image = base_images.resolve_image(crv, selector)
                except base_images.ImageUnavailable as error:
                    print(error)
                    continue
                if not mounted:
                    base_images.ensure_mounted(crv, vm)
                    mounted = True
                registered = base_images.register_image(client, image)
                print(
                    f"{selector}: inner ID {registered.disk_id}, backing {image.guest_path}"
                )
        finally:
            client.close()


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--vm", default="corvus-dev-node")
    args = parser.parse_args(argv)
    try:
        register_images(args.vm)
    except Exception as error:
        print(f"register-images: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
