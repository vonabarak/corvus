"""Create a development VM with its own managed host network."""

from __future__ import annotations

import argparse
import json
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path

from .host_access import (
    REPO_ROOT,
    inner_binary,
    publish_metadata,
    resolve_vm,
    state_lock,
    vm_state,
)
from .host_network import allocation_lock, pick_subnet, verify_network
from .outer import Crv, CrvError
from .ssh import HOST_TEST_KEY_PATH, NodeShell


def create(target: str, ssh_key: Path = HOST_TEST_KEY_PATH) -> None:
    crv = Crv.autodetect()
    try:
        resolve_vm(crv, target, running=False)
    except CrvError as error:
        if json.loads(error.stdout).get("code") != "vm_not_found":
            raise
    else:
        print(
            f"VM {target!r} already exists; leaving it alone. Use make dev-node-vm-clean to recreate it."
        )
        return
    ssh_key = ssh_key.resolve()
    if not ssh_key.is_file():
        raise RuntimeError(f"SSH key missing: {ssh_key}")
    binary = inner_binary()
    crv.run("template", "instantiate", "corvus-test-node", target)
    details = resolve_vm(crv, target, running=False)
    with state_lock(details):
        state = vm_state(details, create=True)
        name = f"corvus-dev-node-{details['id']}"
        with allocation_lock():
            networks = crv.network_list()
            if any(network.get("name") == name for network in networks):
                raise RuntimeError(
                    f"Network {name!r} already exists; refusing to adopt it"
                )
            # Record ownership before creation so cleanup also handles partial failures.
            publish_metadata(
                state,
                {"vm_id": details["id"], "vm_name": target, "network": name},
                filename="network.json",
            )
            subnet = pick_subnet(networks)
            document = {
                "networks": [
                    {
                        "name": name,
                        "subnet": subnet,
                        "dhcp": True,
                        "nat": True,
                        "autostart": True,
                        "dnsServers": ["1.1.1.1", "8.8.8.8"],
                    }
                ]
            }
            with tempfile.NamedTemporaryFile(mode="w", suffix=".json") as source:
                json.dump(document, source)
                source.flush()
                crv.apply(source.name, wait=True)
            crv.network_start(name)
            verify_network(crv, name, subnet)
        interfaces = details.get("net_ifs")
        if not isinstance(interfaces, list):
            raise RuntimeError("Outer daemon returned invalid network interfaces")
        for interface in interfaces:
            if not isinstance(interface, dict) or not isinstance(
                interface.get("id"), int
            ):
                raise RuntimeError(
                    "Outer daemon returned an invalid network interface ID"
                )
            crv.run("net-if", "remove", target, str(interface["id"]))
        crv.run("net-if", "add", target, "--network", name)
        for path, tag in [
            (binary.parent, "corvus_host"),
            (REPO_ROOT, "corvus_src"),
            (Path.home() / "VMs/BaseImages", "base_images"),
        ]:
            crv.run("shared-dir", "add", target, str(path), tag, "--read-only")
        crv.run("vm", "start", target, "--wait", timeout=120)
        cid = resolve_vm(crv, target).get("vsock_cid")
        if not isinstance(cid, int) or cid <= 2:
            raise RuntimeError(f"VM {target!r} has no usable VSOCK CID")
        shell = NodeShell(cid=cid, user="corvus", key_path=ssh_key)
        shell.wait_ready()
        unit = (REPO_ROOT / "scripts/devnode/mnt-corvus.mount").read_text()
        shell.run(
            f"printf '%s' {shlex.quote(unit)} | "
            f"sudo tee /etc/systemd/system/mnt-corvus.mount >/dev/null && "
            f"sudo systemctl enable --now mnt-corvus.mount"
        )
    print(f"VM {target!r} started on {name} ({subnet}) with source mounted")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("target")
    parser.add_argument("--ssh-key", type=Path, default=HOST_TEST_KEY_PATH)
    args = parser.parse_args()
    try:
        create(args.target, args.ssh_key)
    except (RuntimeError, OSError, ValueError, subprocess.SubprocessError) as error:
        print(
            (
                f"{error}\n"
                f"Creation may be incomplete; run make dev-node-vm-clean with the same DEV_NODE_VM before retrying."
            ),
            file=sys.stderr,
        )
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
