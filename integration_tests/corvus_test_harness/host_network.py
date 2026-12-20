"""Allocate local Corvus networks without overlapping host IPv4 state."""

from __future__ import annotations

import fcntl
import json
import os
import subprocess
from collections.abc import Generator
from contextlib import contextmanager
from ipaddress import IPv4Interface, IPv4Network, ip_network
from pathlib import Path
from string import ascii_lowercase, digits
from typing import cast

from .host_access import private_directory
from .outer import Crv, JsonObject

POOL = IPv4Network("10.91.0.0/16")


@contextmanager
def allocation_lock() -> Generator[None]:
    """Serialize selection through startup across local harness invocations."""
    root = private_directory(
        Path("/tmp") / f"corvus-harness-network-{os.getuid()}",
        create=True,
    )
    fd = os.open(
        root / "allocation.lock", os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600
    )
    with os.fdopen(fd, "r+") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        yield


def _ip(*args: str) -> list[JsonObject]:
    return cast(
        list[JsonObject],
        json.loads(subprocess.check_output(["ip", "-j", *args], text=True, timeout=10)),
    )


def _host_addresses() -> Generator[tuple[str, IPv4Interface]]:
    for link in _ip("-4", "addr", "show"):
        for addr in cast(list[JsonObject], link["addr_info"]):
            yield (
                str(link["ifname"]),
                IPv4Interface(f"{addr['local']}/{addr['prefixlen']}"),
            )


def _host_routes() -> Generator[tuple[str, IPv4Network]]:
    for route in _ip("-4", "route", "show", "table", "all"):
        destination = route.get("dst", "default")
        if destination not in ("default", "0.0.0.0/0"):
            yield str(route.get("dev", "")), IPv4Network(str(destination), strict=False)


def pick_subnet(networks: list[JsonObject]) -> str:
    occupied = [
        ip_network(str(network["subnet"]), strict=False)
        for network in networks
        if network.get("subnet")
    ]
    occupied.extend(address.network for _, address in _host_addresses())
    occupied.extend(subnet for _, subnet in _host_routes())
    for candidate in POOL.subnets(new_prefix=24):
        if all(
            subnet.version != 4 or not candidate.overlaps(subnet) for subnet in occupied
        ):
            return str(candidate)
    raise RuntimeError(
        f"No free /24 under {POOL}. Check Corvus networks and host IPv4 addresses "
        f"and routes. Use make integration-tests-clean to remove retained test networks."
    )


def bridge_name(crv: Crv, name: str) -> str:
    for network in crv.network_list():
        if network.get("name") == name:
            network_id = network.get("id")
            if type(network_id) is int and network_id > 0:
                # Match Corvus.NetAgentClient.Spec.corvusBridgeName.
                suffix = ""
                while network_id:
                    network_id, digit = divmod(network_id, 36)
                    suffix = (digits + ascii_lowercase)[digit] + suffix
                return f"corvus-br-{suffix}"
    raise RuntimeError(f"Could not determine the bridge for Corvus network {name!r}")


def verify_network(crv: Crv, name: str, subnet: str) -> None:
    bridge = bridge_name(crv, name)
    network = IPv4Network(subnet)
    gateway = IPv4Interface(f"{network.network_address + 1}/{network.prefixlen}")
    addresses = list(_host_addresses())
    conflicts = [
        f"{dev} address {addr}"
        for dev, addr in addresses
        if dev != bridge and network.overlaps(addr.network)
    ]
    conflicts.extend(
        f"{dev or '(no device)'} route {route}"
        for dev, route in _host_routes()
        if dev != bridge and network.overlaps(route)
    )
    label = f"Corvus network {name!r} ({subnet}, {bridge})"
    if conflicts:
        raise RuntimeError(
            f"{label} overlaps host configuration: {', '.join(conflicts)}"
        )
    if (bridge, gateway) not in addresses:
        raise RuntimeError(f"{label} does not have gateway address {gateway}")
    probe = str(network.network_address + 2)
    routes = _ip("-4", "route", "get", probe)
    if not routes or routes[0].get("dev") != bridge:
        raise RuntimeError(f"{label} has unexpected host route to {probe}: {routes}")


def verify_bridge_removed(bridge: str) -> None:
    if any(link["ifname"] == bridge for link in _ip("link", "show")):
        raise RuntimeError(
            f"Host bridge {bridge} still exists after stopping its network"
        )
