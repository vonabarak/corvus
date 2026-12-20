"""Development VM network allocation and lifecycle."""

import json
import tempfile
from pathlib import Path
from unittest.mock import MagicMock, call

import pytest
from corvus_test_harness import devnode_create as creation
from corvus_test_harness import host_access as access
from corvus_test_harness import host_network
from corvus_test_harness.outer import Crv, CrvError, JsonObject


def test_subnet_skips_overlapping_ranges(monkeypatch: pytest.MonkeyPatch) -> None:
    def ip(*args: str) -> list[JsonObject]:
        if args == ("-4", "addr", "show"):
            # The stale bridge is absent from Corvus and has no carrier.
            return [
                {
                    "ifname": "corvus-br-nl",
                    "operstate": "DOWN",
                    "addr_info": [{"local": "10.91.0.1", "prefixlen": 24}],
                }
            ]
        assert args == ("-4", "route", "show", "table", "all")
        return [
            {"dst": "default", "dev": "eth0"},
            {"dst": "10.91.1.8/29", "dev": "tun0", "table": 200},
        ]

    monkeypatch.setattr(host_network, "_ip", ip)
    assert (
        host_network.pick_subnet([{"subnet": "10.91.2.0/23"}, {"subnet": "::/0"}])
        == "10.91.4.0/24"
    )
    with pytest.raises(RuntimeError, match="No free"):
        host_network.pick_subnet([{"subnet": "10.91.0.0/16"}])


@pytest.mark.parametrize("route_device", ["corvus-br-16", "corvus-br-nl"])
def test_verify_network_checks_selected_route(
    monkeypatch: pytest.MonkeyPatch, route_device: str
) -> None:
    def ip(*args: str) -> list[JsonObject]:
        if args == ("-4", "addr", "show"):
            return [
                {
                    "ifname": "corvus-br-16",
                    "addr_info": [{"local": "10.91.0.1", "prefixlen": 24}],
                }
            ]
        if args == ("-4", "route", "show", "table", "all"):
            return [{"dst": "10.91.0.0/24", "dev": "corvus-br-16"}]
        assert args == ("-4", "route", "get", "10.91.0.2")
        return [{"dev": route_device}]

    monkeypatch.setattr(host_network, "_ip", ip)
    crv = MagicMock()
    crv.network_list.return_value = [{"id": 42, "name": "test"}]
    if route_device == "corvus-br-16":
        host_network.verify_network(crv, "test", "10.91.0.0/24")
    else:
        with pytest.raises(RuntimeError, match=r"unexpected host route.*corvus-br-nl"):
            host_network.verify_network(crv, "test", "10.91.0.0/24")


def test_create_replaces_template_interface_before_start(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    monkeypatch.setattr(tempfile, "gettempdir", lambda: str(tmp_path))
    crv = MagicMock()
    shell = MagicMock()
    crv.attach_mock(shell, "shell")
    key = tmp_path / "ssh-key"
    key.touch()
    details: JsonObject = {"id": 42, "name": "dev", "net_ifs": [{"id": 7}]}
    crv.vm_show.side_effect = [
        CrvError([], 1, json.dumps({"code": "vm_not_found"}), ""),
        details,
        {**details, "status": "running", "vsock_cid": 42},
    ]
    crv.network_list.return_value = [{"subnet": "10.91.0.0/24"}]
    monkeypatch.setattr(Crv, "autodetect", lambda: crv)
    monkeypatch.setattr(host_network, "_ip", lambda *args: [])
    monkeypatch.setattr(creation, "verify_network", lambda *args: None)
    monkeypatch.setattr(creation, "inner_binary", lambda: tmp_path / "bin/crv")
    monkeypatch.setattr(creation, "NodeShell", lambda **kwargs: shell)
    documents = []
    crv.apply.side_effect = lambda path, **kwargs: documents.append(
        json.loads(Path(path).read_text())
    )
    creation.create("dev", key)
    assert documents[0]["networks"][0]["subnet"] == "10.91.1.0/24"
    calls = [call.args for call in crv.run.call_args_list]
    assert (
        calls.index(("net-if", "remove", "dev", "7"))
        < calls.index(("net-if", "add", "dev", "--network", "corvus-dev-node-42"))
        < calls.index(("vm", "start", "dev", "--wait"))
    )
    assert (
        access.read_metadata(access.vm_state(details) / "network.json")["network"]
        == "corvus-dev-node-42"
    )
    start = call.run("vm", "start", "dev", "--wait", timeout=120)
    assert crv.mock_calls.index(start) < crv.mock_calls.index(call.shell.wait_ready())
    assert "systemctl enable --now mnt-corvus.mount" in shell.run.call_args.args[0]


def test_cleanup_retries_network_after_vm_deleted(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    monkeypatch.setattr(tempfile, "gettempdir", lambda: str(tmp_path))
    state = access.vm_state({"id": 42}, create=True)
    access.publish_metadata(
        state,
        {"vm_id": 42, "vm_name": "dev", "network": "corvus-dev-node-42"},
        filename="network.json",
    )
    crv = MagicMock()
    crv.vm_show.side_effect = CrvError([], 1, json.dumps({"code": "vm_not_found"}), "")
    crv.network_list.return_value = [
        {"name": "corvus-dev-node-42", "running": True},
        {"name": "corvus", "running": True},
    ]
    monkeypatch.setattr(Crv, "autodetect", lambda: crv)
    crv.network_delete.side_effect = RuntimeError("failed")
    with pytest.raises(RuntimeError, match="failed"):
        access.clean("dev")
    assert state.exists()
    crv.network_delete.side_effect = None
    access.clean("dev")
    assert not state.exists()
    crv.network_stop.assert_called_with("corvus-dev-node-42")
    crv.network_delete.assert_called_with("corvus-dev-node-42")
