from pathlib import Path
from unittest.mock import MagicMock, call

import pytest
from corvus_test_harness import base_images, devnode_images
from corvus_test_harness.outer import Crv
from corvus_test_harness.transport import VsockTcpRelay


@pytest.mark.parametrize("failure", [None, "certs", "connect", "register"])
def test_command_cleanup(
    monkeypatch: pytest.MonkeyPatch,
    failure: str | None,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
) -> None:
    crv, relay, client = (MagicMock() for _ in range(3))
    crv.vm_show.return_value = {
        "id": 1,
        "name": "corvus-dev-node",
        "status": "running",
        "vsock_cid": 44,
    }
    monkeypatch.setattr(Crv, "autodetect", lambda: crv)
    certs = tmp_path / "client"
    certs.mkdir(mode=0o700)
    for name in ("ca.crt", "corvus-client.crt", "corvus-client.key"):
        (certs / name).write_bytes(b"credential")
        (certs / name).chmod(0o600)

    def certificate_directory(details: object) -> Path:
        if failure == "certs":
            raise RuntimeError("Missing host certificates; run make dev-node-vm-setup")
        return certs

    monkeypatch.setattr(devnode_images, "certificate_directory", certificate_directory)
    relay.__enter__.return_value = relay
    monkeypatch.setattr(VsockTcpRelay, "start", lambda cid: relay)
    paths: list[Path] = []

    def connect(
        r: VsockTcpRelay, *, cert_dir: Path, tls: bool, ensure_self_node: bool
    ) -> MagicMock:
        assert r is relay
        assert tls is True
        assert ensure_self_node is False
        directory = cert_dir
        paths.append(directory)
        assert directory.stat().st_mode & 0o777 == 0o700
        assert (directory / "corvus-client.key").stat().st_mode & 0o777 == 0o600
        if failure == "connect":
            raise RuntimeError("connection failed")
        return client

    monkeypatch.setattr(devnode_images, "open_client", connect)
    resolve = MagicMock(side_effect=base_images.ImageUnavailable("fixture unavailable"))
    if failure == "register":
        resolve.side_effect = RuntimeError("registration failed")
    monkeypatch.setattr(base_images, "resolve_image", resolve)
    result = devnode_images.main([])
    assert result == (1 if failure else 0)
    assert all(path.exists() for path in paths)
    assert (certs / "corvus-client.key").read_bytes() == b"credential"
    if failure != "certs":
        relay.__exit__.assert_called_once()
    if failure not in ("certs", "connect"):
        client.close.assert_called_once()
    if failure is None:
        assert resolve.call_args_list == [
            call(crv, selector) for selector in devnode_images.DEV_NODE_IMAGES
        ]
    if failure == "certs":
        assert "dev-node-vm-setup" in capsys.readouterr().err
    if failure is None:
        assert "fixture unavailable" in capsys.readouterr().out


def test_stopped_vm(
    monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    crv = MagicMock()
    crv.vm_show.return_value = {
        "id": 1,
        "name": "manual",
        "status": "stopped",
        "vsock_cid": 44,
    }
    monkeypatch.setattr(Crv, "autodetect", lambda: crv)
    assert devnode_images.main(["--vm", "manual"]) == 1
    assert "must be started" in capsys.readouterr().err
