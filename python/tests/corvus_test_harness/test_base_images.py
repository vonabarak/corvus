"""Coverage for targeted lookup and pinned inner placements."""

from contextlib import closing
from pathlib import Path
from types import SimpleNamespace
from typing import cast
from unittest.mock import MagicMock

import pytest
from corvus_client import DiskNotFound
from corvus_test_harness import base_images, cases
from corvus_test_harness.cases import IntegrationTestCase
from corvus_test_harness.outer import CrvError, JsonObject
from corvus_test_harness.topology import NodeRole, TestNode, Topology


def outer_disk(path: Path, version: int = 42) -> JsonObject:
    return {
        "name": "alpine",
        "format": "qcow2",
        "id": version,
        "placements": [{"file_path": str(path)}],
    }


def test_class_pins_selected_version_for_staging(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    crv, client, alpha, beta = (MagicMock() for _ in range(4))
    alpha.name, beta.name, beta.short_name = "outer-alpha", "outer-beta", "beta"
    alpha.short_name = "alpha"
    alpha.client.return_value = client
    backing = tmp_path / "published.qcow2"
    backing.touch()
    (tmp_path / "unrelated.qcow2").touch()
    crv.disk_show.return_value = outer_disk(backing)
    crv.vm_exec.return_value = {"exitcode": 0}
    inner_disk = MagicMock()
    client.disks.get.side_effect = [DiskNotFound("missing"), inner_disk]
    client.disks.register.return_value.show.return_value.id = 77

    class Case(IntegrationTestCase):
        @property
        def topology(self) -> Topology:
            return cast(Topology, SimpleNamespace(crv=crv))

        @property
        def nodes(self) -> list[TestNode]:
            return [alpha, beta]

    topology = MagicMock()
    topology.__enter__.return_value = topology
    topology.nodes = [alpha]
    alpha.role = NodeRole.FULL_STACK
    monkeypatch.setattr(cases, "Topology", lambda *args, **kwargs: topology)
    monkeypatch.setattr(
        base_images,
        "resolve_test_image",
        lambda crv, selector: base_images.resolve_image(crv, selector, tmp_path),
    )
    Case.NODES = ("alpha",)
    Case.base_images = ["alpine:3.21", "alpine:3.21"]
    case = Case()
    with closing(
        Case._class_topology_lifecycle(crv, MagicMock(), MagicMock(), "network")
    ) as fixture:
        next(fixture)
        pinned = case.registered_base_image("alpine:3.21")
        crv.disk_show.return_value = outer_disk(tmp_path / "unrelated.qcow2", 43)
        case.stage_base_images_on(1, "alpine:3.21")
        assert Case().registered_base_image("alpine:3.21") == pinned
        assert pinned.image.outer_id == 42
        crv.disk_show.assert_called_once_with("alpine:3.21")
        crv.disk_list.assert_not_called()
        path = str(pinned.image.guest_path)
        client.disks.register.assert_called_once_with(
            "alpine:3.21", path, format="qcow2", node="alpha"
        )
        assert client.disks.get.call_args.args == (77,)
        inner_disk.register_placement.assert_called_once_with(path, node="beta")


def test_reuses_file_for_new_tag(tmp_path: Path) -> None:
    crv, client = MagicMock(), MagicMock()
    path = tmp_path / "selected.qcow2"
    path.touch()
    crv.disk_show.return_value = outer_disk(path)
    image = base_images.resolve_image(crv, "alpine:stable", tmp_path)
    inner_disk = MagicMock()
    client.disks.get.side_effect = [DiskNotFound("missing"), inner_disk]
    client.disks.list.return_value = [
        SimpleNamespace(
            name="alpine",
            id=77,
            placements=[SimpleNamespace(file_path=str(image.guest_path))],
        )
    ]
    assert base_images.register_image(client, image).disk_id == 77
    inner_disk.tag.assert_called_once_with("stable")
    assert client.disks.get.call_args.args == (77,)
    client.disks.register.assert_not_called()


def test_missing_and_ambiguous_placements(tmp_path: Path) -> None:
    crv = MagicMock()
    path = tmp_path / "selected.qcow2"
    crv.disk_show.return_value = outer_disk(path)
    with pytest.raises(base_images.ImageUnavailable):
        base_images.resolve_image(crv, "alpine:stable", tmp_path)
    path.touch()
    other = tmp_path / "other.qcow2"
    other.touch()
    crv.disk_show.return_value["placements"].append({"file_path": str(other)})
    with pytest.raises(ValueError, match="Ambiguous"):
        base_images.resolve_image(crv, "alpine:stable", tmp_path)


def test_requires_explicit_tag() -> None:
    crv = MagicMock()
    with pytest.raises(ValueError, match="name:tag"):
        base_images.resolve_image(crv, "alpine")
    crv.disk_show.assert_not_called()


def test_missing_tag_has_no_fallback() -> None:
    crv = MagicMock()
    crv.disk_show.side_effect = CrvError(
        [], 1, '{"status":"error","error":"rpc_error","code":"disk_not_found"}', ""
    )
    with pytest.raises(base_images.ImageUnavailable, match="alpine:stable"):
        base_images.resolve_image(crv, "alpine:stable")
    crv.disk_show.assert_called_once_with("alpine:stable")
    crv.disk_list.assert_not_called()


def test_rejects_overlay_header(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    path = tmp_path / "overlay.qcow2"
    path.touch()
    crv = MagicMock()
    crv.disk_show.return_value = outer_disk(path)
    inspect = MagicMock(
        return_value=SimpleNamespace(stdout='{"backing-filename": "/host/base.qcow2"}')
    )
    monkeypatch.setattr("corvus_test_harness.base_images.subprocess.run", inspect)
    with pytest.raises(base_images.ImageUnavailable, match="is an overlay"):
        base_images.resolve_image(crv, "alpine:3.21", tmp_path, standalone=True)
    inspect.assert_called_once()


def test_preparation_repairs_only_missing_or_overlayed_images(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    from corvus_test_harness import prepare_images

    crv = MagicMock(binary="/usr/bin/crv")
    monkeypatch.setattr(
        prepare_images, "IMAGE_RECIPES", {"a:1": "a", "b:1": "b", "c:1": "c"}
    )
    resolve = MagicMock(
        side_effect=[
            None,
            base_images.ImageMissing("missing"),
            base_images.ImageUnavailable("overlay"),
            None,
            None,
        ]
    )
    run = MagicMock()
    monkeypatch.setattr(prepare_images, "resolve_image", resolve)
    monkeypatch.setattr("corvus_test_harness.prepare_images.subprocess.run", run)
    prepare_images.prepare_images(crv)
    assert [call.args[0][:3] for call in run.call_args_list] == [
        ["make", "image-ensure", "IMAGE=b"],
        ["make", "image-rebuild", "IMAGE=c"],
    ]
    assert [call.args[1] for call in resolve.call_args_list] == [
        "a:1",
        "b:1",
        "c:1",
        "b:1",
        "c:1",
    ]
