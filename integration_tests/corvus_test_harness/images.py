"""Session-scoped check that the integration-test image is in place.

This module is a *precondition check only* — it confirms the
`corvus-test-node` disk is already registered with the outer daemon
and fails fast otherwise. Image baking lives entirely in the
Makefile (`make image IMAGE=corvus-test-node`); running it
from inside a pytest fixture used to race under pytest-xdist
because session scope is per-worker, so two workers could both
spawn `crv build` against the same outer daemon when the disk was
missing.

The recipe also publishes a template for interactive inspection. The harness
instead creates each VM through inline `apply` YAML with per-run shares;
see `topology.py`.

Build path (run once per machine, lives outside pytest):

    make image IMAGE=corvus-test-node
    make image-rebuild IMAGE=corvus-test-node
"""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

from .base_images import resolve_test_image
from .outer import Crv

# The base disk name must match the `target.name` in the YAML.
DISK_NAME = "corvus-test-node:latest"

# The YAML file relative to the repo root.
DEFAULT_YAML = (
    Path(__file__).resolve().parents[2]
    / "yaml"
    / "corvus-test-node"
    / "corvus-test-node.yml"
)


@dataclass(frozen=True)
class ImageReady:
    disk_name: str
    yaml_path: Path

    @classmethod
    def ensure(
        cls,
        crv: Crv,
        *,
        yaml_path: Path | None = None,
        disk_name: str = DISK_NAME,
    ) -> ImageReady:
        """Confirm `disk_name` is registered with the outer daemon.

        Returns an `ImageReady` record on success. Raises
        `RuntimeError` with a pointer to the right `make` target
        when the disk is missing — the build path lives in the
        Makefile, not here, so two pytest-xdist workers can't race
        on it.
        """
        path = yaml_path or DEFAULT_YAML
        if not path.is_file():
            raise FileNotFoundError(f"integration-test YAML not found at {path}")
        resolve_test_image(crv, disk_name)
        return cls(disk_name=disk_name, yaml_path=path)
