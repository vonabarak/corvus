import os
import shutil
from pathlib import Path

from imgkiln.core import BuildContext, BuildManager, ImageRecipe
from imgkiln.gentoo import CachedRepositoryStage, Settings, remove
from imgkiln.gentoo.builders import (
    BuilderIdentityStage,
    BuilderToolsStage,
    BuilderWorkspaceStage,
)


class CachedBuilderIdentityStage(BuilderIdentityStage):
    """Keep the selected Gentoo tree on the builder disk."""

    def clean(self, context: BuildContext) -> None:
        super().clean(context)
        relative = "var/db/repos/gentoo"
        remove(context.root, relative, keep_directory=True)
        shutil.copytree(
            Path("/") / relative,
            context.root / relative,
            symlinks=True,
            dirs_exist_ok=True,
        )


def build_recipe(settings):
    return ImageRecipe(
        [
            stage(settings)
            for stage in (
                BuilderWorkspaceStage,
                CachedRepositoryStage,
                BuilderToolsStage,
                CachedBuilderIdentityStage,
            )
        ]
    )


if __name__ == "__main__":
    settings = Settings(
        name="gentoo-glibc-systemd-builder-cloudinit",
        disk=Path("/dev/vdb"),
        cache=Path("/mnt/corvus-cache"),
        kernel_config=Path("/run/corvus-kernel-config"),
        libc="glibc",
        init="systemd",
        use_binary=os.environ.get("USEPKG", "true") == "true",
        fetch_binary=os.environ.get("GETBINPKG", "true") == "true",
    )
    context = BuildContext(Path("/"))
    manager = BuildManager()
    recipe = build_recipe(settings)
    if os.environ.get("IMAGE_BUILD_PLAN") == "1":
        print("\n".join(manager.plan(recipe, context)))
    else:
        manager.run(recipe, context)
