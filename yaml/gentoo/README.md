# Gentoo images

Each recipe directory contains its YAML pipeline, Python build entry points,
and private assets. Shared kernel configuration lives in `common/kernel`.
Check out Imgkiln next to Corvus at `../imgkiln` relative to the Corvus root.
The root `imgkiln` symlink lets the tools use that checkout directly.
[Imgkiln repository](https://github.com/vonabarak/imgkiln)

Publish the native builders with `make build IMAGE=glibc-systemd-builder`
and `make build IMAGE=musl-openrc-builder` from this directory. Each overlays
its registered headless cloud-init seed, adds build tools, and leaves the
local Gentoo repository empty.

Use `make build IMAGE=glibc-systemd-headless` from this directory, or
`make image IMAGE=gentoo-glibc-systemd-headless` from the repository root.
Use `make plan IMAGE=musl-openrc-headless` to inspect both stage sequences.
Headless recipes use separate `build-base.py` and `build-cloudinit.py` scripts;
other build recipes use `build.py`. Bundles are generated beside their sources.

`build` applies the selected image policy. `ensure` fills missing outputs.
Consumer recipes check for their registered builder. The upstream cloud
image has a dedicated import recipe.

Guest runtime shell hooks remain assets, not image-building orchestration.
See [Corvus Gentoo recipe guide](../../doc/image-builder.md).
