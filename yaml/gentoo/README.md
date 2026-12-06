# Gentoo images

The [gentoo-rescue project](https://github.com/vonabarak/gentoo-rescue) builds
and publishes the reusable glibc/systemd and musl/OpenRC builders, headless
images, and musl/OpenRC minimal base. This directory owns their verified downloads and runtime templates
in `imports/` and builds the three Corvus development and integration images.

```sh
make image IMAGE=gentoo-glibc-systemd-headless
make image IMAGE=gentoo-glibc-systemd-headless-cloudinit
make image IMAGE=corvus-test-node
```

Run these commands from the Corvus root. The test-node and development recipes
prepare the glibc builder and plain headless base. The test VM prepares the
musl builder and minimal base. Normal builds read each dependency's published SHA-256 manifest
and import the disk if its checksum changed. Ensure targets fill missing
disks and templates.

See the [Corvus Gentoo recipe guide](../../doc/image-builder.md).
