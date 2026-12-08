# Gentoo images

The [gentoo-rescue project](https://github.com/vonabarak/gentoo-rescue) builds
and publishes the reusable glibc/systemd and musl/OpenRC builders, headless
images, musl/OpenRC minimal base, and shared `corvus-test-node-base`. This
directory owns the verified downloads and applicable runtime templates in
`imports/`, plus the account overlays for the Corvus integration images.

```sh
make image IMAGE=gentoo-glibc-systemd-headless
make image IMAGE=gentoo-glibc-systemd-headless-cloudinit
make image IMAGE=corvus-test-node
```

Run these commands from the Corvus root. The test-node recipe prepares
the glibc builder and shared node base. The test VM prepares the
musl builder and minimal base. Normal builds read each dependency's published SHA-256 manifest
and import the disk if its checksum changed. Ensure targets fill missing
disks and templates.

See the [Corvus Gentoo recipe guide](../../doc/image-builder.md).
