# Gentoo images

The [gentoo-rescue project](https://github.com/vonabarak/gentoo-rescue) builds
and publishes the reusable glibc/systemd and musl/OpenRC builders, headless
images, musl/OpenRC minimal base, and shared `corvus-test-node-base`. This
directory owns the verified downloads and applicable runtime templates. The
account overlays live in the sibling `corvus-test-node` and `corvus-test-vm` directories.

```sh
make image IMAGE=gentoo-glibc-systemd-headless
make image IMAGE=gentoo-glibc-systemd-headless-cloudinit
make image IMAGE=corvus-test-node
```

Run these commands from the Corvus root. Use `make -C yaml/gentoo` or
`make -C yaml/gentoo download-all` to import all eight images. The test-node recipe prepares
the glibc builder and shared node base. The test VM prepares the
musl builder and minimal base. Normal builds read each dependency's published SHA-256 manifest
and import the disk if its checksum changed. Ensure targets fill missing
disks and templates. Imports read the public `/latest/` URLs and register the
verified disks in Corvus with `:stable`. To populate those tags on an existing
installation, import all eight images, then run `make image IMAGE=corvus-test-node`
and `make image IMAGE=corvus-test-vm` from the Corvus root. If tests use locally
managed `gentoo-rescue` or `corvus-test-node-full` images, assign `stable` to
the verified version of each with `crv disk tag <image-id> stable`.

See the [Corvus Gentoo recipe guide](../../doc/image-builder.md).
