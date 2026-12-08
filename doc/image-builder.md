# Gentoo image builder

[gentoo-rescue](https://github.com/vonabarak/gentoo-rescue) owns the reusable Gentoo
builders, headless images, and the shared `corvus-test-node-base` image. Its
`corvus-test-node-full` development image uses the same base and installs
Corvus executables. See the gentoo-rescue build guide for package, cache, and
Cloud-init settings.

Corvus verifies the published SHA-256 manifests before importing the reusable
disks. Its offline overlays add the local integration accounts and SSH keys.
The glibc builder configures the outer node and the musl builder configures the
inner Gentoo guest.

```sh
make image IMAGE=corvus-test-node
make image IMAGE=corvus-test-vm
```

See [image builds](test-images.md) for dependency handling and lifecycle commands.
