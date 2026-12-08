#!/bin/sh
set -eu

root=/mnt/sysroot
partition=/dev/vdb3
inputs=/run/corvus-test-node
test -s "$inputs/authorized_keys"
test -b "$partition"
test "$(blkid -s TYPE -o value "$partition")" = ext4
mkdir -p "$root"
mount "$partition" "$root"
trap 'umount "$root"' EXIT

if chroot "$root" id corvus >/dev/null 2>&1; then
    chroot "$root" usermod -aG wheel,kvm corvus
else
    chroot "$root" useradd -m -s /bin/bash -G wheel,kvm corvus
fi
uid=$(chroot "$root" id -u corvus)
gid=$(chroot "$root" id -g corvus)
chown "$uid:$gid" "$root/home/corvus"
install -d -m 0755 -o "$uid" -g "$gid" \
    "$root/home/corvus/VMs" "$root/home/corvus/VMs/BaseImages" \
    "$root/home/corvus/VMs/BaseImagesRO" "$root/etc/corvus"
install -d -m 0700 -o "$uid" -g "$gid" "$root/home/corvus/.ssh"
install -m 0600 -o "$uid" -g "$gid" "$inputs/authorized_keys" \
    "$root/home/corvus/.ssh/authorized_keys"
install -d -m 0750 "$root/etc/sudoers.d"
install -m 0440 "$inputs/wheel-nopasswd" "$root/etc/sudoers.d/corvus"
chroot "$root" visudo -cf /etc/sudoers
sync
