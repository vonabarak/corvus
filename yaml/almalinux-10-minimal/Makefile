DISKS := almalinux-10-minimal
TEMPLATES := almalinux-10-minimal-bake almalinux-10-minimal
PIPELINE := almalinux-10-minimal.yml

IMAGE_POLICY ?= update
BUILD_DEPENDENCIES := build-dependencies

include ../image.mk

.PHONY: build-dependencies

# Refresh upstream inputs for build; ensure only fills missing outputs.
build-dependencies:
	+$(MAKE) -C ../gentoo build IMAGE=musl-openrc-builder IMAGE_POLICY=$(IMAGE_POLICY)
	+$(MAKE) -C ../almalinux-10-media build IMAGE_POLICY=$(IMAGE_POLICY)

dependencies:
	+$(MAKE) -C ../gentoo ensure IMAGE=musl-openrc-builder
	+$(MAKE) -C ../almalinux-10-media ensure
