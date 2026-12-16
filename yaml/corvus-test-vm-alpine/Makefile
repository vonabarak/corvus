DISKS := corvus-test-vm-alpine
TEMPLATES := corvus-test-vm-alpine-bake
PIPELINE := corvus-test-vm-alpine.yml

IMAGE_POLICY ?= update
BUILD_DEPENDENCIES := build-dependencies

include ../image.mk

.PHONY: build-dependencies

# Refresh upstream inputs for build; ensure only fills missing outputs.
build-dependencies:
	+$(MAKE) -C ../gentoo build IMAGE=musl-openrc-builder IMAGE_POLICY=$(IMAGE_POLICY)

dependencies:
	+$(MAKE) -C ../gentoo ensure IMAGE=musl-openrc-builder
