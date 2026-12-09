DISKS := corvus-test-node
TEMPLATES := corvus-test-node-bake corvus-test-node
PIPELINE := corvus-test-node.yml
IMPORT_DEPS := glibc-systemd-builder corvus-test-node-base

IMAGE_POLICY ?= update
BUILD_DEPENDENCIES := build-dependencies
LOCAL_PREREQUISITES += test-node-key

include ../image.mk

.PHONY: build-dependencies test-node-key
build-dependencies:
	+@for dependency in $(IMPORT_DEPS); do $(MAKE) -C ../gentoo --no-print-directory build IMAGE=$$dependency IMAGE_POLICY=$(IMAGE_POLICY) || exit $$?; done

dependencies:
	+@for dependency in $(IMPORT_DEPS); do $(MAKE) -C ../gentoo --no-print-directory ensure IMAGE=$$dependency || exit $$?; done

test-node-key:
	+$(MAKE) -C ../../integration_tests/keys build
