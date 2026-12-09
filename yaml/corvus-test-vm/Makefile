DISKS := corvus-test-vm
TEMPLATES := corvus-test-vm-bake
PIPELINE := corvus-test-vm.yml
IMPORT_DEPS := musl-openrc-builder musl-openrc-minimal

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
