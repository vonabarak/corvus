IMAGE ?= glibc-systemd-headless
IMPORTS := corvus-test-node-base glibc-systemd-builder glibc-systemd-headless glibc-systemd-headless-cloudinit musl-openrc-builder musl-openrc-minimal musl-openrc-headless musl-openrc-headless-cloudinit
TEST_IMAGES := corvus-test-node corvus-test-vm
ifeq ($(filter $(IMAGE),$(IMPORTS) $(TEST_IMAGES)),)
$(error Unknown IMAGE '$(IMAGE)')
endif

IMAGE_POLICY ?= update
ifneq ($(filter $(IMAGE),$(IMPORTS)),)
DISKS := $(if $(filter corvus-test-node-base,$(IMAGE)),$(IMAGE),gentoo-$(IMAGE))
ifneq ($(findstring headless,$(IMAGE)),)
TEMPLATES := gentoo-$(IMAGE) gentoo-$(IMAGE)-uefi
endif
include ../image.mk

CURL ?= curl
publish:
	@sha=$$("$(CURL)" --fail --silent --show-error --max-time 30 "https://gentoo-rescue.v7k.me/$(DISKS)/latest/$(DISKS).qcow2.sha256" \
	  | awk -v file="$(DISKS).qcow2" 'NF == 2 && length($$1) == 64 && $$1 !~ /[^[:xdigit:]]/ && $$2 == file { print $$1 }'); \
	[[ "$$sha" =~ ^[[:xdigit:]]{64}$$ ]] || { echo "Invalid checksum for $(DISKS)" >&2; exit 1; }; \
	"$(CRV)" build imports/$(IMAGE).yml --var image_if_exists=$(IMAGE_POLICY) --var sha256="$$sha" --wait
else
DISKS := $(IMAGE)
TEMPLATES := $(IMAGE)-bake $(filter corvus-test-node,$(IMAGE))
PIPELINE := $(IMAGE)/$(IMAGE).yml
IMPORT_DEPS := $(if $(filter corvus-test-vm,$(IMAGE)),musl-openrc-builder musl-openrc-minimal,glibc-systemd-builder corvus-test-node-base)
BUILD_DEPENDENCIES := build-dependencies

# The key is a local input, not an image dependency; generate it before publication.
LOCAL_PREREQUISITES += test-node-key
.PHONY: test-node-key
test-node-key:
	+$(MAKE) -C ../../integration_tests/keys build

include ../image.mk

.PHONY: build-dependencies
build-dependencies:
	+@for dependency in $(IMPORT_DEPS); do $(MAKE) --no-print-directory build IMAGE=$$dependency IMAGE_POLICY=$(IMAGE_POLICY) || exit $$?; done

dependencies:
	+@for dependency in $(IMPORT_DEPS); do $(MAKE) --no-print-directory ensure IMAGE=$$dependency || exit $$?; done

endif

PYTHON ?= $(if $(wildcard ../../.venv/bin/python),$(abspath ../../.venv/bin/python),python3)
.PHONY: test
test:
	"$(PYTHON)" -m pytest ../../python/tests/gentoo_recipes
