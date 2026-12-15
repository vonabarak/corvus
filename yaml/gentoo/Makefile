IMAGE ?= glibc-systemd-headless
IMPORTS := corvus-test-node-base glibc-systemd-builder glibc-systemd-headless glibc-systemd-headless-cloudinit musl-openrc-builder musl-openrc-minimal musl-openrc-headless musl-openrc-headless-cloudinit
ifeq ($(filter $(IMAGE),$(IMPORTS)),)
$(error Unknown IMAGE '$(IMAGE)')
endif

IMAGE_POLICY ?= update
IMAGE_FAMILY := $(if $(filter corvus-test-node-base,$(IMAGE)),$(IMAGE),gentoo-$(IMAGE))
DISKS := $(IMAGE_FAMILY):stable
ifneq ($(findstring headless,$(IMAGE)),)
TEMPLATES := gentoo-$(IMAGE) gentoo-$(IMAGE)-uefi
endif
include ../image.mk

.DEFAULT_GOAL := download-all
.PHONY: download-all
download-all:
	+@for image in $(IMPORTS); do $(MAKE) --no-print-directory build IMAGE=$$image IMAGE_POLICY=$(IMAGE_POLICY) || exit $$?; done

CURL ?= curl
publish:
	@sha=$$("$(CURL)" --fail --silent --show-error --max-time 30 "https://gentoo-rescue.v7k.me/$(IMAGE_FAMILY)/latest/$(IMAGE_FAMILY).qcow2.sha256" \
	  | awk -v file="$(IMAGE_FAMILY).qcow2" 'NF == 2 && length($$1) == 64 && $$1 !~ /[^[:xdigit:]]/ && $$2 == file { print $$1 }'); \
	[[ "$$sha" =~ ^[[:xdigit:]]{64}$$ ]] || { echo "Invalid checksum for $(DISKS)" >&2; exit 1; }; \
	"$(CRV)" build $(IMAGE).yml --var image_if_exists=$(IMAGE_POLICY) --var sha256="$$sha" --wait; \
	disk=$$("$(CRV)" -o json disk show "$(DISKS)"); \
	id=$$(jq -er '.id | numbers' <<< "$$disk"); \
	backing=$$(jq -r '.backing_image | type' <<< "$$disk"); \
	if [[ "$$backing" != null ]]; then \
	  "$(CRV)" disk rebase "$$id"; \
	fi

PYTHON ?= $(if $(wildcard ../../.venv/bin/python),$(abspath ../../.venv/bin/python),python3)
.PHONY: test
test:
	"$(PYTHON)" -m pytest ../../python/tests/gentoo_recipes
