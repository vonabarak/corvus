# Select a complete recipe, including its cloud-init variants and templates.
.DEFAULT_GOAL := all
IMAGE ?= glibc-systemd-headless
IMAGES := corvus-test musl-openrc-headless glibc-systemd-builder corvus-test-node glibc-systemd-headless corvus-test-vm musl-openrc-builder glibc-systemd-upstream-cloudinit
ifneq ($(words $(IMAGE)),1)
$(error Select one IMAGE from: $(IMAGES))
endif
ifneq ($(filter $(IMAGES),$(IMAGE)),$(IMAGE))
$(error Unknown IMAGE '$(IMAGE)'. Use: $(IMAGES))
endif

DISKS_glibc-systemd-upstream-cloudinit := gentoo-glibc-systemd-upstream-cloudinit
DISKS_glibc-systemd-builder := gentoo-glibc-systemd-builder
DISKS_glibc-systemd-headless := gentoo-glibc-systemd-headless gentoo-glibc-systemd-headless-cloudinit
DISKS_musl-openrc-builder := gentoo-musl-openrc-builder
DISKS_musl-openrc-headless := gentoo-musl-openrc-headless gentoo-musl-openrc-headless-cloudinit
DISKS_corvus-test := gentoo-corvus-test
DISKS_corvus-test-vm := corvus-test-vm
DISKS_corvus-test-node := corvus-test-node

TEMPLATES_glibc-systemd-builder := gentoo-glibc-systemd-builder-seed-bake
TEMPLATES_glibc-systemd-headless := gentoo-glibc-systemd-builder-bake gentoo-glibc-systemd-headless gentoo-glibc-systemd-headless-cloudinit gentoo-glibc-systemd-headless-uefi gentoo-glibc-systemd-headless-cloudinit-uefi
TEMPLATES_musl-openrc-builder := gentoo-musl-openrc-builder-seed-bake
TEMPLATES_musl-openrc-headless := gentoo-musl-openrc-builder-bake gentoo-musl-openrc-headless gentoo-musl-openrc-headless-uefi gentoo-musl-openrc-headless-cloudinit gentoo-musl-openrc-headless-cloudinit-uefi
TEMPLATES_corvus-test-node := corvus-test-node-bake corvus-test-node

PARENT_corvus-test := glibc-systemd-headless
PARENT_corvus-test-node := glibc-systemd-headless

BUILDER_glibc-systemd-headless := glibc-systemd-builder
BUILDER_musl-openrc-headless := musl-openrc-builder
BUILDER_corvus-test := glibc-systemd-builder
BUILDER_corvus-test-node := glibc-systemd-builder
BUILDER_corvus-test-vm := musl-openrc-builder
SEED_glibc-systemd-builder := gentoo-glibc-systemd-headless-cloudinit
SEED_musl-openrc-builder := gentoo-musl-openrc-headless-cloudinit

PIPELINE := $(if $(filter glibc-systemd-upstream-cloudinit,$(IMAGE)),,$(IMAGE)/$(IMAGE).yml)
DISKS := $(DISKS_$(IMAGE))
TEMPLATES_corvus-test := corvus-test-bake
TEMPLATES_corvus-test-vm := corvus-test-vm-bake
TEMPLATES := $(TEMPLATES_$(IMAGE))
PARENT := $(PARENT_$(IMAGE))
IMAGE_POLICY ?= update
export GENTOO_CACHE_DIR ?= /data/corvus-cache
USEPKG ?= true
GETBINPKG ?= true
GENTOO_KEYSERVER ?= hkps://keys.gentoo.org
export USEPKG GETBINPKG GENTOO_KEYSERVER
BUILD_ARGS := --var cache_dir="$(GENTOO_CACHE_DIR)" --var USEPKG="$(USEPKG)" --var GETBINPKG="$(GETBINPKG)"
BUILD_ARGS += --var portage_keyserver="$(GENTOO_KEYSERVER)"
BUILD_DEPENDENCIES := build-dependencies

# The key is a local input, not an image dependency; generate it before publication.
ifneq ($(filter corvus-test-node corvus-test-vm,$(IMAGE)),)
LOCAL_PREREQUISITES += test-node-key
.PHONY: test-node-key
test-node-key:
	+$(MAKE) -C ../../integration_tests/keys build
endif

LOCAL_PREREQUISITES += bundle
include ../image.mk

.PHONY: build-dependencies latest-url latest-sha256

# Build updates the derivative's parent; ensure only fills missing outputs.
# Explicit IMAGE overrides the child's selector inherited through MAKEFLAGS.
ifneq ($(PARENT),)
build-dependencies:
	+$(MAKE) --no-print-directory build IMAGE=$(PARENT) IMAGE_POLICY=$(IMAGE_POLICY)

dependencies:
	+$(MAKE) --no-print-directory ensure IMAGE=$(PARENT)
else
build-dependencies:
endif

BUILDER := $(BUILDER_$(IMAGE))
SEED := $(SEED_$(IMAGE))
.PHONY: require-builder require-seed require-imgkiln
ifneq ($(BUILDER),)
build-dependencies dependencies publish: require-builder
require-builder:
	@status=0; bash "$(IMAGE_CHECK)" "disk:gentoo-$(BUILDER):latest" || status=$$?; \
	if [ "$$status" -eq 3 ]; then echo "Publish the builder with make image IMAGE=gentoo-$(BUILDER) from the Corvus root." >&2; fi; \
	exit "$$status"
endif
ifneq ($(SEED),)
publish: require-seed
require-seed:
	@status=0; bash "$(IMAGE_CHECK)" "disk:$(SEED):latest" || status=$$?; \
	if [ "$$status" -eq 3 ]; then echo "Register the seed image $(SEED):latest before publishing this builder." >&2; fi; \
	exit "$$status"
endif

CURL ?= curl
GENTOO_AUTOBUILDS := https://distfiles.gentoo.org/releases/amd64/autobuilds
GENTOO_BRANCH := current-di-amd64-cloudinit
LATEST_TXT := $(GENTOO_AUTOBUILDS)/$(GENTOO_BRANCH)/latest-di-amd64-cloudinit.txt

# The PGP-wrapped manifest has `<filename> <size>` rows. Resolve the
# filename once so the URL and checksum refer to the same upstream release.
LATEST_FILE_SH = "$(CURL)" -fsS "$(LATEST_TXT)" \
    | awk '/\.qcow2 [0-9]+$$/ {print $$1; exit}'

LATEST_SHA256_SH = "$(CURL)" -fsS "$(GENTOO_AUTOBUILDS)/$(GENTOO_BRANCH)/$${file}.sha256" \
    | awk -v file="$${file}" 'length($$1) == 64 && $$2 == file {print $$1; exit}'

ifeq ($(IMAGE),glibc-systemd-upstream-cloudinit)
publish: bundle
	@file=$$( $(LATEST_FILE_SH) ); \
	if [ -z "$$file" ]; then \
	  echo "ERROR: failed to parse image URL from $(LATEST_TXT)" >&2; \
	  exit 1; \
	fi; \
	url="$(GENTOO_AUTOBUILDS)/$(GENTOO_BRANCH)/$$file"; \
	tag=$$(printf '%s\n' "$$file" | sed -n 's/^di-amd64-cloudinit-\([0-9][0-9]*T[0-9][0-9]*Z\)\.qcow2$$/\1/p'); \
	if [ -z "$$tag" ]; then \
	  echo "ERROR: failed to parse release tag from $$file" >&2; \
	  exit 1; \
	fi; \
	sha256=$$( $(LATEST_SHA256_SH) ); \
	if [ -z "$$sha256" ]; then \
	  echo "ERROR: failed to parse SHA256 for $$file" >&2; \
	  exit 1; \
	fi; \
	echo "Latest Gentoo cloud-init URL: $$url"; \
	echo "Latest Gentoo cloud-init tag: $$tag"; \
	echo "Latest Gentoo cloud-init SHA256: $$sha256"; \
	"$(CRV)" build glibc-systemd-upstream-cloudinit/glibc-systemd-upstream-cloudinit.yml --var image_if_exists=$(IMAGE_POLICY) --var gentoo_cloud_url="$$url" --var gentoo_cloud_tag="$$tag" --var gentoo_cloud_sha256="$$sha256" --wait

endif

# Resolve current Gentoo import variables for direct CLI use.
latest-url:
	@file=$$( $(LATEST_FILE_SH) ); \
	if [ -z "$$file" ]; then exit 1; fi; \
	echo "$(GENTOO_AUTOBUILDS)/$(GENTOO_BRANCH)/$$file"

latest-sha256:
	@file=$$( $(LATEST_FILE_SH) ); \
	if [ -z "$$file" ]; then exit 1; fi; \
	$(LATEST_SHA256_SH)

PYTHON ?= $(if $(wildcard ../../.venv/bin/python),$(abspath ../../.venv/bin/python),python3)
CORVUS_ROOT := $(abspath ../..)
BUNDLE_MODULES = $(if $(filter corvus-test corvus-test-node,$(IMAGE)),--include-module development.py)
SCRIPTS := $(wildcard $(IMAGE)/build*.py)
.PHONY: bundle plan test
require-imgkiln:
	@test -f "$(CORVUS_ROOT)/imgkiln/__init__.py" || { echo "Check out Imgkiln beside Corvus at ../imgkiln." >&2; exit 1; }
ifneq ($(SCRIPTS),)
bundle: require-imgkiln
endif
bundle:
	$(foreach script,$(SCRIPTS),PYTHONPATH="$(CORVUS_ROOT)" "$(PYTHON)" -m imgkiln.bundle $(script) $(script:.py=.pyz) $(BUNDLE_MODULES) &&) true
plan: bundle
	$(foreach script,$(SCRIPTS),IMAGE_BUILD_PLAN=1 "$(PYTHON)" -I $(script:.py=.pyz);)
test: require-imgkiln
	"$(PYTHON)" -m pytest ../../python/tests/gentoo_recipes
