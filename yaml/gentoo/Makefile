IMAGE ?= glibc-systemd-headless
IMPORTS := glibc-systemd-builder glibc-systemd-headless glibc-systemd-headless-cloudinit musl-openrc-builder musl-openrc-minimal musl-openrc-headless musl-openrc-headless-cloudinit
TEST_IMAGES := corvus-test corvus-test-node corvus-test-vm
ifeq ($(filter $(IMAGE),$(IMPORTS) $(TEST_IMAGES)),)
$(error Unknown IMAGE '$(IMAGE)')
endif

IMAGE_POLICY ?= update
ifneq ($(filter $(IMAGE),$(IMPORTS)),)
DISKS := gentoo-$(IMAGE)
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
DISKS := $(if $(filter corvus-test,$(IMAGE)),gentoo-corvus-test,$(IMAGE))
TEMPLATES := $(IMAGE)-bake $(filter corvus-test-node,$(IMAGE))
PIPELINE := $(IMAGE)/$(IMAGE).yml
IMPORT_DEPS := $(if $(filter corvus-test-vm,$(IMAGE)),musl-openrc-builder musl-openrc-minimal,glibc-systemd-builder glibc-systemd-headless)
ifneq ($(IMAGE),corvus-test-vm)
export GENTOO_CACHE_DIR ?= /data/corvus-cache
USEPKG ?= true
GETBINPKG ?= true
GENTOO_KEYSERVER ?= hkps://keys.gentoo.org
export USEPKG GETBINPKG GENTOO_KEYSERVER
BUILD_ARGS := --var cache_dir="$(GENTOO_CACHE_DIR)" --var USEPKG="$(USEPKG)" --var GETBINPKG="$(GETBINPKG)"
BUILD_ARGS += --var portage_keyserver="$(GENTOO_KEYSERVER)"
endif
BUILD_DEPENDENCIES := build-dependencies

# The key is a local input, not an image dependency; generate it before publication.
ifneq ($(filter corvus-test-node corvus-test-vm,$(IMAGE)),)
LOCAL_PREREQUISITES += test-node-key
.PHONY: test-node-key
test-node-key:
	+$(MAKE) -C ../../integration_tests/keys build
endif

ifneq ($(IMAGE),corvus-test-vm)
LOCAL_PREREQUISITES += bundle
endif
include ../image.mk

.PHONY: build-dependencies
build-dependencies:
	+@for dependency in $(IMPORT_DEPS); do $(MAKE) --no-print-directory build IMAGE=$$dependency IMAGE_POLICY=$(IMAGE_POLICY) || exit $$?; done

dependencies:
	+@for dependency in $(IMPORT_DEPS); do $(MAKE) --no-print-directory ensure IMAGE=$$dependency || exit $$?; done

PYTHON ?= $(if $(wildcard ../../.venv/bin/python),$(abspath ../../.venv/bin/python),python3)
CORVUS_ROOT := $(abspath ../..)
BUNDLE_MODULES = $(if $(filter corvus-test corvus-test-node,$(IMAGE)),--include-module development.py)
SCRIPTS := $(wildcard $(IMAGE)/build*.py)
.PHONY: bundle plan test require-imgkiln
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
endif
