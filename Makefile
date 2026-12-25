CONFIG ?= asan

C_FILES = find quietbook -type f \( -name '*.c' -o -name '*.h' \) -print0

.DEFAULT_GOAL := help

.PHONY: help
help: ## Show this help
	@awk -F ':.*## ' '/^[a-z-]+:.*## / {printf "%-10s %s\n", $$1, $$2}' $(MAKEFILE_LIST)
	@echo "CONFIG=asan (default) or CONFIG=release selects the Bazel config."

.PHONY: build
build: ## Build everything
	bazel build --config=$(CONFIG) //...

.PHONY: test
test: ## Run all tests
	bazel test --config=$(CONFIG) //...

.PHONY: run
run: ## Run QuietBook (needs //quietbook:quietbook, which has not landed yet)
	bazel run --config=$(CONFIG) //quietbook:quietbook

.PHONY: format
format: ## Format C sources in place
	$(C_FILES) | xargs -0 sh -c '[ $$# -eq 0 ] || clang-format -i "$$@"' sh

.PHONY: check
check: ## Check C formatting
	$(C_FILES) | xargs -0 sh -c '[ $$# -eq 0 ] || clang-format --dry-run --Werror "$$@"' sh

.PHONY: dist
dist: ## Build the release tarball (needs //quietbook:quietbook_tarball)
	bazel build --config=release //quietbook:quietbook_tarball

.PHONY: nix-iso
nix-iso: ## Build the live USB image (needs flake.nix)
	nix build .#iso

.PHONY: nix-vm
nix-vm: ## Run the QEMU VM (needs flake.nix)
	nix run .#vm

.PHONY: clean
clean: ## Remove Bazel outputs
	bazel clean
