help: ## Display this help text
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-30s\033[0m %s\n", $$1, $$2}'

SHOW:=$(shell which bat || echo "cat")

STACK=stack
GHCID=ghcid

show: ## Show the Makefile
	@$(SHOW) Makefile

aliases: ## Show the aliases
	@sed -n '/^# Aliases/,$$p' Makefile | sed -n '/^[a-zA-Z_-]*: /p'

build: ## Build the tests; the compiler and bin/primordial need no building
	$(STACK) build --test --no-run-tests

develop: ## Run ghcid on the tests, restarting when stack.yaml changes
	$(GHCID) --command "stack ghci --test --ghci-options=-fobject-code" --restart stack.yaml

run: ## Run bin/primordial (pass ARGS=...)
	bin/primordial $(ARGS)

seed: ## Replace the seed (seed/) by the compiler as it is now; see CLAUDE.md for when to
	bin/primordial compiler -o seed

compare: ## Show which modules a change to compiler/ changes, compared with REV (HEAD)
	node host/compare.mjs $(REV)

watch: ## Run the tests continuously (stack test --fast --file-watch)
	$(STACK) test --fast --file-watch

.PHONY: help show aliases build compare develop run seed watch

# Aliases

a: aliases
b: build
d: develop
r: run
s: show
w: watch
