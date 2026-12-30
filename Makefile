help: ## Display this help text
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-30s\033[0m %s\n", $$1, $$2}'

SHOW:=$(shell which bat || echo "cat")

STACK=stack
GHCID=ghcid

show: ## Show the Makefile
	@$(SHOW) Makefile

aliases: ## Show the aliases
	@sed -n '/^# Aliases/,$$p' Makefile | sed -n '/^[a-zA-Z_-]*: /p'

build: ## Build with -O2
	$(STACK) build --ghc-options=-O2

develop: ## Run ghcid on stack ghci, restarting when stack.yaml changes
	$(GHCID) --command "stack ghci --ghci-options=-fobject-code" --restart stack.yaml

run: ## Run the primordial executable (pass ARGS=...)
	$(STACK) exec -- primordial $(ARGS)

seed: ## Replace the seed (seed/) by the compiler as it is now; see CLAUDE.md for when to
	$(STACK) exec -- primordial compiler -o seed

watch: ## Run the tests continuously (stack test --fast --file-watch)
	$(STACK) test --fast --file-watch

.PHONY: help show aliases build develop run seed watch

# Aliases

a: aliases
b: build
d: develop
r: run
s: show
w: watch
