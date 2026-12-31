# Sabela convenience targets. Most day-to-day commands are still plain
# `cabal` / `./scripts/*.sh` (see CLAUDE.md); this Makefile exists mainly
# to make rebuilding the embedded frontend and search cache discoverable.

.PHONY: help build build-fast frontend frontend-check grid-test hub-assets search-cache capability-index \
        hackage-facts presubmit presubmit-quick \
        search-cache-local search-cache-hackage test test-fast payload-probe

help: ## Show available targets
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) \
		| sort \
		| awk 'BEGIN {FS = ":.*?## "} {printf "  \033[36m%-16s\033[0m %s\n", $$1, $$2}'

build: ## Build exe:sabela with single-way dynamic + parallel GHC
	cabal build exe:sabela

build-fast: ## Fast dev build of exe:sabela (-O0 in isolated dist-newstyle/fast)
	cabal build --builddir=dist-newstyle/fast --ghc-options="-O0" exe:sabela

presubmit: ## Run every gate CI runs (frontend, fourmolu, hlint, module cap, -Werror build + tests)
	./scripts/presubmit.sh

presubmit-quick: ## The presubmit gates that need no compile (seconds, not minutes)
	./scripts/presubmit.sh --quick

test: ## Run the whole suite, integration specs included (slow: real cabal builds + GHCi)
	cabal test

test-fast: ## Run the suite without the integration specs (SABELA_SKIP_LIVE marks them pending)
	SABELA_SKIP_LIVE=1 cabal test

webdriver: ## Run headless Chrome WebDriver integration & network-budget stewards
	cabal test sabela:sabela-webdriver --test-show-details=direct

payload-probe: ## Payload-truth gate: every discover answer over the query grid, checked against ghc-pkg and :browse
	./scripts/payload-probe.sh

frontend: ## Rebuild the embedded HTML (static/*.html) + the WASM-run bundle (static/sabela-wasm-run.js) from static/src/
	node tools/build-frontend.mjs
	@echo "Now rebuild sabela (cabal build) so the embedded pages pick up changes."

frontend-check: ## Fail if any static/*.html or the WASM-run bundle is stale vs its static/src/ partials
	node tools/build-frontend.mjs --check

grid-test: ## Check the table view's typing, formatting and ordering (no browser needed)
	node --test tools/grid-model-test.mjs tools/grid-edit-model-test.mjs

visualize-test: ## Check the Visualize panel's column choices, joins, filters and chart components (no browser needed)
	node --test tools/visualize-test.mjs

frontend-test: ## Run all built-in node:test AAA frontend suites and architectural stewards
	node tools/check-architecture.mjs
	node tools/check-frontend-arch.mjs
	node tools/check-aaa-tests.mjs
	node --test tools/panel-update-test.mjs tools/mobile-update-test.mjs tools/reconcile-cells-test.mjs tools/grid-model-test.mjs tools/grid-edit-model-test.mjs tools/anywidget-test.mjs tools/visualize-test.mjs tools/notebook-visibility-test.mjs tools/wasm-backend-test.mjs

hub-assets: ## Refresh the hub's WASM assets (sabela-hub/static/) so it builds/deploys self-contained
	node tools/build-frontend.mjs
	cp static/sabela-wasm-run.js sabela-hub/static/sabela-wasm-run.js
	cp static/sabela-wasm-backend.js sabela-hub/static/sabela-wasm-backend.js
	cp static/index.html sabela-hub/static/wasm-index.html
	cp static/dashboard.html sabela-hub/static/wasm-dashboard.html
	cp static/slideshow.html sabela-hub/static/wasm-slideshow.html
	@test -f static/mhs-embed.js \
		&& cp static/mhs-embed.js sabela-hub/static/mhs-embed.js \
		&& echo "copied mhs-embed.js from static/" \
		|| echo "static/mhs-embed.js absent; keeping the committed sabela-hub/static/mhs-embed.js (vendored runtime)"
	@test -f static/mhs-packages.json \
		&& cp static/mhs-packages.json sabela-hub/static/mhs-packages.json \
		&& echo "copied mhs-packages.json from static/" \
		|| true
	@test -f static/mhs-embed.wasm \
		&& cp static/mhs-embed.wasm sabela-hub/static/mhs-embed.wasm \
		&& echo "copied mhs-embed.wasm from static/" \
		|| true
	@test -f static/sabela-prelude.pkg \
		&& cp static/sabela-prelude.pkg sabela-hub/static/sabela-prelude.pkg \
		&& echo "copied sabela-prelude.pkg from static/" \
		|| true
	@echo "Committed sabela-hub/static/* is what the hub Dockerfile bundles into /opt/static."

search-cache: ## Build/refresh the LOCAL Hoogle + Hackage-names cache the resolver queries (no network at run time)
	./tools/update-search-cache.sh
	@echo "Cache refreshed. Queries hit the local DB only — never the public services."

hackage-facts: ## Rebuild only data/hackage-facts.tsv (package modules, homepage, synopsis) from the local cabal index
	./tools/update-search-cache.sh --facts-only

search-cache-local: ## Rebuild only data/hoogle-local.hoo (in-repo + store packages); skips the full-Hackage download
	./tools/update-search-cache.sh --local-hoogle-only
	@echo "Local index rebuilt. The server adopts it at start when SABELA_HOOGLE_LOCAL_DB is unset."

search-cache-hackage: ## Index every Hackage package that ships haddock, not just Stackage ones (~15 min, ~1.4 GB, machine-local)
	./tools/update-search-cache.sh --hackage-hoogle-only
	@echo "Hackage index built. The server adopts it at start when SABELA_HOOGLE_HACKAGE_DB is unset."

capability-index: ## Build/refresh the SHIP capability-search index (data/capability-*); needs a local ollama (nomic-embed-text)
	./tools/update-search-cache.sh --capability-index
	@echo "Capability index built under data/. search_capability uses tools/capability_search.hs over it."
