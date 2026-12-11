.PHONY: test test-backends backends-up backends-down require-runtime check document install website vignettes help

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-15s\033[0m %s\n", $$1, $$2}'

test: ## Run tinytest::test_all()
	Rscript -e "pkgload::load_all('.'); tinytest::test_all('.')"

testall: ## Run all tests including NYC taxi and binsreg
	DBREG_TEST_NYC=TRUE Rscript -e "pkgload::load_all('.'); tinytest::test_all('.')"

DB_SERVICES = postgres mysql mariadb sqlserver spark
# Container CLI (as RUNTIME in tinyplot's .devcontainer/run-tests.sh): the
# first of docker and finch found. Override with `make test-backends RUNTIME=finch`.
RUNTIME ?= $(shell for c in docker finch; do command -v $$c >/dev/null 2>&1 && { echo $$c; break; }; done)
COMPOSE = $(RUNTIME) compose -f docker/compose.yml
# finch compose has no --wait and ignores healthchecks: backend_connect() in
# inst/tinytest/backends.R retries the connection instead
COMPOSE_WAIT = $(if $(filter docker,$(RUNTIME)),--wait,)
# Running the tests: finch compose run always allocates a TTY (and fails
# without one), and doesn't see host environment variables, so with finch the
# R image is built by compose and run directly, with DBREG_TEST_BACKENDS
# passed. (Databricks credentials are not passed, to keep the token off the
# command line: run DBREG_TEST_BACKENDS=databricks from host R instead.)
ifeq ($(RUNTIME),finch)
RUN_R = $(COMPOSE) build r && $(RUNTIME) run --rm --net dbreg-backends_default -v "$(CURDIR):/dbreg" \
	-e DBREG_TEST_BACKENDS="$$b" dbreg-backends-r
else
RUN_R = DBREG_TEST_BACKENDS="$$b" $(COMPOSE) run --rm --build --no-deps r
endif
DB_SERVICES_RE = $(subst $(subst ,, ),|,$(DB_SERVICES))

require-runtime:
	@if [ -z "$(RUNTIME)" ]; then \
	  echo "error: no container runtime found (tried docker, finch)." >&2; \
	  echo "Set RUNTIME=<cli> to override." >&2; exit 1; fi

test-backends: require-runtime ## Run cross-backend tests in Docker or Finch (DBREG_TEST_BACKENDS=postgres,spark to subset)
	@b="$${DBREG_TEST_BACKENDS:-all}"; \
	if [ "$$b" = all ]; then s="$(DB_SERVICES)"; \
	else s=$$(echo "$$b" | tr ',' '\n' | grep -xE '$(DB_SERVICES_RE)' | tr '\n' ' '); fi; \
	if [ -n "$$s" ]; then $(COMPOSE) up -d $(COMPOSE_WAIT) $$s || exit 1; fi; \
	$(RUN_R)

backends-up: require-runtime ## Start the containerised database backends (ports on localhost)
	$(COMPOSE) up -d $(COMPOSE_WAIT) $(DB_SERVICES)

backends-down: require-runtime ## Stop and remove the containerised database backends
	$(COMPOSE) down

check: ## Full R CMD check (no manual)
	R CMD build . && R CMD check --no-manual *.tar.gz

document: ## Regenerate man pages
	Rscript -e "devtools::document('.')"

install: ## Install package locally
	R CMD INSTALL .

# Precompute only some vignettes with e.g. `make vignettes VIGNETTE=intro` (or
# VIGNETTE="intro benchmarks"); the default knits all of them
VIGNETTE ?= *
vignettes: ## Precompute vignettes/*.qmd.orig into static .qmd (intro, benchmarks and binscatter need nyc-taxi/; VIGNETTE=intro for one)
	@case " $(VIGNETTE) " in *" intro "*|*" benchmarks "*|*" binscatter "*|*" * "*) \
	  test -d nyc-taxi || { echo "error: nyc-taxi/ not found (needed by intro, benchmarks and binscatter; see CLAUDE.md)" >&2; exit 1; } ;; esac
	Rscript -e "pkgload::load_all('.', quiet = TRUE); for (f in Sys.glob(sprintf('vignettes/%s.qmd.orig', strsplit('$(VIGNETTE)', ' ')[[1]]))) knitr::knit(f, sub('[.]orig$$', '', f))"

website: ## Build docs website (altdoc)
	Rscript -e "altdoc::render_docs(freeze = TRUE)"
