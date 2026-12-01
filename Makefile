.PHONY: test test-backends backends-up backends-down check document install website help

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-15s\033[0m %s\n", $$1, $$2}'

test: ## Run tinytest::test_all()
	Rscript -e "pkgload::load_all('.'); tinytest::test_all('.')"

testall: ## Run all tests including NYC taxi and binsreg
	DBREG_TEST_NYC=TRUE Rscript -e "pkgload::load_all('.'); tinytest::test_all('.')"

DB_SERVICES = postgres mysql mariadb sqlserver spark
# Container CLI: docker if installed, else finch (e.g. macOS without Docker
# Desktop). Override with `make test-backends CONTAINER=finch`.
CONTAINER ?= $(shell command -v docker >/dev/null 2>&1 && echo docker || echo finch)
COMPOSE = $(CONTAINER) compose -f docker/compose.yml
# finch compose has no --wait and ignores healthchecks: backend_connect() in
# inst/tinytest/backends.R retries the connection instead
COMPOSE_WAIT = $(if $(filter docker,$(CONTAINER)),--wait,)
# Running the tests: finch compose run always allocates a TTY (and fails
# without one), and doesn't see host environment variables, so with finch the
# R image is built by compose and run directly, with DBREG_TEST_BACKENDS
# passed. (Databricks credentials are not passed, to keep the token off the
# command line: run DBREG_TEST_BACKENDS=databricks from host R instead.)
ifeq ($(CONTAINER),finch)
RUN_R = $(COMPOSE) build r && $(CONTAINER) run --rm --net dbreg-backends_default -v "$(CURDIR):/dbreg" \
	-e DBREG_TEST_BACKENDS="$$b" dbreg-backends-r
else
RUN_R = DBREG_TEST_BACKENDS="$$b" $(COMPOSE) run --rm --build --no-deps r
endif
DB_SERVICES_RE = $(subst $(subst ,, ),|,$(DB_SERVICES))

test-backends: ## Run cross-backend tests in Docker or Finch (DBREG_TEST_BACKENDS=postgres,spark to subset)
	@b="$${DBREG_TEST_BACKENDS:-all}"; \
	if [ "$$b" = all ]; then s="$(DB_SERVICES)"; \
	else s=$$(echo "$$b" | tr ',' '\n' | grep -xE '$(DB_SERVICES_RE)' | tr '\n' ' '); fi; \
	if [ -n "$$s" ]; then $(COMPOSE) up -d $(COMPOSE_WAIT) $$s || exit 1; fi; \
	$(RUN_R)

backends-up: ## Start the containerised database backends (ports on localhost)
	$(COMPOSE) up -d $(COMPOSE_WAIT) $(DB_SERVICES)

backends-down: ## Stop and remove the containerised database backends
	$(COMPOSE) down

check: ## Full R CMD check (no manual)
	R CMD build . && R CMD check --no-manual *.tar.gz

document: ## Regenerate man pages
	Rscript -e "devtools::document('.')"

install: ## Install package locally
	R CMD INSTALL .

website: ## Build docs website (altdoc)
	Rscript -e "altdoc::render_docs(freeze = TRUE)"
