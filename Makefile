.PHONY: test test-backends backends-up backends-down check document install website help

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-15s\033[0m %s\n", $$1, $$2}'

test: ## Run tinytest::test_all()
	Rscript -e "pkgload::load_all('.'); tinytest::test_all('.')"

testall: ## Run all tests including NYC taxi and binsreg
	DBREG_TEST_NYC=TRUE Rscript -e "pkgload::load_all('.'); tinytest::test_all('.')"

test-backends: ## Run cross-backend tests in Docker (DBREG_TEST_BACKENDS=postgres,spark to subset)
	docker compose -f docker/compose.yml run --rm --build r

backends-up: ## Start the Docker database backends (ports on localhost)
	docker compose -f docker/compose.yml up -d --wait postgres mysql mariadb sqlserver spark

backends-down: ## Stop and remove the Docker database backends
	docker compose -f docker/compose.yml down

check: ## Full R CMD check (no manual)
	R CMD build . && R CMD check --no-manual *.tar.gz

document: ## Regenerate man pages
	Rscript -e "devtools::document('.')"

install: ## Install package locally
	R CMD INSTALL .

website: ## Build docs website (altdoc)
	Rscript -e "altdoc::render_docs(freeze = TRUE)"
