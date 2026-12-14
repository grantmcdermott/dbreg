# dbreg - AI Assistant Context

## Package Overview

**dbreg** is an R package for fast regressions on database backends, designed for datasets too large for R's memory. Uses DuckDB as the default backend with support for other DBI-compatible databases. Zero non-essential dependencies in Imports.

- Main function: `dbreg()` — regression with automatic strategy selection
- IV regression: `dbivreg()` — 2SLS via the same strategies (`moments`, `demean`, `compress` without FE)
- Binscatter: `dbbinsreg()` — binned scatter plots on database backends
- SQL design matrix: `sql_model_matrix()` — factor/interaction expansion to SQL

## Quick Reference

Always use `pkgload::load_all()` for development — never `library(dbreg)`.

```r
pkgload::load_all()

# Then test interactively, e.g.
dbreg(weight ~ Time | Diet, data = ChickWeight)
dbreg(weight ~ Time | Diet, data = ChickWeight, vcov = "hc1")
dbreg(weight ~ Time | Diet + Chick, data = ChickWeight, strategy = "mundlak")
```

## Repository Structure

- `R/` — Package source:
  - `dbreg.R` — public API, input processing, strategy selection, alternating projections, finalization
  - `dbivreg.R` — IV public API, IV formula parsing, IV strategies, first-stage/overid diagnostics
  - `strategies.R` — strategy execution functions (called from `dbreg.R`)
  - `frames.R` — estimation frames: base, demeaned (incl. AP) CTEs, the moments query over them, factor-cell moments and the absorbed-regressor check
  - `fe_solver.R` — direct FE solver for `"demean"` (sufficient statistics, CG on the reduced system), the default over AP
  - `fit.R` — estimators on sufficient statistics (`cross_moments()`, `fit_ols()`, `fit_2sls()`, `fit_meat()`)
  - `vcov.R` — variance-covariance and meat matrix computation (shared across strategies)
  - `sql_dialect.R` — everything that differs between database backends (`detect_backend()`, `dialect_*()`)
  - `utils.R` — shared helpers: formula parsing, connection setup, query results (`db_query()`), `env2env`
  - `dbbinsreg.R` — binscatter on database backends
  - `sql_model_matrix.R` — factor/interaction expansion to SQL
  - `stats-methods.R`, `tidiers.R`, `print.R`, `gof.R`, `plot.r` — S3 methods and output
- `inst/tinytest/` — Test suite (tinytest framework).
- `man/` — roxygen2-generated `.Rd` files.
- `vignettes/` — Vignettes (Quarto): `intro.qmd` (Get started, incl. the NYC taxi example) plus one per topic (`panel`, `glm`, `iv`, `binscatter`, `tables`, `backends`) and `benchmarks`.
- `_benchmarks/` — Performance comparisons with plots.
- `nyc-taxi/` — Large test dataset (180M rows, Hive-partitioned parquet). Not in repo; see download instructions below.
- `SCRATCH/` — Developer scratch files and experiments (not part of the package).

## Code Style & Conventions

### Assignment & Syntax
```r
# Use = not <-
x = 5

# Prefer explicit function() (not \() for broader compatibility)
fn = function(x) x^2

# Prefer [[ over $ for element access (no partial matching, works with variables)
inputs[["yvar"]]
result[["coeftable"]]
# NOT: inputs$yvar, result$coeftable
```

### Dependency Policy
Minimize Imports — avoid adding new dependencies unless truly necessary. Non-essential packages go in Suggests/Enhances. All heavy computation should happen in SQL, not R.

### SQL Design
Build modular, reusable SQL-generating helpers (e.g., `sql_weighted_mean()`, `sql_weighted_sum()`, `build_weighted_moment_terms()`) that compose into larger queries. Strategy functions (`execute_*_strategy()`) assemble these building blocks into full CTEs rather than writing bespoke SQL inline. This keeps the code DRY across strategies that share common patterns (e.g., weighted vs unweighted moment computation).

### Line Length
No strict limit, but keep lines readable. Break long SQL strings with `paste0()` or `glue()`.

## Architecture

### Execution Flow (`dbreg()`)
1. `dbreg()` normalises its arguments and copies them into a new `inputs` **environment** (`new.env()` + `env2env()`), then `process_dbreg_inputs(inputs)` validates args, sets up the DB connection, parses the formula, filters missings and validates weights, writing derived fields back into `inputs` in place.
2. `choose_strategy(inputs)` — auto-selection logic. Mutates `inputs[["is_balanced"]]` and `inputs[["compression_ratio_est"]]` in place (reference semantics).
3. `execute_*_strategy(inputs)` — one of: `moments`, `demean`, `mundlak`, `compress`
4. `finalize_dbreg_result(result, inputs, chosen_strategy)` — set class, attach metadata

### The `inputs` Environment
`inputs` is an environment (created up front in `dbreg()`/`dbivreg()`) that flows through the pipeline. Setup functions record the connection in `inputs` as soon as it exists, so the caller's `on.exit(release_db_setup(...))` also cleans up when validation fails. Using an environment rather than a list gives reference semantics — functions like `choose_strategy()` can store computed metadata (e.g., `is_balanced`, `compression_ratio_est`) that downstream functions read without needing return-value plumbing.

Functions that read several fields pull them into local scope once with `env2env()` (as in tinyplot's `settings`), then use bare names:

```r
execute_moments_strategy = function(inputs) {
  env2env(inputs, environment(), c("conn", "yvar", "weights", "sql_only"))
  ...
}
```

Lower-level helpers take `inputs` too (e.g. `dbreg_alternating_projections(inputs, x_sql, x_names)`, `nested_fe_df(inputs)`), keeping explicit arguments only for values that vary per call (residuals, score columns, a non-default `from_statement`). Keep `inputs[["field"]]` for one-off reads, fields a function reassigns locally, and writes back to `inputs` (e.g. `is_balanced`). Never use `<<-`. Variables pulled in via `env2env()` are invisible to R CMD check, so add any new key to the `globalVariables()` list in `R/dbreg-package.R`.

`dbreg()`, `dbivreg()` and `dbbinsreg()` all follow this pattern.

### Estimation Layers
Moments-based strategies (and `dbivreg()`) compose five shared layers. Reuse them rather than writing strategy-specific SQL or linear algebra:

1. **Frame** (`frames.R`) — `build_base_frame()` / `build_demean_frame()` return the CTE both passes read from, plus a name→column map (`cols`), `weights_expr`, `intercept`, `cast`, count `prefix_terms`, `ap_tol` and `cleanup()` for temp tables. Every demeaned frame must set `ap_tol` (0 unless AP ran): `absorbed_regressors()` reads it, and a missing value silently disables the check.
2. **Moments** — `frame_moments_sql()` aggregates via `build_weighted_moment_terms()`; `cross_moments()` reads the result into one symmetric matrix `S` over `(Intercept)`, regressors and `y`. Any sub-regression is indexing: `S[x, x]`, `S[x, y]`. With factor regressors (no FE), `factor_moments_sql()` aggregates by factor cells instead and `factor_cross_moments()` assembles `S` (see `dbreg.factor_moments_max`).
3. **Estimator** (`fit.R`) — `fit_ols()` / `fit_2sls()` work only on `S` and return a common shape: `coef`, `bread`, `rss`, `x`, `scores`, `project_meat()`. A new estimator (e.g. GMM) is another `fit_*()`.
4. **Score pass** — `fit_meat()` → `compute_score_meat()` pushes coefficients back to SQL (`sql_linear_predictor()`) to form residuals and aggregate scores for HC1/cluster. Residual regressors and score columns can differ (IV: X vs Z).
5. **Vcov** — `compute_vcov(XtX_inv = fit$bread, meat = fit$project_meat(meat))`.

The compress strategies build `S` and the meat in R from the compressed cells instead (exact, since regressors are constant within cells).

### Acceleration Strategies
1. **compress** — GROUP BY compression → frequency-weighted least squares (Wong et al. 2021). Best when regressors are discrete.
2. **moments** — Direct sufficient statistics (X'X, X'y) via SQL aggregation. No FE. Single-row result, or one row per factor cell with factor regressors.
3. **demean/within** — Demeaning for 1+ FE. Analytic for 1 FE or balanced 2-way panels; otherwise the direct FE solver (`fe_solver.R`), with alternating projections (AP) as the fallback.
4. **mundlak** — True Mundlak/CRE estimator: Y ~ X + group means of X. Any number of FE, any panel structure. Single-pass (no iteration).

### Auto Strategy Logic
- No FE + (continuous vars OR poor compression) → `"moments"`
- 1 FE + poor compression → `"demean"`
- 2 FE + poor compression + balanced → `"demean"` (analytic double demeaning)
- 2 FE + poor compression + unbalanced → `"demean"` (direct FE solver)
- 3+ FE + poor compression → `"demean"` (direct FE solver)
- Otherwise → `"compress"`

### Variance-Covariance Computation
- `compute_vcov()` — dispatches on vcov_type (iid/hc1/cluster) × strategy
- `compute_score_meat()` — HC1/cluster meat via a SQL score pass (residuals from `sql_linear_predictor()`; score columns can differ from regressors, e.g. instruments for IV)
- `compute_meat_cluster_compress()` — special cluster meat for compress strategy
- Clustering: `inputs[["cluster_dims"]]` holds the cluster dimensions (`~a^b + c` gives `list(c("a", "b"), "c")`) and `cluster_var` all their columns. Every cluster meat is a signed sum over the column sets of `cluster_sets()` (one set for one-way), with `attr(meat, "n_clusters")` one G per dimension; SQL meats share `sql_cluster_meats()` (one-way meats are formed in R from the cluster rows, so they are deterministic). `fix_multiway_vcov()` goes right before `gen_coeftable()`.
- Test degrees of freedom: `test_df()` (G - 1 for clustered vcovs, as fixest's `t.df = "min"`; `Inf` for fixed-dispersion GLMs; else the residual df) feeds `gen_coeftable()`, `confint()` and `predict()`. Residual df and K count FE as fixest's `K.exact = FALSE` (`sum(levels) - (n_fe - 1)`) in every strategy. The default `ssc = "nested"` (fixest's `K.fixef = "nonnested"`) leaves out of the CR1 K the FE nested in a cluster: `nested_fe_df(inputs, fe_levels)` returns 0 unless it applies, follows fixest's shortcuts (an FE that is a cluster dimension is nested; if every dimension is an FE the others aren't checked) and checks the rest in one statement.

### Direct FE Solver
Default for non-analytic demeaning on every backend (`options(dbreg.ap_solver = "auto")`; `"moments"` forces it, `"iterative"` forces AP). Computes FE sums and crosstabs in SQL, eliminates the largest FE exactly, solves the reduced system in R by preconditioned CG, and forms the demeaned rows in SQL. Columns are centered at their weighted means first, so large constant offsets don't stall CG. Off DuckDB, `dbreg.fe_max_crosstab` caps the crosstab rows read into R. Much faster than AP on poorly connected FE (low mobility, many singletons); AP can be 2-3x faster on well-connected FE, where both are fast.

### Alternating Projections (AP)
Iterative demeaning for exact FE, now the fallback when the direct solver isn't used or fails. Uses temp tables with a join-based approach (GROUP BY to compute means, then JOIN to subtract). Controlled by:
- `options(dbreg.ap_max_iter = 100)` — max iterations
- `options(dbreg.ap_tol = 1e-10)` — convergence tolerance

Note: AP has a convergence floor around ~1e-8 on larger datasets due to floating-point noise from repeated temp-table serialization. Use `tol = 1e-7` for large data, or consider `strategy = "mundlak"` as a single-pass alternative.

### SQL Backend Support
Everything that differs between backends lives in `R/sql_dialect.R`; the rest of the package writes portable SQL. `detect_backend(conn)` returns the backend name. Dialect functions are named `dialect_*()` and take the backend (a name, or a connection) first: `dialect_cast_double()`, `dialect_count()`, `dialect_limit()`, `dialect_sample()`, `dialect_create_temp_table()`, ... Backend capabilities are `dialect_*()` predicates (`dialect_folds_case()`, `dialect_reopens_temp_table()`), so other files never test backend names: add a capability there instead. Portable builders keep the `sql_` prefix. Supported dialects:
- DuckDB (default, with reservoir sampling)
- SQL Server (COUNT_BIG, TOP N, #temp tables, NEWID)
- PostgreSQL, SQLite, MySQL/MariaDB
- Spark and Databricks (one backend name, `"spark"`): temporary objects are session temporary tables on Databricks SQL warehouses and cached temporary views on open-source Spark and Databricks clusters (`dialect_spark_temp_tables()` asks the server once per connection). R data goes up as SQL literals via `dialect_write_temp_table()`, never `dbWriteTable()`, which the Spark ODBC driver gets wrong.
- Athena/Presto/Trino

`make test-backends` runs `inst/tinytest/test_backends.R` in Docker against DuckDB, SQLite, PostgreSQL, MySQL, MariaDB, SQL Server and Spark (open source, not Databricks); Athena/Presto/Trino and BigQuery are not covered. `DBREG_TEST_BACKENDS=databricks` runs the same file against a Databricks workspace of your own (see `docker/README.md`).

## Testing

Tests use the **tinytest** framework in `inst/tinytest/`.

**Philosophy:** test *values* not forms. Always benchmark against known results from `fixest::feols()` (or `lm()`) where possible. Tolerances are explicit (e.g., `tol_iid = 1e-6`, `tol_robust = 1e-5`). Use `fixef.rm = "none"` in fixest comparisons to avoid singleton-removal discrepancies.

NYC taxi tests are gated behind `DBREG_TEST_NYC=TRUE` envvar.

### Running Tests
```r
pkgload::load_all()
tinytest::test_all(".")                                    # all tests
tinytest::run_test_file("inst/tinytest/test_trade.R")      # single file
```

### NYC Taxi Data (180M rows, 8.5GB)
```bash
mkdir -p nyc-taxi/year=2012
aws s3 cp s3://arrow-datasets/nyc-taxi/year=2012 nyc-taxi/year=2012 --recursive --no-sign-request
```

## Development Workflow

### Makefile Commands
```bash
make test        # Run tinytest::test_all()
make testall     # Also the NYC taxi tests (DBREG_TEST_NYC=TRUE)
make check       # Full R CMD check (--no-manual)
make document    # Regenerate man pages (devtools::document)
make install     # Install package locally
make website     # Build docs website (altdoc::render_docs)
make vignettes   # Precompute vignettes/*.qmd.orig into static .qmd (needs nyc-taxi/)
make vignettes VIGNETTE=intro   # Just one (skips the slow benchmarks)
make test-backends                                      # Cross-backend tests in containers (all backends)
DBREG_TEST_BACKENDS=postgres,mysql make test-backends   # A subset
make backends-up / make backends-down                   # Start/stop the database containers (ports on localhost)
```

`make test-backends` uses `docker` if it is installed and `finch` otherwise (Finch is the container CLI available on this macOS machine; there is no Docker Desktop). Force one with `RUNTIME=finch` or `RUNTIME=docker`. Under Finch the Makefile works around three gaps: no `compose up --wait` (so `backend_connect()` in `inst/tinytest/backends.R` retries for up to `DBREG_BACKEND_WAIT` seconds, default 180), no way to run `compose run` without a TTY, and host environment variables not reaching compose (so the R image is run directly with `DBREG_TEST_BACKENDS` passed in). Databricks credentials are not passed to the Finch container: run `DBREG_TEST_BACKENDS=databricks` from host R instead. If neither CLI is available, say so rather than skipping backend tests silently.

### Documentation
- Man pages: roxygen2 (`devtools::document()`)
- Website: `altdoc::render_docs(freeze = TRUE)` — CI rebuilds on merge to main
- Vignettes: `vignettes/*.qmd`, `%\VignetteEngine{quarto::html}`. CRAN runs no vignette code: every vignette with code is precomputed. Edit `<name>.qmd.orig` (never the generated `<name>.qmd`) and run `make vignettes VIGNETTE=<name>`, which knits it into a static `<name>.qmd` plus `vignettes/figures/<name>-*`; commit all three. Run `make vignettes` (all of them; the benchmarks take a few minutes) before each release so the outputs match the package.
- `intro`, `benchmarks` and `binscatter` need `nyc-taxi/`; `benchmarks` is website-only (`.Rbuildignore`d), so links to it from shipped vignettes must be absolute URLs. `backends.qmd` has only non-executed code (` ```r ` fences) and is edited directly.
- Topic vignettes (`panel`, `glm`, `iv`, `binscatter`, `tables`) use small data (ChickWeight, mtcars, `fixest::trade`/`base_did`, simulations), write it to a DuckDB file in `tempdir()` and call **dbreg** with `conn`/`table` (comparisons against fixest use the data frame). Each precompute chunk sets `options(duckdb.home = tempdir())`, which silences DuckDB's storage message.
- `README.qmd` also needs `nyc-taxi/`: render locally with `quarto render README.qmd`.

## Contributing

- All code should be contributed via pull requests — never push directly to main, including docs and other small changes.
- Create branches without tracking main: `git switch -c <name> --no-track origin/main`, then push with `git push -u origin <name>`. A branch created from `origin/main` without `--no-track` gets `origin/main` as its upstream, and a plain `git push` then goes straight to main. Before handing a branch over for pushing, check `git rev-parse --abbrev-ref @{u}`: it should be unset or `origin/<name>`, never `origin/main`.
- Run `make test-backends` for any change to SQL generation or `R/sql_dialect.R`, rather than relying on DuckDB alone (see Makefile Commands above for Docker vs Finch). The containers cover MySQL, MariaDB, Postgres, SQLite and open-source Spark locally; the SQL Server image is x86_64 only, so it may not run on Apple Silicon. Databricks needs a workspace (`docker/README.md`).
- PRs automatically trigger CI (`R CMD check` on Ubuntu, macOS, and Windows). Ensure CI passes before merging.
- Use of automatic GitHub code reviewers (e.g., tagging `@copilot`) is encouraged but not required.

## Common Pitfalls

- **AP convergence floor**: On large datasets, AP stalls around ~1e-8 due to temp-table float rounding. Use `options(dbreg.ap_tol = 1e-7)` or recommend `strategy = "mundlak"`.
- **Double-precision casts**: `FLOAT` is 4-byte on DuckDB, MySQL, Spark and Athena (`REAL`), which caps accuracy at ~1e-8. Cast via `dialect_cast_double()`, never `CAST(... AS FLOAT)`. Also cast integer columns before `AVG()` or division: integer division truncates on Postgres, SQL Server and SQLite.
- **Uncentered moments cancel**: Raw sums such as `SUM(y*y)` lose a variable's variation when its mean is far from zero (e.g. `y = 1e8 + e`), so RSS from `moment_rss()` becomes noise (#97). Moments-based strategies call `center_moments()` (or `center_design()` / `center_compressed_y()` for compress) after the first pass, which shifts such variables by their means in a second pass, and `uncenter_fit()` maps the intercept and vcov back. A new moments-based strategy must do the same.
- **String literals**: never paste a data value between quotes. Spark and MySQL read backslash escapes inside a literal and Spark reads `''` as two literals, so a factor level with those characters matched no row. Use `dialect_string_literal()`.
- **NaN is not NULL**: on DuckDB, Spark and Postgres a floating-point NaN passes `IS NOT NULL` and `> 0` and poisons every sum. `filter_estimation_sample()` drops it via `sql_not_nan()`; a new complete-case filter must do the same.
- **fixest singleton removal**: When comparing dbreg results to fixest, use `fixef.rm = "none"` in `feols()` — otherwise fixest drops FE singletons and nobs won't match.
- **Column names with dots**: DuckDB can struggle with column names like `Solar.R` in certain SQL contexts (WHERE clauses). Prefer clean column names in test data.
- **`is_balanced` detection**: Balance check must verify both equal cell counts AND no missing cells (n_observed == n_fe1 × n_fe2).

## Links

- Docs: https://grantmcdermott.com/dbreg/
- Issues: https://github.com/grantmcdermott/dbreg/issues
- TODO: https://github.com/grantmcdermott/dbreg/issues/5
