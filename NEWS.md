# News

_This NEWS file is best viewed on our [website](https://grantmcdermott.com/dbreg/NEWS.html)._

## Development version

### Breaking changes

- `ssc = "nested"` is now the default of `dbreg()` and `dbivreg()`, as in
  `fixest::feols()` (`K.fixef = "nonnested"`), so that clustered SEs match
  **fixest** by default: FE nested in a cluster variable are left out of K
  in the CR1 correction. As in **fixest**, an FE that is also a cluster
  variable (e.g. `y ~ x | firm, vcov = ~firm`) is nested without a check;
  the other FE are checked in one extra scan of the data, which
  `ssc = "full"` (the old default) skips. Only clustered SEs with FE change,
  and only noticeably with few observations per FE level.
- Models fit by demeaning (`strategy = "demean"`, including `dbivreg()` with
  FE) now report their R2 as what it is, the within R2: `gof()` returns
  `within_r2` and `adj_within_r2`, `glance()` fills the new
  `within.r.squared` and `adj.within.r.squared` columns (leaving `r.squared`
  `NA`), and `print()` shows "Within Adj. R2". The adjusted value now uses
  the within degrees of freedom, so it matches fixest's `war2`; it was
  previously neither fixest's `ar2` nor `war2`.

- Multiway and interacted clustering, with **fixest**-style syntax, e.g.
  `vcov = ~firm + year` give twoway clustering _a la_ Cameron, Gelbach and
  Miller (2011), while `vcov = ~firm^year` interacts the clusters. Also
  available via `cluster = c("firm", "year")`. Supported in both `dbreg()` and
  `dbivreg()`. (#125)
- The `weights` argument of `dbreg()` and `dbivreg()` now also accept a
  one-sided formula argument, e.g. `weights = ~w`. (#126)

### Performance

- Faster auto strategy selection off DuckDB. Athena/Presto/Trino and Spark
  now estimate the compression ratio from one approximate (HyperLogLog)
  scan, as DuckDB already did, instead of an exact `SELECT DISTINCT` over the
  regressors and FE, which is slow on distributed engines. Other backends
  count rows and distinct tuples in one grouped query instead of two. With
  `verbose = TRUE`, the FE groups are counted in the same scan (and reported
  as approximate), and weighted two-way panels skip the balance check, which
  only matters for unweighted ones. (#122)

### Bug fixes

- Clustered p-values and confidence intervals (coefficient tables,
  `confint()`, `tidy()`, `predict()` intervals and `dbivreg()`) use G - 1
  degrees of freedom, the smallest G with multiway clustering, as
  **fixest** does by default, instead of the residual degrees of freedom.
  With few clusters, the old p-values were much too small (#117).
- `strategy = "compress"` with FE counted only the FE dummies left after
  dropping collinear ones, so with FE nested in each other or disconnected
  its residual degrees of freedom, iid and HC1 SEs differed from those of
  `strategy = "demean"` and **fixest**. It now counts them as they do.
- `dbivreg()`: the first-stage Wald test's df2 excludes FE nested in the
  cluster under `ssc = "nested"`, as in **fixest**.
- `strategy = "compress"` with FE kept a regressor absorbed by the FE (with
  a meaningless coefficient) and dropped an FE dummy instead. It now drops
  the regressor, as `strategy = "demean"` and **fixest** do.
- Multiway clustering with `strategy = "compress"` and FE: an FE dummy whose
  variance came out negative gave a `NaN` standard error and a warning; it
  is now `NA`.
- Athena and BigQuery: the direct FE solver, alternating projections, GLMs
  and `dbbinsreg()` failed, because Athena has no temporary tables and
  BigQuery has them only in multi-statement scripts and sessions (and
  **bigrquery** runs each query as a job of its own). **dbreg** now creates
  regular tables and deletes them when done. (#122, #123)
  - On Athena, Parquet tables under the connection's `s3_staging_dir` (or
    `options(dbreg.athena_tmp_location)`), deleted with their S3 files.
  - On BigQuery, tables in the connection's default dataset (or
    `options(dbreg.bigquery_tmp_dataset)`), which also expire after a day in
    case R exits before they are deleted.
- BigQuery: factor and `i()` levels containing a quote or a backslash caused
  a syntax error, and floating-point `NaN` passed as a value (#106).
  Clustering by a regressor or FE under `strategy = "compress"` (e.g.
  `y ~ x | year, vcov = ~year`) and factor columns named `lvl` also failed
  there, and `dbbinsreg()` sampling used `RANDOM()`, which BigQuery spells
  `RAND()`.

## v0.0.4

_**dbreg** v0.0.4 greatly expands the package's scope, with many new
features: instrumental-variables regression (`dbivreg()`), GLMs (Poisson and
logit/probit), offsets, regression weights, `fixest`-style `i()` terms for
event studies, and a fast direct solver for multi-way fixed effects. It also
brings big performance improvements and many bug fixes. We welcomed
@vincentarelbundock and @wklimowicz as core contributors to the project.
This is one of our last planned soft releases before we submit to CRAN._

### New features

- Added `dbivreg()` for instrumental-variables (2SLS) regression on database
  backends. Uses `fixest`-style IV formulas, e.g. `y ~ x | d ~ z` or
  `y ~ x | fe1 + fe2 | d ~ z`, and supports multiple endogenous regressors,
  factors/interactions, weights, and iid, HC1, or clustered SEs (incl.
  `ssc`). Estimation is exact via the `"moments"`, `"demean"` (any number of
  FE), and `"compress"` (no FE) strategies. (#66)
- Generalized linear models: `dbreg(..., family = poisson)` (also
  `quasipoisson`, and `binomial` and `quasibinomial` with logit, probit or
  cloglog links). They are fit by iteratively reweighted least squares, each
  iteration a weighted least squares pass in SQL, with any number of fixed
  effects (solved directly at each iteration), weights, and iid, HC1 or
  clustered standard errors. Convergence, step halving and the small sample
  correction of iid standard errors are those of `fixest::feglm()`, whose
  results they match. `predict()` returns the response or, with
  `type = "link"`, the linear predictor. FE levels with perfect fit are
  dropped, and `print()` reports their rows; fitted values numerically 0
  or 1 give a warning, as in `glm()`, but separation is not removed. (#94)
- `dbreg()` gains an `offset` argument (a column name or one-sided formula,
  as in `fixest`, which can apply `log()`, `exp()` or `sqrt()` to the column,
  e.g. `~log(exposure)`): it enters the linear predictor of GLMs, and linear
  models regress the outcome less the offset. (#94)
- Added support for weighted regression via the new `weights` argument. Accepts
  a column name string and is compatible with all strategies and SE types (iid,
  HC1, clustered). (#12)
- Formulas now support `fixest`-style `i()` terms, e.g.
  `dbreg(y ~ i(period, treat, ref = 5) | id + period, ...)` for event studies,
  in `dbreg()` and `dbivreg()` and across all strategies. Supports `i(f)`,
  `i(f, x)` with numeric or logical `x`, and the `ref` and `keep` arguments.
  Coefficients are named as in `fixest` (e.g. `period::1:treat`). (#82)
- The `"demean"` strategy now supports three or more fixed effects via
  alternating projections (AP). Previously this was limited to at most two FE.
  The `"auto"` heuristic will select `"demean"` (AP) for 3+ FE when compression
  is not viable. (#12)
- For unbalanced two-way panels, `strategy = "auto"` now routes to `"demean"`
  via alternating projections instead of erroring. Users no longer need to
  explicitly choose between `"compress"` and `"mundlak"` for these cases.
- Faster multi-way fixed effects with `strategy = "demean"`: a direct
  solver replaces alternating projections, which were slow or failed to
  converge on poorly connected FE. On well-connected FE, which are quick to
  solve either way, alternating projections can still be 2-3x faster. On
  backends other than DuckDB, the direct solver reads crosstabs of the FE
  into R over the network, and is used only when they have at most
  `dbreg.fe_max_crosstab` rows (default 1e7). It is tested on DuckDB and
  Spark; elsewhere, an error in it falls back to alternating projections
  with a warning asking for a bug report. Opt out with
  `options(dbreg.ap_solver = "iterative")`. (#89, #104)
- The `"moments"` strategy is much faster with factor regressors, including
  `i()` terms and interactions with factors. Instead of expanding every factor
  into dummies and summing the products of every pair of dummies on every row,
  it aggregates the numeric cross-products within factor cells in a single
  `GROUP BY` and assembles X'X in R. Same results, up to rounding. On 2e7 rows,
  `y ~ x1 + x2 + f` with a 50-level factor `f` went from 9 s to 0.4 s, and
  `y ~ x1 * f` from 49 s to 0.2 s. HC1 standard errors use the same
  aggregation. See `dbreg.factor_moments_max` in `?dbreg-options`. (#92)
- Clustered standard errors with the `"moments"` strategy and factor
  regressors use the same factor cells: the residual-weighted sums are grouped
  by cluster and cell, and each cluster's scores are summed from its cells
  rather than from every row and dummy. On 5e6 rows with 1,000 clusters,
  `y ~ x1 * f` (a 50-level `f`) went from 1.5 s to 0.5 s; the gain is
  smaller with fewer factor columns or many more clusters. (#111)
- `strategy = "auto"` decides faster: without fixed effects, continuous
  regressors now go straight to `"moments"` without estimating the
  compression; on DuckDB the compression is estimated in one scan with an
  approximate distinct count; and the distinct fixed-effect groups are only
  counted for `verbose` output. On 2e7 rows, this cut the overhead of the
  decision from about 0.3 s to 0.07 s. (#92)
- `dbbinsreg()` is much faster and lighter on memory for unconstrained
  binscatters (`smooth = 0`, the default). Bin assignment, bin geometry and
  the regression now all run in the database, and only aggregates return to
  R. Previously every row was fetched into R first. Without fixed effects,
  `strategy = "auto"` now lets `dbreg()` switch to `"moments"` when the
  binned data don't compress well (e.g. a continuous `x` with `p > 0`).
  On the NYC taxi data (178M rows, DuckDB), the README example drops from 76s
  to 21s, and a degree-1 fit with a control from 714s to 6s, with peak R
  memory falling from 15-72 GB to under 0.25 GB. (#86)
- Alternating projections on Spark/Databricks now use sequential SQL window
  functions (both unweighted and weighted) and batch three cycles per temporary
  table write, controlled by the new `dbreg.ap_method` and
  `dbreg.ap_batch_size` options. (#80)
- Collinear regressors are detected much faster with many regressors (e.g.
  6,500: from 40 s to about 1 s), via a blocked Cholesky factorization rather
  than R's unblocked QR. Of collinear regressors, the later ones are still
  dropped; collinearity is now judged relative to each regressor's own scale,
  so a regressor is no longer dropped just because another one is on a much
  larger scale. (#91)
- In-memory data (including `data.table`s and tibbles) is registered with
  DuckDB without first copying its columns, and `strategy = "auto"` counts
  distinct values in the database, stopping as soon as a regressor is found
  to be continuous. (#90)
- New `?dbreg-options` help page documenting all global options.

### Bug fixes

- On DuckDB, HC1 and clustered standard errors no longer fail with "Overflow
  in multiplication of DECIMAL(18)" when a regressor is an integer column and
  its coefficient times its values reaches 1000 (e.g. `y ~ year`). The score
  pass wrote coefficients as decimal literals, which DuckDB multiplies with
  integer columns in fixed-point arithmetic; they are now double literals.
  (#94)
- Factor and `i()` levels are now ordered as by `factor()` in R, so the
  reference level matches `fixest` and `lm()`. They were ordered by the
  database, whose sort order can differ: DuckDB sorts byte-wise, so with
  levels `a` and `B`, `B` was taken as the reference, and the intercept and
  factor coefficients of the `"moments"`, `"demean"` and `"mundlak"`
  strategies differed from `fixest` (and from `"compress"`). Slopes were
  unaffected. (#114)
- Factor and `i()` levels that contain a backslash (MySQL, MariaDB, Spark) or
  a single quote (Spark) are now matched. These backends read such characters
  differently inside a string literal, so the level's dummy matched no row: it
  was dropped without a message and its rows were counted in the reference
  level, which changed the other estimates. (#101)
- On SQL Server, factor and `i()` levels with non-ASCII characters are now
  matched. They were written as plain literals, which SQL Server reads in the
  database's code page: a character outside it (any CJK text in a Latin1
  database, say) became `?`, and some became a near match (an accented letter
  as its base letter). The level's dummy then matched no row, or the rows of
  another level. Levels are now written for the column they are compared
  with: `N'...'` for `NVARCHAR` columns, and converted in the column's own
  collation for `VARCHAR` ones, whose comparison rules stay those of
  `SELECT DISTINCT`. (#107)
- With an integer outcome, `"compress"` and `"demean"` estimates are now
  correct on PostgreSQL, SQL Server and SQLite. Averages and sums were taken
  in integer arithmetic there, which truncates, and gave wrong estimates
  without any error. Counts no longer use a cast that MySQL and MariaDB
  reject, and `"compress"` and `dbbinsreg()` no longer fail on PostgreSQL
  with "undefined columns selected". (#99)
- Connections from native DBI drivers (RPostgres, RMariaDB, RSQLite, ...) are
  now recognised, so they get their own SQL dialect. These drivers don't
  report a database name to `DBI::dbGetInfo()`, and were treated as an
  unknown backend. (#96)
- `NaN` now counts as missing in `dbreg()`, `dbivreg()` and `dbbinsreg()` on
  DuckDB, Spark and Postgres, like `NA` and as in R. A floating-point `NaN`
  is a value there rather than a `NULL`, so it passed the missing-value
  filter and the fit stopped with "missing value where TRUE/FALSE needed".
  This includes `NaN` in a data frame passed as `data`. (#101)
- `strategy = "compress"` (in `dbreg()` and `dbivreg()`) no longer gives
  wrong estimates or standard errors when a regressor is named like one of
  its internal columns (`n`, `sum_w`, `sum_wy`, `sum_wy_sq`, `mean_y`, `wts`,
  ...). R read the regressor in place of the internal column, without any
  error or warning. The internal columns now start with `dbreg_`, which user
  columns can't, so the compressed data returned by `data_only = TRUE` has
  columns `dbreg_n`, `dbreg_sum_w`, `dbreg_sum_wy`, etc. (#98)
- `dbreg()` and `dbivreg()` no longer lose the residual sum of squares when
  the outcome is far from zero. Sums of squares of a variable whose variation
  is small next to its level cancel, so that e.g. adding `1e8` to the outcome
  gave zero or `NaN` standard errors with the `"moments"`, `"compress"` and
  `"mundlak"` strategies (and wrong `"compress"` HC1 standard errors with
  weights). Such variables are now shifted by their means in a second pass
  over the data, which only runs when it is needed: a mean more than 1000
  standard deviations from zero (see `dbreg.center_tol` in `?"dbreg-options"`).
  Estimates are reported for the original variables. Regressors and
  instruments far from zero (e.g. `1e6 + x`) are now kept, as by `lm()`,
  instead of being dropped as collinear with the intercept. Without an
  intercept, the squared residuals are summed directly, which also fixes
  `dbbinsreg()` standard errors for such outcomes. (#97)
- On connections that return 64-bit integers (such as RPostgres and SQL Server
  via ODBC), `dbreg()` and `dbivreg()` now handle observation and cluster
  counts correctly when calculating standard errors, p-values, and confidence
  intervals. Large fixed-effect and cluster IDs stay distinct, and `i()` uses
  their exact values. Predictions also handle 64-bit integer regressors.
  (#95)
- With `strategy = "demean"`, regressors absorbed by the fixed effects are now
  dropped (and listed in `collin.var`) even when demeaning leaves rounding
  noise rather than exact zeros, as in `fixest`. Previously they could be kept
  with meaningless estimates and huge standard errors, e.g. a regressor
  absorbed by a combination of two fixed effects, or one with non-integer
  values that is constant within a fixed effect. (#91)
- With `strategy = "moments"`, regressors dropped because of collinearity are
  now reported in `collin.var` and printed, as with the other strategies. (#91)
- `dbivreg()` with fixed effects now drops exogenous regressors and
  instruments absorbed by the fixed effects (listed in `collin.var`), as
  `fixest` does. Previously an exactly absorbed one stopped the fit with
  "Instrument matrix is rank deficient", and one demeaned to rounding noise
  was kept with a meaningless estimate. (#91)
- `dbbinsreg()` quantile bins (`binspos = "qs"`) are now defined by value
  rather than with SQL `NTILE()`, which numbered rows and so split tied `x`
  values across bins depending on the backend's row order. Breaks are exact
  quantiles (type 2, as in `binsreg`) and bin 1 is `[b0, b1]`, bin i is
  `(b_{i-1}, b_i]`. Results are now the same on every backend and match
  `binsreg`'s bins. The constrained (`smooth > 0`) path uses the same bins.
  Evenly spaced bins (`binspos = "es"`) and user-supplied breaks keep their
  existing left-closed convention, `[b_{i-1}, b_i)`. (#87)
- `dbbinsreg()` now stops with a clear message if `x` contains `Inf` (or
  `NaN`, on a backend where it does not count as missing: see above).
  Previously these values ended up in the last bin and gave it a non-finite
  `x` mean.
- `dbbinsreg()` no longer returns fewer, oddly numbered bins when `x` is
  heavily tied (e.g. counts, or `month`). Repeated quantile breaks are dropped
  and the remaining bins are numbered 1, 2, ..., with a message such as
  "Ties in `x` reduced the number of bins from 10 to 3".
- `dbbinsreg()` no longer drops the extreme rows when `x` is an exact-decimal
  column (e.g. PostgreSQL `NUMERIC`), and handles `integer64` columns. Rows
  with a missing cluster are excluded from the bins when clustered SEs are
  requested, matching what `dbreg()` fits. `binspos = "es"` no longer samples
  `x` it doesn't use.
- `dbbinsreg(binspos = "es")` now works on SQLite (it used `LEAST()`, which
  SQLite doesn't have).
- On Spark, the random sample used for large-data bin breaks was Spark's
  `TABLESAMPLE (n ROWS)`, which is a `LIMIT` rather than a random sample. It
  now uses a random filter. On all backends the sample is now drawn after
  removing incomplete rows, so it holds the requested number of usable rows.
- When breaks come from a sample (large data, or `randcut < 1`), the outer
  breaks are the true minimum and maximum of `x`, so no rows fall outside the
  bins.
- Alternating projections and constrained `dbbinsreg()` (`smooth > 0`) now
  run on open-source Spark and Databricks clusters, which have no `CREATE
  TEMPORARY TABLE ... AS`: intermediate results are cached temporary views
  there, and session temporary tables on Databricks SQL warehouses. (#89)
- `dbbinsreg()` now works on non-DuckDB backends (e.g. Spark, SQLite) for
  unconstrained binscatters. Previously it errored with "In-memory data frames
  are only supported with DuckDB connections".
- `dbbinsreg()` with `p > 0` no longer misassigns bin slopes when a bin is
  empty or dropped for having too few observations (fitted points used the
  slope of a different bin), and no longer returns `NaN` for a bin with a
  single `x` value.
- Alternating projections no longer fail with an SQL error when a fixed-effect
  or cluster variable also appears as a regressor. Invalid `dbreg.ap_max_iter`
  and `dbreg.ap_tol` options now produce a clear error. (#79)
- Fixed a typo in `<dbreg.object>$coeftable` column names that was obscuring
  some downstream functions, e.g. stars in `modelsummary::modelsummary`. (#62)
- Fixed `dbreg_is_balanced_panel()` to correctly detect unbalanced panels with
  missing cells (previously only checked for unequal cell counts).
- The CR1 small-sample correction for clustered SEs now uses
  `(G/(G-1)) * ((N-1)/(N-K))`, matching `fixest`, instead of
  `(G/(G-1)) * (N/(N-K))`. Similarly, `ssc = "nested"` now excludes `G-1` (not
  `G`) parameters for each fixed effect nested within the cluster variable. In
  practice, clustered SEs shift by a relative factor of roughly `1/(2N)` under
  the default `ssc = "full"` (and are essentially unchanged under `"nested"`),
  which is negligible for large datasets. But it does mean that `dbreg` now
  matches `fixest` to numerical precision in small samples too. (#66)
- With `drop_missings = TRUE` (the default), rows with a missing cluster
  variable are now dropped, as in `fixest`. Previously they were kept and
  treated as their own cluster. (#66)
- Clustered SEs for the `"compress"` strategy no longer stall when there are
  many grouping columns. (#66)
- Transformed formula terms, e.g. `log(y) ~ x` or `y ~ log(x) + I(x^2)`, now
  throw an informative error. Previously these were silently reduced to their
  underlying variables (e.g., regressing on `x` instead of `log(x)`). Please
  create such variables in the data (or a database view) first. (#66)
- Requests to omit the intercept (`y ~ 0 + x` or `y ~ x - 1`) are now honoured
  for models without fixed effects, in both `dbreg()` and `dbivreg()`.
  Previously an intercept was always added. As in `lm()`, the first factor
  keeps all of its levels and R2 is uncentred. (#68, #73)
- `predict()` now rebuilds the design matrix from the model formula, fixing
  predictions for models with interactions (e.g., `"mundlak"`), factors, or no
  intercept. (#67, #73)
- Variable names that aren't valid SQL identifiers (e.g., `Sepal.Length`,
  names with spaces, or reserved words) and factor levels with spaces or other
  special characters now work in `dbreg()`, `dbivreg()` and `dbbinsreg()`.
  Results use the original names. (#58)
- Plain factor regressors (without interactions) now work for the
  `"moments"`, `"demean"` and `"mundlak"` strategies, and factor levels are
  read from all rows rather than the first 100,000. (#76)
- `predict()` now errors for `"demean"` models with more than two fixed
  effects. Previously it silently ignored the third and later fixed effects,
  returning incorrect predictions. (#66)
- `sql_model_matrix()` (and thus interaction/factor terms) now generates
  backend-portable schema and factor-level queries, fixing failures on SQL
  Server and other non-DuckDB backends. (#66)
- Sufficient statistics and HC1/clustered scores are now computed in double
  precision on all backends. Previously, they were cast to `FLOAT`, which is
  single precision on DuckDB, MySQL, Spark and Athena, limiting the
  `"demean"` and `"mundlak"` strategies (and robust SEs) to ~1e-8 accuracy.
  (#78)
- The `"mundlak"` strategy now includes group means of every regressor column,
  incl. factor dummies and interactions. Previously only raw numeric variables
  were averaged, so models with factors or interactions didn't match the
  equivalent fixed effects estimates. Time-invariant regressors now keep their
  coefficient (dropping their collinear group mean) instead of erroring. (#77)
- Clustered SEs for the `"compress"` strategy no longer error for models with
  interaction terms.

### Documentation

- The website now includes a variety of tutorials, including a "Get started"
  vignette. (#120)

### Internals

- Cross-backend tests: `make test-backends` fits the same models on
  PostgreSQL, MySQL, MariaDB, SQL Server, SQLite and Spark in containers and
  checks them against `fixest`, and can also run against a Databricks
  workspace. (#96, #110)
- Everything that differs between database backends now lives in
  `R/sql_dialect.R`. (#99)
- HC1 and clustered standard errors use shorter queries, and fixed-effect
  summaries need fewer round trips to the database. (#116)
- The test suite runs much faster: GLM reference fits on poorly connected
  fixed effects no longer use needlessly tight `fixest` tolerances.
- Update maintainer email.
- Added a `CLAUDE.md` context file for sharper AI-assisted development, as well
  as a `Makefile` for automating dev workflows. (#64)
- Refactored and modularized the codebase to make it more efficient and safer.
  (#65)
- Much faster cluster-robust SEs for the `"compress"` strategy with many
  clusters. Cluster scores are now aggregated with sparse matrix operations
  (#72) and, when there are few compressed cells (e.g. a panel clustered by
  unit), summed directly in the database instead of being fetched into R (#84).
- Internal arguments now flow through a single `inputs` environment (filled in
  place via `env2env()`), simplifying function signatures. (#74)
- Estimation internals now share a common set of building blocks (estimation
  frames, a cross-moment matrix, estimator fits, and a SQL score pass for
  robust/clustered meat matrices), which `dbreg()` and `dbivreg()` both use.
  This removes a lot of duplicated code and should make it easier to add new
  estimators. (#66)

## v0.0.3

_**dbreg** v0.0.3 is a big release, containing many new features and some
important breaking changes. We have closed out most of items on our
[TODO](https://github.com/grantmcdermott/dbreg/issues/5) list and this will
probably be our final "beta" release before submitting to CRAN._

### Website

- We finally have a package website:
[grantmcdermott.com/dbreg](https://grantmcdermott.com/dbreg/index.html) 🎉

### Breaking changes

- The behaviour of the `"mundlak"` strategy has been changed. (#24)
  - The old `"mundlak"` strategy is remapped to the new `"demean"` (alias
    `"within"`) strategy, to better reflect the fact that this strategy invokes
    a (double) demeaning transformation. Users who want the old behaviour should
    thus use `"demean"` instead of `"mundlak"`.
  - Simultaneously, we now provide a revised `"mundlak"` strategy that
    implements a "true" Mundlak/CRE estimator; see New features below.
- For estimations with two fixed effects on _unbalanced_ panels,
  `strategy="auto"` now errors when the compression limits are exceeded. It does
  this to avoid silently selecting a different estimand (i.e., Mundlak/CRE
  instead of TWFE). For these ambiguous cases, users will now be prompted to
  explicitly choose `"compress"` (with higher limits) or `"mundlak"` (different
  model and thus potentially different coefficients). (#24)
- The default `verbose` behaviour is changed to `FALSE`. Users can revert to
  the old behaviour for a single call (i.e., `dbreg(..., verbose = TRUE)`), or
  set it globally (i.e., `options(dbreg.verbose = TRUE)`). (#33)
- Technically not a breaking change, since we currently support backwards
  compatibility, but several minor arguments have been renamed/superseded. (#34)
  - `query_only` -> `sql_only` (in `dbreg`)
  - `fes` -> `fe` (in `print.dbreg`, `coef.dbreg`, `confint.dbreg`, etc.)

### New features

Major new features

- We have added new/revised acceleration strategies. (#24)
  - The `"demean"` (alias `"within"`) strategy implements a (double) demeaning
    transformation and is particularly suited to (balanced) panels with one or
    two fixed effects. Note the underlying query is the same as the _old_
    `"mundlak"` strategy, which was somewhat erroneously named. Speaking of
    which...
  - The revised `"mundlak"` strategy now implements a "true" Mundlak/CRE
    (correlated random effects) estimator by regressing Y on X plus group
    means of X. Unlike the `"demean"` strategy (above), this revised `"mundlak"`
    model obtains consistent coefficients regardless of panel structure (incl.
    unbalanced panels) and supports any number of fixed effects. However, users
    should note that Mundlak/CRE is a different model from "vanilla" fixed
    effects---albeit asymptotically equivalent under certain assumptions---and
    may obtain different coefficients as a result.
  - Please consult the expanded `Acceleration Strategies` section in the
    `?dbreg` helpfile for technical details.
- Add support for clustered standard errors. Follows the `fixest` API:

  ```r
  dbreg(..., vcov = ~cluster_var)
  ```

  Please note that these clustered SEs are computed _analytically_ (not
  bootstrapped) and should thus add minimal overhead to your regressions. See
  the updated README for examples. (#29)
- Added support for binscatter regressions on database backends via the
  `dbbinsreg()` function. This function attempts to mimic the main API of the
  **binsreg** package (modulo some simplifications), but should be much faster
  on big datasets. (#32)
- Added support for interaction terms in formulas (e.g., `y ~ x1 * x2 | fe`).
  Interactions are expanded to SQL via the new (user-facing)
  `sql_model_matrix()` function and work with all acceleration strategies.
  Collinear terms (e.g., treatment main effects absorbed by unit FEs in DiD
  models) are automatically detected and dropped. (#48)

  - Note that interactions support also enables basic event-study estimations,
    although the reference period needs to be specified manually, e.g.:

    ```r
    data("base_did", package = "fixest")
    did = transform(base_did, period = factor(period))
    did$period = relevel(did$period, ref = "5")
    dbreg(y ~ x1 + treat:period | id + period, data = did)
    ```

Other new features

- The `"auto"` strategy logic now considers a `compress_nmax` threshold, which
  governs the maximum allowable size of the compressed data object (default
  threshold = 1 million rows). This additional guardrail is intended to avoid
  cases where the `"compress"` strategy satisfies the `compress_ratio`
  threshold, but could still return a prohibitively large dataset. The most
  common example would be querying a massive dataset on a remote database, where
  network latency makes data I/O transfer expensive, even though we've achieved
  good compression relative to the original data size. (#10)
  - Aside: Improved documentation and messaging (when `verbose = TRUE`) should
    also help users understand the `"auto"` strategy decision tree.
- Enabled weights for double demean (within) specification. (#13)
- Estimations now report some goodness-of-fit statistics like R2 and RMSE,
  powered by the (user-facing) `gof()` function. (#21)
- Added support for various `*.dbreg` methods (#21, #30):
  - From **stats**: `coef()`, `confint()`, `predict()`, and `vcov()`.
  - From **broom**/**generics**: `tidy()` and `glance()`. These also enable
  post-processing operations like exporting results to coefficient tables via
  `modelsummary::msummary()`. Thanks to @HariharanJayashankar for the request in
  #20.
- Better documentation. (#28, #36, #43, and various other PRs)

Bug fixes

- Added QR decomposition fallback for regression calculations, for cases where
  the default Cholesky solver fails. (#7)
- Improved integration for running regressions on AWS Athena datasets via the
  **noctua** package/driver. (#8)
- Automatically drop incomplete cases (i.e., missing values) prior to any
  aggregation steps, avoiding mismatched matrices during estimation. (#19)
- User-specified `compress_ratio` values should now bind in all cases.
  Previously, these could sometimes be silently ignored due to internal
  overrides. Also, clarify in the argument documentation that the default
  (automatic) `compress_ratio` threshold can vary based on heuristics related to
  model structure. (#25)
- Correctly estimate HC1 standard errors for the `"moments"`, `"demean"`, and
  `"mundlak"` strategies. While the old analytic HC1 approach worked (and still
  does) for the `"compress"` case, it led to misleading SEs for these other
  strategies. The fix does impose some additional computational overhead, since
  it requires a second pass over the data to calculate the individual errors
  and "meat" of the sandwich matrix. But testing suggests that this leads to a
  <2x increase in total estimation time, which seems a reasonable tradeoff for
  heteroskedastic-robust SEs. (#27)
- Fixed a bug for in-memory `dbreg(..., data = <data>)` cases, where factor
  variables in X could cause the `"compress"` strategy to fail. (#41)

Internals

- Added unit testing framework using **tinytest**. (#16)
- Added GitHub Actions CI. (#18)

## v0.0.2

**IMPORTANT BREAKING CHANGE:**

The package has been renamed to **dbreg** to better reflect the fact that it
supports multiple database backends. (#4)

Other breaking changes

- The default `vcov` is now "iid". (#2 @grantmcdermott)

New features

- The new `dbreg(..., strategy = <strategy>)` argument allows users to choose
  between different acceleration strategies for efficient computation of the
  regression coefficients and standard errors. This includes `"compress"` (the
  old default), as well as `"mundlak"` or `"moments"`. The latter two strategies
  are newly introduced in **dbreg** v0.0.2 and offer important advantages in the
  case of true panel data. If an explicit strategy is not provided by the user,
  then `dbreg()` will invoke some internal heuristics to determine the optimal
  strategy based on the size and structure of the data. (#2 @jamesbrandecon
  and @grantmcdermott)

Project

- @jamesbrandecon has joined the project as a core contributor.

## v0.0.1

* Initial GitHub release (as **duckreg**).
