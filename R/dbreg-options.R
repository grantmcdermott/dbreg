#' Global options
#'
#' @description
#' **dbreg** reads a few global options, which can be set with [options()],
#' e.g. `options(dbreg.verbose = TRUE)`.
#'
#' @section General:
#' - `dbreg.verbose`: Default for the `verbose` argument of [dbreg()],
#'   [dbivreg()] and [dbbinsreg()]. Default `FALSE`.
#'
#' @section Factor regressors:
#' Without fixed effects, the `"moments"` strategy aggregates cross-moments
#' within factor cells when the regressors include factors or `i()` terms,
#' rather than expanding every dummy row by row.
#'
#' - `dbreg.factor_moments_max`: Largest number of values in the table of
#'   cells read into R: at most one cell per combination of the factors'
#'   levels (or missing values), times the columns of that table (one per
#'   regressor, plus a count and the sums of the numeric cross-products).
#'   Larger designs are expanded row by row. Default `5e7`; `0` always expands
#'   row by row.
#'
#' @section Direct fixed effects solver:
#' When the `"demean"` strategy can't demean analytically (unbalanced or
#' weighted two-way FE, or three or more FE), [dbreg()] and [dbivreg()] solve
#' the FE normal equations directly from sufficient statistics: sums within
#' FE levels and crosstabs of the FE, computed in SQL. The FE with the most
#' levels is eliminated in the database and only the system over the levels
#' of the other FE is solved in R, by preconditioned conjugate gradients. The
#' demeaned rows are then formed in SQL. There is no iteration over the rows,
#' so the cost does not grow with how poorly the FE are connected (e.g.
#' workers who rarely change firms). Alternating projections remain the
#' fallback.
#'
#' On well-connected FE, such as random assignment or products sold in most
#' stores, alternating projections converge in a few cycles and can be 2-3x
#' faster than the direct solver. But both are fast in these "dense" cases,
#' taking about a second on 5M rows. On poorly connected FE, such as workers
#' who rarely change firms or many FE levels observed only once, the direct
#' solver is typically 50-100x faster and alternating projections may not
#' converge at all. Since the potential loss is small and the potential gain
#' is large, the direct solver is the default.
#'
#' - `dbreg.ap_solver`: `"auto"` (default) uses the direct solver on every
#'   backend, and alternating projections when it fails. It is tested on
#'   DuckDB and Spark; on other backends, an error in the direct solver
#'   (e.g. an unsupported SQL feature) falls back to alternating projections
#'   with a warning asking you to report it. `"moments"` uses the direct
#'   solver without the cap below (an error if it fails). `"iterative"`
#'   always uses alternating projections. GLMs with FE always use the direct
#'   solver: where a linear model would fall back, they stop with an error,
#'   and `"iterative"` is an error with two or more FE.
#'   The reduced system is solved by Jacobi-preconditioned conjugate
#'   gradients, applied without forming it until the work spent reaches the
#'   cost of forming it (at most twice the cost of the better choice), with a
#'   sparse Cholesky preconditioner as a last resort.
#' - `dbreg.fe_max_crosstab`: Largest number of crosstab rows that `"auto"`
#'   reads into R from a backend other than DuckDB, where they travel over
#'   the network; above it, `"auto"` falls back to alternating projections
#'   for linear models, and stops with an error for GLMs.
#'   The crosstabs have one row per distinct pair of levels of the largest FE
#'   and another FE (three numbers), so in a panel they can approach the
#'   number of data rows times the number of other FE. Default `1e7`. This is
#'   higher than `compress_nmax` because the rows are narrow and the
#'   fallback is costlier. Raise it on a fast connection to a large machine.
#' - `dbreg.fe_tol`: Relative residual at which the reduced system is solved.
#'   Default `1e-12`.
#' - `dbreg.fe_max_iter`: Maximum conjugate gradient iterations. Default
#'   `5000`.
#' - `dbreg.fe_max_residual`: Largest relative residual accepted before
#'   falling back to alternating projections. Default `1e-6`.
#'
#' @section Centering:
#' Sums of squares cancel when a variable's variation is small next to its
#' level (e.g. an outcome of `1e8` plus noise), which loses the residual sum
#' of squares and makes regressors look collinear with the constant. In
#' models with an intercept, [dbreg()] and [dbivreg()] shift such variables by
#' their means and sum the moments in a second pass over the data. Estimates
#' are reported for the original variables.
#'
#' - `dbreg.center_tol`: A variable is centered when its sum of squares about
#'   its mean is less than this fraction of its sum of squares about zero.
#'   Default `1e-6`, i.e. a mean more than 1000 standard deviations from
#'   zero. `0` turns centering off.
#'
#' @section Alternating projections:
#' Alternating projections (AP) recover exact fixed effects when the
#' `"demean"` strategy can't demean analytically and the direct solver is not
#' used (see above). Used by [dbreg()] and [dbivreg()].
#'
#' - `dbreg.ap_max_iter`: Maximum number of AP cycles. Default `100`.
#' - `dbreg.ap_tol`: Convergence tolerance, i.e. the largest absolute
#'   (weighted) group mean left in any demeaned variable. Default `1e-10`. On
#'   large datasets, AP can stall around `1e-8` because of floating-point
#'   noise, so a looser tolerance (e.g. `1e-7`) or `strategy = "mundlak"` may
#'   be needed.
#' - `dbreg.ap_method`: How each AP cycle is computed in SQL. `"join"` writes
#'   group means to a table and joins them back, once per fixed effect.
#'   `"window"` uses window functions instead, chaining several cycles into a
#'   single table write. Default `"window"` on Spark/Databricks, where each
#'   table write is costly, and `"join"` elsewhere.
#' - `dbreg.ap_batch_size`: Number of cycles per table write for
#'   `"window"`. Convergence is checked after each batch, so up to
#'   `dbreg.ap_batch_size - 1` extra cycles may run. Default `3`.
#'
#' @section Generalized linear models:
#' Used by [dbreg()] with a `family` other than `"gaussian"`.
#'
#' - `dbreg.glm_tol`: Convergence tolerance of iteratively reweighted least
#'   squares: the relative change of the deviance,
#'   `|dev - dev_old| / (0.1 + |dev|)`, as in [stats::glm()] and
#'   `fixest::feglm()`. Default `1e-8`.
#' - `dbreg.glm_max_iter`: Maximum number of iterations, and of step halvings
#'   within one. Default `25`.
#'
#' @section Athena:
#' Athena has no temporary tables, so the intermediate tables of the direct
#' FE solver, alternating projections, GLMs and [dbbinsreg()] are regular
#' tables in the connection's database (its `schema_name`), written as
#' Parquet to S3 and deleted, with their files, when done. This needs
#' permission to create and delete tables in that database (AWS Glue
#' `CreateTable`, `GetTable`, `DeleteTable`) and to write, list and delete
#' objects under the S3 location (`s3:PutObject`, `s3:ListBucket`,
#' `s3:DeleteObject`). Without the last, the tables are dropped from the
#' catalog but their files stay, with a warning naming the location. Tables
#' (named `dbreg_*`) and files (under `dbreg_tmp/`) also stay if R exits
#' before **dbreg** can clean up.
#'
#' - `dbreg.athena_tmp_location`: S3 prefix (e.g. `"s3://bucket/tmp/"`)
#'   under which these tables are written, in a `dbreg_tmp/` folder. Default
#'   `NULL`: the connection's `s3_staging_dir`. Where the workgroup
#'   overrides client-side settings, tables go to its own output location
#'   instead; that fallback is not used when this option is set.
#'
#' @section BigQuery:
#' BigQuery has temporary tables only in scripts and sessions, which
#' **bigrquery** doesn't open, so the intermediate tables of the direct FE
#' solver, alternating projections, GLMs and [dbbinsreg()] are regular tables
#' (named `dbreg_*`), deleted when done. Each is set to expire after a day,
#' in case R exits before **dbreg** can delete it. This needs permission to
#' create and delete tables in their dataset.
#'
#' - `dbreg.bigquery_tmp_dataset`: dataset for these tables, as
#'   `"dataset"` or `"project.dataset"`. Default `NULL`: the connection's
#'   default dataset. Set it when that dataset is read-only (e.g. a public
#'   dataset, connected to with your own project as `billing`).
#'
#' @examples
#' # Set an option for a block of code, then restore the previous value
#' op = options(dbreg.ap_tol = 1e-8)
#' options(op)
#' @name dbreg-options
NULL
