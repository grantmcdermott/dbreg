#' Run a regression on a database backend
#'
#' @description
#' Leverages the power of databases to run regressions on very large datasets,
#' which may not fit into R's memory. Various acceleration strategies allow for
#' highly efficient computation, while robust standard errors are computed from
#' sufficient statistics.
#'
#' @param fml A \code{\link[stats]{formula}} representing the relation to be
#' estimated. Fixed effects should be included after a pipe, e.g
#' `fml = y ~ x1 + x2 | fe1 + f2`. Interaction terms are supported using
#' standard R syntax (`:` for interactions, `*` for main effects plus
#' interaction). `fixest`-style `i()` terms are also supported, e.g.
#' `i(period, treat, ref = 5)` for event studies; see
#' [sql_model_matrix()] for details. Transformations and literals are not yet
#' supported.
#' @param conn Database connection, e.g. created with
#' \code{\link[DBI]{dbConnect}}. Can be either persistent (disk-backed) or
#' ephemeral (in-memory). If no connection is provided, then an ephemeral
#' \code{\link[duckdb]{duckdb}} connection will be created automatically and
#' closed before the function exits. Note that a persistent (disk-backed)
#' database connection is required for larger-than-RAM datasets in order to take
#' advantage of out-of-core functionality like streaming (where supported).
#' @param table,data,path Mutually exclusive arguments for specifying the data
#' table (object) to be queried. In order of precedence:
#' - `table`: Character string giving the name of the data table in an
#' existing (open) database connection.
#' - `data`: R dataframe that can be copied over to `conn` as a temporary
#' table for querying via the DuckDB query engine. Ignored if `table` is
#' provided.
#' - `path`: Character string giving a path to the data file(s) on disk, which
#' will be read into `conn`. Internally, this string is passed to the `FROM`
#' query statement, so could (should) include file globbing for
#' Hive-partitioned datasets, e.g. `"mydata/**/.*parquet"`. For more precision,
#' however, it is recommended to pass the desired database reader function as
#' part of this string, e.g. `"read_parquet('mydata/**/*.parquet')"` for DuckDB;
#' note the use of single quotes.
#' Ignored if either `table` or `data` is provided.
#' @param family Error distribution and link, as for [stats::glm()]: a family
#' object, function or name. The default `"gaussian"` fits a linear model.
#' Also supported: `binomial` and `quasibinomial` (logit, probit or cloglog
#' link), and `poisson` and `quasipoisson` (log link). See the Generalized
#' Linear Models section below.
#' @param offset Column whose values enter the linear predictor with a
#' coefficient fixed at 1: a column name, or a one-sided formula of the
#' column or of `log()`, `exp()` or `sqrt()` of it (e.g. `~log(exposure)`).
#' For linear models, the outcome less the offset is regressed on the
#' regressors. `predict()` adds it back from `newdata`.
#' @param weights Column to use as observation weights, given as a character
#' string or a one-sided formula (e.g. `~w`, as in **fixest**), or NULL
#' (default) for unweighted regression. Weights must be non-negative;
#' rows with zero weight are dropped. Weighted regressions support `"iid"`,
#' `"hc1"`, and clustered SEs, and are compatible with all strategies.
#' @param vcov Character string or formula denoting the desired type of variance-
#' covariance correction / standard errors. Options are `"iid"` (default),
#' `"hc1"` (heteroskedasticity-consistent), or a one-sided formula like
#' `~cluster_var` for cluster-robust standard errors. As in **fixest**, use
#' `~firm + year` for multiway clustering (Cameron, Gelbach and Miller, 2011)
#' and `~firm^year` to cluster by the combinations of two variables; terms can
#' be mixed, e.g. `~firm^product + year`, up to four-way. Multiway clustered
#' SEs use the smallest number of clusters G in the G/(G-1) correction and,
#' when the variance matrix is not positive semi-definite, set its negative
#' eigenvalues to zero (with a warning), matching `fixest::feols()` defaults.
#' Clustered p-values and confidence intervals use G - 1 degrees of freedom
#' (the smallest G with multiway clustering), as **fixest** does by default,
#' rather than the residual degrees of freedom.
#' Note that `"hc1"` and clustered SEs require a second pass over the data
#' unless `strategy = "compress"` to construct the residuals.
#' @param strategy Character string indicating the preferred acceleration
#'   strategy. The default `"auto"` will pick an optimal strategy based on
#'   internal heuristics. Users can also override with one of the following
#'   explicit strategies: `"compress"`, `"demean"` (alias: `"within"`),
#'   `"mundlak"`, or `"moments"`. See the Acceleration Strategies section below
#'   for details.
#' @param compress_ratio,compress_nmax Numeric(s). Parameters that help to
#'   determine the acceleration `strategy` under the default `"auto"` option.
#'
#'   - `compress_ratio` defines the compression ratio threshold, i.e. numeric
#'     in the range `[0,1]` defining the minimum acceptable compressed versus
#'     the original data size. Default value of `NULL` means that the threshold
#'     will be automatically determined based on some internal heuristic
#'     (e.g., 0.01 for models without fixed effects).
#'   - `compress_nmax` defines the maximum allowable size (in rows) of the
#'     compressed dataset that can be serialized into R. Pays heed to the idea
#'     that big data serialization can be costly (esp. for remote databases),
#'     even if we have achieved good compression on top of the original dataset.
#'     Default value is 1e6 (i.e., a million rows).
#'
#'   See the Acceleration Strategies section below for further details.
#' @param cluster Optional. Provides an alternative way to specify
#' cluster-robust standard errors (i.e., instead of `vcov = ~cluster_var`).
#' Either a one-sided formula (e.g., `~firm` or `~firm + year`) or a character
#' vector (e.g., `c("firm", "year")` for two-way or `"firm^year"` for
#' interacted clustering).
#' @param ssc Character string controlling the small-sample correction for
#' clustered standard errors. Options are `"nested"` (default) or `"full"`.
#' With `"nested"`, fixed effects that are nested within a cluster variable
#' (any of them, with multiway clustering) are excluded from K in the CR1
#' correction, matching the default of `fixest::feols()` (`K.fixef =
#' "nonnested"`). As there, a fixed effect that is also a cluster variable
#' (e.g. `y ~ x | firm, vcov = ~firm`) is nested without a check; other fixed
#' effects are checked in one extra query, unless every cluster variable is
#' a fixed effect. With `"full"`, all parameters (including fixed effect
#' dummies) are counted in K, which skips that query. Only applies to
#' strategies with fixed effects (Mundlak uses explicit group mean regressors,
#' not FE dummies). The difference only matters with few observations per FE
#' level.
#' @param sql_only Logical indicating whether only the underlying compression
#'   SQL query should be returned (i.e., no computation will be performed).
#'   Default is `FALSE`.
#' @param data_only Logical indicating whether only the compressed dataset
#'   should be returned (i.e., no regression is run). Default is `FALSE`. With
#'   `strategy = "compress"`, the summary columns (`dbreg_n`, `dbreg_sum_w`,
#'   `dbreg_sum_wy`, ...) follow the grouping columns.
#' @param drop_missings Logical indicating whether incomplete cases (i.e., rows
#'   where any of the dependent, independent or FE variables are
#'   missing) should be dropped. Missing means `NULL`, and also `NaN` on DuckDB,
#'   Spark and Postgres, where it is a value rather than a `NULL`. The default is
#'   `TRUE`, according with standard
#'   regression software. It is *strongly* recommended not to change this value
#'   unless you are absolutely sure that your data have no missings and you wish
#'   to skip some internal checks. (Even then, it probably isn't worth it.)
#' @param verbose Logical. Print auto strategy and progress messages to the
#'   console? Defaults to `FALSE`. This can be overridden for a single call
#'   by supplying `verbose = TRUE`, or set globally via
#'   `options(dbreg.verbose = TRUE)`.
#' @param ... Additional arguments. Currently ignored, except to handle
#'   superseded arguments for backwards compatibility.
#'
#' @return A list of class "dbreg" containing various slots, including a table
#' of coefficients (which the associated `print` method will display).
#'
#' @section Acceleration Strategies:
#'
#' `dbreg` offers four primary acceleration strategies for estimating regression
#' results from simplified data representations. Below we use the shorthand
#' Y (outcome), X (explanatory variables), and FE (fixed effects) for exposition
#' purposes:
#'
#' 1. `"compress"`: compresses the data via a `GROUP BY` operation (using X and
#'    the FE as groups), before running weighted least squares on this much
#'    smaller dataset:
#'    \deqn{\hat{\beta} = (X_c' W X_c)^{-1} X_c' W Y_c}
#'    where \eqn{W = \text{diag}(n_g)} are the group frequencies. This procedure
#'    follows Wong et al. (2021).
#' 2. `"moments"`: computes sufficient statistics (\eqn{X'X, X'y}) directly via
#'    SQL aggregation, returning a single-row result. This solves the standard
#'    OLS normal equations \eqn{\hat{\beta} = (X'X)^{-1}X'y}. Limited to cases
#'    without FE. With factor regressors (or `i()` terms), the query instead
#'    returns one row per factor cell, with the sums of the numeric
#'    cross-products within the cell, from which X'X is assembled (see
#'    `dbreg.factor_moments_max` in [dbreg-options]); `data_only = TRUE` keeps
#'    the single-row result.
#' 3. `"demean"` (alias `"within"`): subtracts group-level means from both Y and
#'    X before computing sufficient statistics (per the `"moments"` strategy).
#'    For example, given unit \eqn{i} and time \eqn{t} FE, we apply double
#'    demeaning:
#'    \deqn{\ddot{Y}_{it} = \beta \ddot{X}_{it} + \varepsilon_{it}}
#'    where \eqn{\ddot{X} = X - \bar{X}_i - \bar{X}_t + \bar{X}}. This
#'    (single-pass) within transformation is algebraically equivalent to the
#'    fixed effects projection---i.e., Frisch-Waugh-Lovell partialling out---in
#'    the presence of a single FE. It is also identical for the two-way FE
#'    (TWFE) case if your panel is balanced. For unbalanced two-way panels,
#'    however, the double demeaning strategy is not algebraically equivalent to
#'    the fixed effects projection and therefore does not recover the exact TWFE
#'    coefficients. In such cases, and also for weighted two-way FE or three
#'    or more FE, `dbreg` solves the FE normal equations directly from
#'    sufficient statistics computed in SQL (sums within FE levels and
#'    crosstabs of the FE), without iterating over the rows, and then forms
#'    the demeaned rows in SQL. This recovers the exact FE coefficients. When
#'    the FE crosstabs are too large to read into R from a backend other
#'    than DuckDB (see `dbreg.fe_max_crosstab`), or if the direct solve fails,
#'    it falls back to alternating projections (AP), at the cost of extra
#'    passes over the data. See [dbreg-options] for tuning options.
#' 4. `"mundlak"`: a generalized Mundlak (1978), or correlated random effects
#'    (CRE) estimator that regresses Y on X plus group means of X:
#'    \deqn{Y_{it} = \alpha + \beta X_{it} + \gamma \bar{X}_i + \varepsilon_{it} \quad \text{(one-way)}}
#'    \deqn{Y_{it} = \alpha + \beta X_{it} + \gamma \bar{X}_{i} + \delta \bar{X}_{t} + \varepsilon_{it} \quad \text{(two-way, etc.)}}
#'    Unlike `"demean"`, Y is not transformed, so predictions are on the
#'    original scale. Supports any number of FE and works correctly for any
#'    panel structure (balanced or unbalanced). However, note that CRE is a
#'    *different model* from FE: while coefficients are asymptotically
#'    equivalent under certain assumptions, they will generally differ in
#'    finite samples.
#'
#' The relative efficiency of each of these strategies depends on the size and
#' structure of the data, as well as the number of unique regressors and FE. For
#' (quote unquote) "standard" cases, the `"compress"` strategy can yield
#' remarkable performance gains and should justifiably be viewed as a good
#' default. However, the compression approach tends to be less efficient for
#' true panels (repeated cross-sections over time), where N >> T. In such
#' cases, it can be more efficient to use a demeaning strategy that first
#' controls for (e.g. subtracts) group means, before computing sufficient
#' statistics on the aggregated data. The reason for this is that time and unit
#' FE are typically high dimensional, but covariate averages are not; see
#' Arkhangelsky & Imbens (2024).
#' 
#' However, the demeaning approaches invite tradeoffs of their own. For example,
#' the single-pass double demeaning transformation only obtains exact TWFE
#' results for balanced panels with two FE. For unbalanced panels, weighted
#' regressions, or three or more FE, `dbreg` solves the FE exactly from
#' sufficient statistics or, as a fallback, by alternating projections (iterative
#' demeaning, exact but with multiple passes, and slow to converge when the FE
#' are poorly connected). In such cases, `"mundlak"` (CRE)
#' may be preferable as it is a single-pass estimator that obtains consistent
#' coefficients regardless of panel structure and FE count, but at the "cost" of
#' recovering a different estimand. (It is a different model to TWFE, after
#' all.) See Wooldridge (2025) for an extended discussion of these issues.
#' 
#' Users should weigh these tradeoffs when choosing their acceleration strategy.
#' Summarising, we can provide a few guiding principles. `"compress"` is a good
#' default that guarantees the "exact" FE estimates and is usually very 
#' efficient (barring data I/O costs and high FE dimensionality). `"mundlak"` is
#' another efficient alternative provided that the CRE estimand is acceptable
#' (don't be alarmed if your coefficients are not identical). Finally, the
#' `"demean"` and `"moments"` strategies are great for particular use cases
#' (i.e., balanced panels and cases without FE, respectively).
#' 
#' If this all sounds like too much to think about, don't fret. The good news
#' is that `dbreg` can do a lot (all?) of the deciding for you. Specifically, it
#' will invoke an `"auto"` heuristic behind the scenes if a user does not
#' provide an explicit acceleration strategy. Working through the heuristic
#' logic does impose some additional overhead, but this should be negligible in
#' most cases (certainly compared to the overall time savings). The `"auto"`
#' heuristic is as follows:
#'
#' - IF no FE AND (any continuous regressor OR poor compression ratio OR too big
#'   compressed data) THEN `"moments"`.
#' - ELSE IF 1 FE AND (poor compression ratio OR too big compressed data) THEN
#'   `"demean"`.
#' - ELSE IF 2 FE AND (poor compression ratio OR too big compressed data):
#'   - IF balanced panel THEN `"demean"`.
#'   - ELSE `"demean"` via the direct FE solver (or alternating projections).
#' - ELSE IF 3+ FE AND (poor compression ratio OR too big compressed data)
#'   THEN `"demean"` via the direct FE solver (or alternating projections).
#' - ELSE THEN `"compress"`.
#' 
#' _Tip: set `dbreg(..., verbose = TRUE)` to print information about the auto
#' strategy decision criteria._
#'
#' @section Generalized Linear Models:
#'
#' With a `family` other than `"gaussian"`, `dbreg` fits a generalized linear
#' model by iteratively reweighted least squares (IRLS), as
#' `fixest::feglm()` does. Each iteration is a weighted least squares fit of
#' the working response \eqn{z} on X with working weights \eqn{w}, both
#' computed in SQL from the previous iteration's linear predictor \eqn{\eta}:
#' \deqn{\mu = g^{-1}(\eta), \quad w = \mu'^2 / V(\mu), \quad z = \eta + (y - \mu) / \mu'}
#' with \eqn{\mu' = d\mu / d\eta}. Each iteration is thus one pass over the
#' data, with the `"moments"` strategy without FE and `"demean"` with FE
#' (demeaned by the direct FE solver; see `dbreg.ap_solver` in
#' [dbreg-options]). FE levels whose outcome is all 0 (or, for binomial, all
#' 1) are dropped first. Iterations stop when the deviance changes by less
#' than `dbreg.glm_tol` (relative), and a step that raises the deviance is
#' halved.
#'
#' Standard errors (`"iid"`, `"hc1"` or clustered) are those of
#' `fixest::feglm()`: the iid ones carry its small sample correction
#' \eqn{(n - 1) / (n - K)}, with K the coefficients and FE levels, and are
#' scaled by the estimated dispersion for the quasi families. `predict()`
#' returns the response (default) or the linear predictor (`type = "link"`),
#' including the estimated FE values of each row's levels.
#'
#' @references
#' Arkhangelsky, D. & Imbens, G. (2024)
#' \cite{Fixed Effects and the Generalized Mundlak Estimator}.
#' The Review of Economic Studies, 91(5), pp. 2545–2571.
#' Available: https://doi.org/10.1093/restud/rdad089
#'
#' Mundlak, Y. (1978)
#' \cite{On the Pooling of Time Series and Cross Section Data}.
#' Econometrica, 46(1), pp. 69–85.
#' Available: https://doi.org/10.2307/1913646
#'
#' Wong, J., Forsell, E., Lewis, R., Mao, T., & Wardrop, M. (2021).
#' \cite{You Only Compress Once: Optimal Data Compression for Estimating Linear Models.}
#' arXiv preprint arXiv:2102.11297.
#' Available: https://doi.org/10.48550/arXiv.2102.11297
#'
#' Wooldridge, J.M. (2025)
#' \cite{Two-way fixed effects, the two-way mundlak regression, and difference-in-differences estimators}.
#' Empirical Economics, 69, pp. 2545–2587.
#' Available: https://doi.org/10.1007/s00181-025-02807-z
#'
#' @seealso \code{\link[DBI]{dbConnect}} for creating database connections,
#' \code{\link[duckdb]{duckdb}} for DuckDB-specific connections
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbExistsTable dbGetInfo dbGetQuery dbIsValid dbRemoveTable dbWriteTable
#' @importFrom duckdb duckdb duckdb_register duckdb_unregister
#' @importFrom Formula Formula
#' @importFrom Matrix chol2inv crossprod Diagonal sparse.model.matrix
#' @importFrom stats aggregate as.formula formula pt reformulate setNames terms
#' @importFrom glue glue glue_sql
#'
#' @examples
#' ## In-memory data ----
#' 
#' # We can pass in-memory R data frames to an ephemeral DuckDB connection via
#' # the `data` argument. This is convenient for small(er) datasets and demos.
#'
#' # Default "compress" strategy reduces the data to 4 rows before running OLS
#' dbreg(weight ~ Diet, data = ChickWeight)
#' 
#' # Compare with lm
#' summary(lm(weight ~ Diet, data = ChickWeight))$coefficients
#' 
#' # Add "fixed effects" after a `|` 
#' dbreg(weight ~ Time | Diet, data = ChickWeight)
#' 
#' # "robust" SEs can also be computed using a sufficient statistics approach
#' dbreg(weight ~ Time | Diet, data = ChickWeight, vcov = "hc1")
#' dbreg(weight ~ Time | Diet, data = ChickWeight, vcov = ~Chick)
#' 
#' # Different acceleration strategies + specifications
#' dbreg(weight ~ Time | Diet, data = ChickWeight, strategy = "demean")
#' dbreg(weight ~ Time | Diet, data = ChickWeight, strategy = "mundlak")
#' dbreg(weight ~ Time | Diet + Chick, data = ChickWeight, strategy = "mundlak") # two-way Mundlak
#' dbreg(weight ~ Time, data = ChickWeight, strategy = "moments") # no FEs
#' # etc.
#' 
#' # Generalized linear models, e.g. a logit
#' dbreg(am ~ wt + hp, data = mtcars, family = binomial)
#'
#' # Interactions: does the effect of Time vary by Diet?
#' # (Diet main effects are collinear with Chick FE, so these drop out)
#' dbreg(weight ~ Time * Diet | Chick, data = ChickWeight)
#' 
#' # Event study with fixest-style i() terms (reference period 5)
#' if (requireNamespace("fixest", quietly = TRUE)) {
#'   data("base_did", package = "fixest")
#'   dbreg(y ~ x1 + i(period, treat, ref = 5) | id + period, data = base_did)
#' }
#' 
#' #
#' ## DBI connection ----
#' 
#' # For persistent databases or more control, use the `conn` + `table` args.
#' # Again, we use DuckDB below but any other DBI-supported backend should work
#' # too (e.g., odbc, bigrquery, noctua (AWS Athena),  etc.) See:
#' # https://r-dbi.org/backends/
#' 
#' library(DBI)
#' con = dbConnect(duckdb::duckdb())
#' dbWriteTable(con, "cw", as.data.frame(ChickWeight))
#' 
#' dbreg(weight ~ Time | Diet, conn = con, table = "cw")
#' 
#' # Tip: Rather than creating or writing (temp) tables, use CREATE VIEW to
#' # define subsets or computed columns without materializing data. This is more
#' # efficient and especially useful for filtering or adding variables.
#' dbExecute(
#'   con,
#'   "
#'   CREATE VIEW cw1 AS
#'   SELECT *
#'   FROM cw
#'   WHERE Diet = 1
#'   "
#' )
#' dbreg(weight ~ Time | Chick, conn = con, table = "cw1")
#' 
#' #
#' ## Path to file ----
#' #
#' # For file-based data (e.g., parquet), use the path argument.
#' 
#' tmp = tempfile(fileext = ".parquet")
#' dbExecute(con, sprintf("COPY cw TO '%s' (FORMAT PARQUET)", tmp))
#' 
#' dbreg(weight ~ Time | Diet, path = tmp)
#' 
#' # Cleanup
#' dbDisconnect(con)
#' unlink(tmp)
#' 
#' #
#' ## Big dataset ----
#' 
#' # For a more compelling and appropriate dbreg use-case, i.e. regression on a
#' # big (~180 million row) dataset of Hive-partioned parquet files, see the
#' # package website:
#' # https://grantmcdermott.com/dbreg/
#' @export
dbreg = function(
  fml,
  conn = NULL,
  table = NULL,
  data = NULL,
  path = NULL,
  weights = NULL,
  vcov = c("iid", "hc1"),
  strategy = c("auto", "compress", "moments", "demean", "within", "mundlak"),
  compress_ratio = NULL,
  compress_nmax = 1e6,
  cluster = NULL,
  ssc = c("nested", "full"),
  sql_only = FALSE,
  data_only = FALSE,
  drop_missings = TRUE,
  verbose = getOption("dbreg.verbose", FALSE),
  # (after the arguments of earlier versions, which positional calls keep)
  family = "gaussian",
  offset = NULL,
  ...
) {

  verbose = isTRUE(verbose)
  ssc = match.arg(ssc)
  vcov_parsed = parse_vcov_args(vcov, cluster)
  vcov_type_req = vcov_parsed[["vcov_type"]]
  cluster_var = vcov_parsed[["cluster_var"]]
  cluster_dims = vcov_parsed[["cluster_dims"]]
  strategy = match.arg(strategy)
  if (strategy == "within") strategy = "demean"  # alias
  family = glm_family(family) # NULL for OLS
  weights = parse_weights(weights)
  offset_parsed = parse_offset(offset)
  offset = offset_parsed[["var"]]
  offset_fun = offset_parsed[["fun"]]

  # superseded args handled through ...
  dots = list(...)
  if (length(dots)) {
    if (!is.null(dots[["query_only"]]) && !identical(sql_only, dots[["query_only"]])) {
      sql_only = dots[["query_only"]]
      warning("The `query_only` argument has been superseded by `sql_only` and will be deprecated in a future `dbreg` release.\n")
    }
  }

  # Collect the (normalised) arguments into the `inputs` environment, which
  # the rest of the pipeline reads from and writes to (reference semantics)
  inputs = new.env(parent = emptyenv())
  env2env(
    environment(),
    inputs,
    c(
      "fml", "conn", "table", "data", "path", "family", "weights", "offset", "offset_fun", "vcov_type_req",
      "cluster_var", "cluster_dims", "ssc", "strategy", "sql_only", "data_only", "compress_ratio",
      "compress_nmax", "drop_missings", "verbose"
    )
  )
  # Release any connection/registration we create, including on errors during
  # input processing (process_dbreg_inputs() records them in `inputs` first)
  on.exit(release_db_setup(inputs[["conn"]], inputs[["own_conn"]], inputs[["registered_table"]]), add = TRUE)

  # Process and validate inputs (writes parsed/derived fields into `inputs`)
  process_dbreg_inputs(inputs)

  # GLMs: IRLS on the moments or demean frames (R/glm.R)
  if (!is.null(family)) {
    chosen_strategy = glm_strategy(inputs)
    # (evaluated first: it registers the display names finalize reads)
    result = execute_glm_strategy(inputs, chosen_strategy)
    return(finalize_dbreg_result(result, inputs, chosen_strategy))
  }

  # Choose strategy (mutates inputs[["is_balanced"]], inputs[["compression_ratio_est"]])
  chosen_strategy = choose_strategy(inputs)

  # Execute chosen strategy (see R/strategies.R)
  result = switch(
    chosen_strategy,
    # sufficient statistics with no fixed effects
    "moments" = execute_moments_strategy(inputs),
    # fixed effects via demeaning (1 FE: analytic; 2+ FE: direct solver, or
    # alternating projections as a fallback)
    "demean" = execute_demean_strategy(inputs),
    # true Mundlak/CRE: Y ~ X + group means of X
    "mundlak" = execute_mundlak_strategy(inputs),
    # group by regressors (+ fixed effects) -> frequency-weighted rows -> WLS
    "compress" = execute_compress_strategy(inputs),
    stop("Unknown strategy: ", chosen_strategy)
  )
  # Finalize result
  finalize_dbreg_result(result, inputs, chosen_strategy)
}

#' Process and validate dbreg inputs
#'
#' Reads the user arguments from the `inputs` environment (see [dbreg()]) and
#' writes the parsed and derived fields back into it: the database connection,
#' the formula components, the filtered `from_statement`, etc.
#'
#' @param inputs Environment created by [dbreg()].
#' @keywords internal
process_dbreg_inputs = function(inputs) {
  env2env(
    inputs,
    environment(),
    c(
      "fml", "conn", "table", "data", "path", "weights", "offset", "family", "cluster_var", "cluster_dims",
      "compress_ratio", "drop_missings"
    )
  )

  db_setup = setup_db_connection(conn, table, data, path, caller = "dbreg")
  conn = db_setup[["conn"]]
  own_conn = db_setup[["own_conn"]]
  registered_table = db_setup[["registered_table"]]
  # Record the connection straight away so the caller can release it, even if
  # validation below fails
  env2env(environment(), inputs, c("conn", "own_conn", "registered_table"))
  from_statement = db_setup[["from_statement"]]

  # Parse (and validate) the formula with the user's names
  fml_parsed = parse_regression_formula(fml)
  # Only the "auto" strategy without FE uses this (see choose_strategy())
  any_continuous = inputs[["strategy"]] == "auto" && !length(fml_parsed[["fe"]]) &&
    !is.null(registered_table) &&
    any_continuous_vars(data, fml_parsed[["xvars"]], conn, from_statement)
  weights_display = weights

  # Give model variables SQL-safe names (see safe_source()) and re-parse;
  # results are mapped back to display names at the end. GLMs select all the
  # columns of their working rows, and linear offsets add a working outcome,
  # so both read the model variables only.
  src = safe_source(
    conn,
    from_statement,
    c(model_vars(fml_parsed[["fml"]]), weights, cluster_var, offset),
    project = !is.null(family) || !is.null(offset)
  )
  from_statement = src[["from_statement"]]
  name_map = src[["map"]]
  source_map = name_map
  fml_parsed = parse_regression_formula(src[["to_safe"]](fml))
  weights = src[["to_safe"]](weights)
  offset = src[["to_safe"]](offset)
  cluster_var = src[["to_safe"]](cluster_var)
  cluster_dims = if (!is.null(cluster_dims)) lapply(cluster_dims, src[["to_safe"]])
  fml = fml_parsed[["fml"]]
  yvar = fml_parsed[["yvar"]]
  xvars = fml_parsed[["xvars"]]
  term_labels = fml_parsed[["term_labels"]]
  has_interactions = fml_parsed[["has_interactions"]]
  fe = fml_parsed[["fe"]]
  # With FE the intercept is absorbed, so `- 1` / `0 +` only matters without FE
  intercept = fml_parsed[["has_intercept"]] || length(fe) > 0

  # In-memory data are checked by (display) column name; otherwise the database
  # is probed using the (safe) source names
  validate_weights(if (is.null(data)) weights else weights_display, data, conn, from_statement)

  compress_ratio = resolve_compress_ratio(compress_ratio, fe)

  from_statement = filter_estimation_sample(
    from_statement,
    vars = c(yvar, xvars, fe, cluster_var, offset),
    weights = weights,
    drop_missings = drop_missings,
    conn = conn
  )
  is_balanced = NULL
  # The offset's column (for predict()), and its SQL: the column, or a
  # transformation of it (see parse_offset())
  offset_col = offset
  if (!is.null(offset)) {
    offset = offset_sql(inputs[["offset_fun"]], offset, conn, from_statement, check = !isTRUE(inputs[["sql_only"]]))
  }
  # Linear models with an offset regress the outcome less the offset (GLMs add
  # it to the linear predictor: R/glm.R)
  if (!is.null(offset) && is.null(family)) {
    y_offset = paste(
      dialect_cast_double(conn, yvar),
      "-",
      dialect_cast_double(conn, offset)
    )
    from_statement = glue("FROM (SELECT *, {y_offset} AS dbreg_y_offset {from_statement}) AS dbreg_offset")
    name_map = c(name_map, dbreg_y_offset = restore_names(yvar, name_map))
    yvar = "dbreg_y_offset"
  }

  env2env(
    environment(),
    inputs,
    c(
      "fml", "yvar", "xvars", "term_labels", "has_interactions", "intercept", "fe",
      "from_statement", "compress_ratio", "any_continuous", "is_balanced",
      "weights", "offset", "offset_col", "cluster_var", "cluster_dims", "name_map", "source_map"
    )
  )
  invisible(inputs)
}

# Transformations of a column allowed in an offset formula
offset_funs = c("log", "exp", "sqrt")

#' Parse the offset argument
#'
#' A column name, or a one-sided formula whose right-hand side is a column or
#' one of `offset_funs` applied to a column (e.g. `~log(exposure)`).
#'
#' @param offset `NULL`, a column name or a one-sided formula.
#' @return List: `var`, the column name, and `fun`, the transformation (`NULL`
#'   if none).
#' @keywords internal
parse_offset = function(offset) {
  if (is.null(offset) || (is.character(offset) && length(offset) == 1L)) {
    return(list(var = offset, fun = NULL))
  }
  if (inherits(offset, "formula") && length(offset) == 2L) {
    rhs = offset[[2]]
    if (is.name(rhs)) {
      return(list(var = as.character(rhs), fun = NULL))
    }
    # (one positional argument: `log(base = x)` is not `log(x)`)
    if (is.call(rhs) && length(rhs) == 2L && is.null(names(rhs)) && is.name(rhs[[1]]) && is.name(rhs[[2]]) &&
      as.character(rhs[[1]]) %in% offset_funs) {
      return(list(var = as.character(rhs[[2]]), fun = as.character(rhs[[1]])))
    }
  }
  stop(
    "`offset` must be a column name or a one-sided formula with a column, or log(), exp() or sqrt() of a column, ",
    "e.g. ~log(exposure). Store other transformations in a column first.",
    call. = FALSE
  )
}

#' Parse the weights argument
#'
#' @param weights `NULL`, a column name or a one-sided formula of a column
#'   (e.g. `~w`).
#' @return The column name, or `NULL`.
#' @keywords internal
parse_weights = function(weights) {
  if (inherits(weights, "formula") && length(weights) == 2L && is.name(weights[[2]])) {
    return(as.character(weights[[2]]))
  }
  if (is.null(weights) || (is.character(weights) && length(weights) == 1L)) {
    return(weights)
  }
  stop(
    "`weights` must be a column name or a one-sided formula of a column, e.g. ~w. ",
    "Store transformations in a column first.",
    call. = FALSE
  )
}

#' SQL of an offset
#'
#' Checks first that the column is in the domain of the transformation, so
#' that backends agree (`LN(0)` is an error on some, `-Inf` or `NULL` on
#' others).
#'
#' @param fun Transformation (one of `offset_funs`), or `NULL`.
#' @param col Column (SQL-safe name).
#' @param conn Database connection.
#' @param from_statement FROM clause of the estimation sample.
#' @param check Run the domain check (skipped for `sql_only`, which returns
#'   the SQL without reading the data).
#' @return SQL expression of the offset.
#' @keywords internal
offset_sql = function(fun, col, conn, from_statement, check = TRUE) {
  if (is.null(fun)) {
    return(col)
  }
  bad = switch(fun, log = paste(col, "<= 0"), sqrt = paste(col, "< 0"), NULL)
  if (check && !is.null(bad)) {
    sql = paste0("SELECT ", dialect_count(conn), " AS n FROM (SELECT * ", from_statement, ") AS dbreg_offset WHERE ", bad)
    n_bad = as.numeric(db_query(conn, sql)[["n"]])
    if (n_bad > 0) {
      stop(sprintf("The offset %s() is undefined for %s row(s) of the estimation sample.", fun, format(n_bad)), call. = FALSE)
    }
  }
  x = dialect_cast_double(conn, col)
  switch(fun, log = dialect_ln(conn, x), exp = sprintf("EXP(%s)", x), sqrt = sprintf("SQRT(%s)", x))
}

#' Heuristic: does any regressor look continuous?
#'
#' Only checkable for in-memory `data` registered with DuckDB; callers skip it
#' otherwise. Used by the `"auto"` strategy to steer away from `"compress"`.
#' Distinct values are counted in the database, stopping as soon as the
#' threshold is exceeded.
#' @keywords internal
any_continuous_vars = function(data, vars, conn, from_statement) {
  if (is.null(data)) {
    return(FALSE)
  }
  is_continuous = function(v) {
    xv = data[[v]]
    if (!is.numeric(xv) || is.integer(xv)) {
      return(FALSE)
    }
    thr = min(50, 0.2 * length(xv))
    sql = glue_sql(
      "SELECT COUNT(*) AS k FROM (SELECT DISTINCT {`v`} {DBI::SQL(from_statement)} LIMIT {floor(thr) + 1}) t",
      .con = conn
    )
    db_query(conn, sql)[["k"]] > thr
  }
  for (v in vars) {
    if (is_continuous(v)) {
      return(TRUE)
    }
  }
  FALSE
}

#' Validate or default the `compress_ratio` threshold
#' @keywords internal
resolve_compress_ratio = function(compress_ratio, fe) {
  if (is.null(compress_ratio)) {
    # Stricter compress_ratio logic for 1 and 2 FE cases
    return(if (length(fe) %in% 1:2) 0.6 else 0.01)
  }
  if (!(is.numeric(compress_ratio) && compress_ratio >= 0 && compress_ratio <= 1)) {
    stop("Argument `compress_ratio` ratio must be a numeric in the range [0, 1]\n.")
  }
  compress_ratio
}

#' Validate a weights argument
#'
#' Checks that `weights` names a single column and, where cheap, that its
#' values are finite (in-memory data) and non-negative.
#' @keywords internal
validate_weights = function(weights, data, conn, from_statement) {
  if (is.null(weights)) {
    return(invisible(NULL))
  }
  if (!is.null(data)) {
    if (!weights %in% names(data)) {
      stop("Weight column '", weights, "' not found in data.")
    }
    wv = data[[weights]]
    if (any(!is.finite(wv) & !is.na(wv))) {
      stop("Weights must be finite.")
    }
    if (any(wv < 0, na.rm = TRUE)) {
      stop("Weights must be non-negative.")
    }
  } else {
    neg_sql = dialect_limit(
      conn,
      glue("SELECT 1 AS neg FROM (SELECT * {from_statement}) t WHERE {weights} < 0"),
      1
    )
    has_neg = tryCatch(nrow(db_query(conn, neg_sql)) > 0, error = function(e) {
      stop("Could not validate weight column '", weights, "': ", conditionMessage(e), call. = FALSE)
    })
    if (isTRUE(has_neg)) {
      stop("Weights must be non-negative.")
    }
  }
  invisible(NULL)
}

#' Restrict the estimation sample
#'
#' Appends a WHERE clause dropping rows with missing `vars` (if
#' `drop_missings`) and non-positive weights. NaN counts as missing, as in R:
#' see [sql_not_nan()].
#' @keywords internal
filter_estimation_sample = function(from_statement, vars, weights = NULL, drop_missings = TRUE, conn = NULL) {
  vars = unique(vars[!is.na(vars) & nzchar(vars)])
  # Wrap in subquery if from_statement contains clauses that must come after WHERE
  wrapped = from_statement
  if (grepl("WHERE|LIMIT|ORDER\\s+BY|GROUP\\s+BY|HAVING", from_statement, ignore.case = TRUE)) {
    wrapped = glue("FROM (SELECT * {from_statement}) AS subq")
  }
  where_clauses = c(
    if (isTRUE(drop_missings)) paste0(vars, " IS NOT NULL"),
    if (!is.null(weights)) paste0(weights, " > 0"),
    sql_not_nan(conn, wrapped, c(if (isTRUE(drop_missings)) vars, weights))
  )
  if (!length(where_clauses)) {
    return(from_statement)
  }
  glue("
  {wrapped}
  WHERE {paste(where_clauses, collapse = ' AND ')}
  ")
}

#' NaN filter
#'
#' `NOT` [dialect_is_nan()] clauses for the floating-point columns among
#' `vars`, on the backends where NaN is a value rather than a `NULL`: there a
#' NaN passes `IS NOT NULL` and `> 0`, and one NaN makes every moment NaN. The
#' columns tested are those an empty result returns as plain doubles. Dates
#' and `integer64` columns carry a class and are skipped, but drivers that
#' return 64-bit integers or decimals as plain doubles (DuckDB's default, for
#' instance) get a test on those too: harmless, and cheap.
#' @param conn Database connection (`NULL`: no clauses).
#' @param from_statement `FROM` clause the columns are read from.
#' @param vars Column names.
#' @return Character vector of SQL predicates (possibly empty).
#' @keywords internal
sql_not_nan = function(conn, from_statement, vars) {
  vars = unique(vars[!is.na(vars) & nzchar(vars)])
  if (is.null(conn) || !length(vars) || is.null(dialect_is_nan(conn, vars[1L]))) {
    return(character(0))
  }
  # A failing query is left to the fit, which runs the same query and gives
  # the error users know
  schema = tryCatch(
    dbGetQuery(conn, dialect_limit(conn, glue("SELECT {paste(vars, collapse = ', ')} {from_statement}"), 0)),
    error = function(e) NULL
  )
  if (is.null(schema)) {
    return(character(0))
  }
  # A result without the columns would drop the filter silently, and a NaN
  # would then end the fit with an obscure error: say so
  if (ncol(schema) != length(vars)) {
    warning(
      "Could not read the column types of ", paste(vars, collapse = ", "),
      ", so NaN values are not treated as missing.", call. = FALSE
    )
    return(character(0))
  }
  float = vapply(schema, function(x) is.double(x) && !is.object(x), logical(1))
  if (!any(float)) {
    return(character(0))
  }
  paste("NOT", dialect_is_nan(conn, vars[float]))
}

# sql_weight_expr: returns a weight expression or NULL if no weights
sql_weight_expr = function(weights) {
  if (is.null(weights)) {
    return(NULL)
  }
  glue("1.0 * {weights}")
}

# sql_weighted_sum: SUM(expr) or SUM(w * expr) with alias
sql_weighted_sum = function(expr, weights_expr, alias) {
  if (is.null(weights_expr)) {
    return(glue("SUM({expr}) AS {alias}"))
  }
  glue("SUM(({weights_expr}) * ({expr})) AS {alias}")
}

# sql_weighted_mean: AVG(expr) or weighted mean with alias. The expression is
# cast to double first: AVG() of an integer column is an integer on SQL
# Server, and integer division truncates on Postgres, SQL Server and SQLite
sql_weighted_mean = function(expr, weights_expr, alias, conn) {
  expr = dialect_cast_double(conn, expr)
  if (is.null(weights_expr)) {
    return(glue("AVG({expr}) AS {alias}"))
  }
  glue("SUM(({weights_expr}) * ({expr})) / SUM({weights_expr}) AS {alias}")
}

# build_weighted_moment_terms: aggregate terms for weighted sufficient stats.
# Aliases use variable indices (sum_w{i}, sum_w{i}_y, sum_w{i}_{j} for i <= j)
# and are read back into a matrix by cross_moments(). Set intercept = FALSE to
# skip the linear sums (e.g., for demeaned data). `count` counts rows when
# unweighted: pass dialect_count(conn), COUNT_BIG on SQL Server. `prefix` is
# prepended to every alias: queries that also return user columns (compress)
# pass "dbreg_", which user columns can't start with (see safe_identifiers()).
build_weighted_moment_terms = function(
  y_sql,
  x_sql = character(0),
  weights_expr = NULL,
  intercept = TRUE,
  prefix_terms = NULL,
  include_w_sq = FALSE,
  count = "COUNT(*)",
  prefix = ""
) {
  alias = function(x) paste0(prefix, x)
  weights_sq_expr = if (is.null(weights_expr)) NULL else glue("({weights_expr}) * ({weights_expr})")
  moment_terms = c(
    prefix_terms,
    if (is.null(weights_expr)) glue("{count} AS {alias('sum_w')}") else glue("SUM({weights_expr}) AS {alias('sum_w')}"),
    sql_weighted_sum(y_sql, weights_expr, alias("sum_wy")),
    sql_weighted_sum(glue("({y_sql}) * ({y_sql})"), weights_expr, alias("sum_wy_sq"))
  )

  if (isTRUE(include_w_sq)) {
    moment_terms = c(
      moment_terms,
      if (is.null(weights_sq_expr)) {
        glue("{count} AS {alias('sum_w2')}")
      } else {
        glue("SUM({weights_sq_expr}) AS {alias('sum_w2')}")
      },
      sql_weighted_sum(y_sql, weights_sq_expr, alias("sum_w2y")),
      sql_weighted_sum(glue("({y_sql}) * ({y_sql})"), weights_sq_expr, alias("sum_w2y_sq"))
    )
  }

  for (i in seq_along(x_sql)) {
    moment_terms = c(
      moment_terms,
      if (intercept) sql_weighted_sum(x_sql[i], weights_expr, alias(sprintf("sum_w%d", i))),
      sql_weighted_sum(glue("({x_sql[i]}) * ({y_sql})"), weights_expr, alias(sprintf("sum_w%d_y", i)))
    )
    for (j in seq_len(i)) {
      moment_terms = c(
        moment_terms,
        sql_weighted_sum(glue("({x_sql[j]}) * ({x_sql[i]})"), weights_expr, alias(sprintf("sum_w%d_%d", j, i)))
      )
    }
  }

  moment_terms
}

#' Check if a two-way panel is balanced
#' @keywords internal
dbreg_is_balanced_panel = function(inputs) {
  env2env(inputs, environment(), c("conn", "from_statement", "fe"))
  if (length(fe) != 2) {
    return(NA)
  }
  fe_expr = paste(fe, collapse = ", ")
  balance_sql = glue(
    "SELECT COUNT(DISTINCT cnt) AS n_distinct_counts, COUNT(*) AS n_cells, ",
    "(COUNT(DISTINCT {fe[1]}) * COUNT(DISTINCT {fe[2]})) AS n_expected ",
    "FROM (SELECT COUNT(*) AS cnt, {fe[1]}, {fe[2]} {from_statement} GROUP BY {fe_expr}) t"
  )
  res = tryCatch(db_query(conn, balance_sql), error = function(e) NULL)
  if (is.null(res)) {
    return(NA)
  }
  res[["n_distinct_counts"]] == 1 && res[["n_cells"]] == res[["n_expected"]]
}

# AP implementation: "window" (SQL window sweeps) or "join" (group-mean
# table joined back per FE). The default depends on the backend (see
# dialect_ap_method()); override with options(dbreg.ap_method).
ap_method = function(backend) {
  method = getOption("dbreg.ap_method", dialect_ap_method(backend))
  if (!identical(method, "window") && !identical(method, "join")) {
    stop('[dbreg] dbreg.ap_method must be "window" or "join".', call. = FALSE)
  }
  method
}

# SQL for `cycles` full AP cycles using window functions. Each sweep subtracts
# the weighted mean of every `_tilde` column within one FE, using the preceding
# sweep's result. One subquery per sweep, because SQL cannot nest window aggregates.
sql_ap_window_sweeps = function(table, keep_cols, tilde_names, fe, cycles) {
  sql = paste0("SELECT * FROM ", table)
  for (fe_k in rep(fe, cycles)) {
    projected = sprintf(
      "%1$s - SUM(__w * %1$s) OVER (PARTITION BY %2$s) / SUM(__w) OVER (PARTITION BY %2$s) AS %1$s",
      tilde_names, fe_k
    )
    sql = paste0("SELECT ", paste(c(keep_cols, projected), collapse = ", "), " FROM (", sql, ") ap")
  }
  sql
}

#' Alternating projections (AP) for exact multi-way FE demeaning
#' @keywords internal
dbreg_alternating_projections = function(
  inputs,
  xvars_sql,
  xvar_names,
  max_iter = getOption("dbreg.ap_max_iter", 100L),
  tol = getOption("dbreg.ap_tol", 1e-10)
) {
  env2env(inputs, environment(), c(
    "conn", "from_statement", "fe", "yvar", "weights", "cluster_var",
    "verbose"
  ))
  positive = function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  if (!positive(max_iter) || max_iter %% 1 != 0) {
    stop("[dbreg] dbreg.ap_max_iter must be a positive integer.", call. = FALSE)
  }
  if (!positive(tol)) {
    stop("[dbreg] dbreg.ap_tol must be a positive number.", call. = FALSE)
  }
  backend = detect_backend(conn)
  use_windows = ap_method(backend) == "window"
  batch_size = 1L
  if (use_windows) {
    batch_size = getOption("dbreg.ap_batch_size", 3L)
    if (!positive(batch_size) || batch_size %% 1 != 0) {
      stop("[dbreg] dbreg.ap_batch_size must be a positive integer.", call. = FALSE)
    }
  }
  weights_expr = sql_weight_expr(weights)
  if (is.null(weights_expr)) {
    weights_expr = "1.0"
  }

  # FE and cluster identifiers must survive every AP table, including when
  # they are also regressors (which are otherwise replaced by `_tilde` columns).
  id_cols = unique(c(fe, cluster_var))
  id_cols = id_cols[!is.na(id_cols) & id_cols != ""]

  seed = paste0(
    format(Sys.time(), "%Y%m%d_%H%M%S"),
    "_",
    sprintf("%06d", sample.int(1e6, 1))
  )
  base_table = dialect_temp_name(backend, paste0("dbreg_ap_base_", seed))
  cur_table = dialect_temp_name(backend, paste0("dbreg_ap_cur_", seed))
  alt_table = dialect_temp_name(backend, paste0("dbreg_ap_alt_", seed))
  mean_table = dialect_temp_name(backend, paste0("dbreg_ap_m_", seed))

  success = FALSE
  on.exit({
    if (!success) {
      dialect_drop_table(backend, conn, cur_table)
      dialect_drop_table(backend, conn, alt_table)
      dialect_drop_table(backend, conn, mean_table)
      dialect_drop_table(backend, conn, base_table)
    }
  }, add = TRUE)

  base_select = c(
    setdiff(id_cols, c(yvar, xvar_names)), # overlaps are selected below
    sprintf("%s AS %s", yvar, yvar),
    sprintf("%s AS %s", xvars_sql, xvar_names),
    sprintf("%s AS __w", weights_expr)
  )
  base_sql = paste0("SELECT ", paste(base_select, collapse = ", "), " ", from_statement)
  dialect_create_temp_table(backend, conn, base_table, base_sql)

  vars_all = c(yvar, xvar_names)
  tilde_names = paste0(vars_all, "_tilde")
  mean_names = paste0(vars_all, "_mean")

  # Iterate in double precision (e.g. averaging DECIMAL inputs keeps their
  # fixed scale on some backends)
  tilde_cols = sprintf("%s AS %s", dialect_cast_double(conn, vars_all), tilde_names)
  init_sql = paste0(
    "SELECT ",
    paste(c(id_cols, "__w", tilde_cols), collapse = ", "),
    " FROM ",
    base_table
  )
  dialect_create_temp_table(backend, conn, cur_table, init_sql)

  # Windows run `batch_size` cycles per table write (fewer writes, but up to
  # batch_size - 1 extra cycles past convergence); joins check every cycle.
  iter = 0L
  while (iter < max_iter) {
    cycles = min(batch_size, max_iter - iter)
    iter = iter + cycles
    if (use_windows) {
      window_sql = sql_ap_window_sweeps(cur_table, c(id_cols, "__w"), tilde_names, fe, cycles)
      dialect_create_temp_table(backend, conn, alt_table, window_sql)
      dialect_drop_table(backend, conn, cur_table)
      tmp = cur_table
      cur_table = alt_table
      alt_table = tmp
    } else {
      for (fe_k in fe) {
        mean_cols = vapply(vars_all, function(v) {
          sprintf("SUM(__w * %s_tilde) / SUM(__w) AS %s_mean", v, v)
        }, character(1))
        mean_sql = paste0(
          "SELECT ",
          fe_k,
          ", ",
          paste(mean_cols, collapse = ", "),
          " FROM ",
          cur_table,
          " GROUP BY ",
          fe_k
        )
        dialect_create_temp_table(backend, conn, mean_table, mean_sql)

        update_cols = c(
          sprintf("t.%s", id_cols),
          "t.__w",
          sprintf("t.%s_tilde - m.%s_mean AS %s_tilde", vars_all, vars_all, vars_all)
        )
        update_sql = paste0(
          "SELECT ",
          paste(update_cols, collapse = ", "),
          " FROM ",
          cur_table,
          " t JOIN ",
          mean_table,
          " m ON t.",
          fe_k,
          " = m.",
          fe_k
        )
        dialect_create_temp_table(backend, conn, alt_table, update_sql)

        dialect_drop_table(backend, conn, cur_table)
        dialect_drop_table(backend, conn, mean_table)
        tmp = cur_table
        cur_table = alt_table
        alt_table = tmp
      }
    }

    # Convergence check: max absolute weighted group mean across all FEs,
    # in a single UNION ALL query, or one query per FE on backends that can't
    # read a temporary table twice in one query.
    mean_cols = paste(
      sprintf("SUM(__w * %s_tilde) / SUM(__w) AS %s_mean", vars_all, vars_all),
      collapse = ", "
    )
    outer_cols = paste(sprintf("MAX(ABS(%s)) AS max_%s", mean_names, vars_all), collapse = ", ")
    group_means = sprintf("SELECT %s FROM %s GROUP BY %s", mean_cols, cur_table, fe)
    inner_sql = if (dialect_reopens_temp_table(backend)) paste(group_means, collapse = " UNION ALL ") else group_means
    max_abs = max(0, vapply(inner_sql, function(sql) {
      res = db_query(conn, paste0("SELECT ", outer_cols, " FROM (", sql, ") t"))
      max(-Inf, unlist(res[1, ]), na.rm = TRUE)
    }, numeric(1)))

    if (isTRUE(verbose)) {
      message("[AP] iter ", iter, ": max abs mean = ", sprintf("%.4e", max_abs))
    }

    if (is.finite(max_abs) && max_abs < tol) {
      success = TRUE
      return(list(table = cur_table, base_table = base_table))
    }
  }

  stop(
    "[dbreg] Alternating projections did not converge within ",
    max_iter,
    " iterations (max abs mean = ",
    sprintf("%.4e", max_abs),
    ").\n\n",
    "Options:\n",
    "  - Increase tolerance: options(dbreg.ap_tol = 1e-7)\n",
    "  - Increase iterations: options(dbreg.ap_max_iter = 500)\n",
    "  - Use strategy = 'mundlak' (single-pass CRE estimator, no iteration needed)\n",
    "See ?`dbreg-options` for details.",
    call. = FALSE
  )
}

#' Choose regression strategy based on inputs and auto logic
#' @keywords internal
choose_strategy = function(inputs) {
  env2env(inputs, environment(), c(
    "strategy", "fe", "verbose", "any_continuous", "compress_ratio",
    "compress_nmax", "conn", "from_statement", "xvars", "weights", "caller"
  ))
  tag = if (is.null(caller)) "dbreg" else caller

  # Compression ratio estimator
  estimate_compression = function() {
    key_cols = c(xvars, fe)
    if (!length(key_cols)) {
      return(1)
    }

    # Helper to count distinct tuples (works for single or multi-column)
    count_distinct_tuples = function(cols) {
      cols_expr = paste(cols, collapse = ", ")
      # Use subquery counting distinct tuples (portable and works in DuckDB/SQL Server/etc)
      sql = glue(
        "SELECT {dialect_count(conn, alias = 'g')} FROM (SELECT DISTINCT {cols_expr} {from_statement}) t"
      )
      db_query(conn, sql)[["g"]]
    }

    # Rows and distinct tuples (and, for the message, FE groups) in one scan,
    # approximately where the backend can (within about 1%: enough for the
    # thresholds). If that query fails (e.g. a type the backend can't hash),
    # count exactly instead
    cols_expr = paste(key_cols, collapse = ", ")
    approx_distinct = dialect_approx_count_distinct(conn, key_cols)
    approx_fe = if (verbose && length(fe)) dialect_approx_count_distinct(conn, fe)
    res = NULL
    if (!is.null(approx_distinct)) {
      res = tryCatch(db_query(conn, glue(
        "SELECT {dialect_count(conn, alias = 'n')}, {approx_distinct} AS g",
        if (!is.null(approx_fe)) glue(", {approx_fe} AS g_fe") else "",
        " FROM (SELECT {cols_expr} {from_statement}) t"
      )), error = function(e) NULL)
    }
    # unique FE groups: only reported (approximate when counted with the rest)
    n_groups_fe = NA_integer_
    fe_approx = FALSE
    if (!is.null(res)) {
      total_n = res[["n"]]
      n_groups_total = res[["g"]]
      if (!is.null(approx_fe)) {
        n_groups_fe = res[["g_fe"]]
        fe_approx = TRUE
      }
      # Counted exactly near either threshold. The estimate was within 6% in
      # tests, so one below half of compress_nmax (a limit on the rows
      # fetched) is safe, and one above twice the limit only rules out
      # "compress" whatever the ratio. Within 10% of compress_ratio the
      # estimate could flip the decision, so that band is counted exactly too
      within_nmax = n_groups_total <= 2 * compress_nmax
      near_nmax = within_nmax && n_groups_total >= compress_nmax / 2
      near_ratio = within_nmax &&
        abs(n_groups_total / max(total_n, 1) - compress_ratio) <= 0.1 * compress_ratio
      if (near_nmax || near_ratio) {
        n_groups_total = tryCatch(count_distinct_tuples(key_cols), error = function(e) NA_integer_)
      }
    } else {
      # Exactly: rows and distinct tuples from one grouped scan
      res = tryCatch(db_query(conn, glue(
        "SELECT {dialect_count(conn, alias = 'g')}, SUM(cnt) AS n ",
        "FROM (SELECT {dialect_count(conn, alias = 'cnt')} {from_statement} GROUP BY {cols_expr}) t"
      )), error = function(e) NULL)
      if (is.null(res)) {
        total_n = db_query(conn, glue(
          "SELECT {dialect_count(conn, alias = 'n')} FROM (SELECT * {from_statement}) t"
        ))[["n"]]
        n_groups_total = NA_integer_
      } else {
        # (SUM is DECIMAL on some backends, and NULL over no rows)
        n_groups_total = as.numeric(res[["g"]])
        total_n = as.numeric(res[["n"]])
        if (is.na(total_n)) total_n = 0
      }
    }
    if (verbose && length(fe) && !fe_approx) {
      n_groups_fe = tryCatch(count_distinct_tuples(fe), error = function(e) {
        NA_integer_
      })
    }

    if (verbose) {
      data_msg = paste0(
        "        - ", 
        "data has ",
        format(total_n, big.mark = ","), " rows"
      )
      if (length(fe) && !is.na(n_groups_fe)) {
        data_msg = paste0(
          data_msg,
          " with ",
          length(fe), " FE ",
          "(", if (fe_approx) "~", format(n_groups_fe, big.mark = ","), " unique groups)"
        )
      } else if (length(fe) == 0) {
        data_msg = paste0(data_msg, " with 0 FE")
      }
      message(data_msg)
    }

    comp_rat = n_groups_total / max(total_n, 1)
    attr(comp_rat, "comp_size") = n_groups_total

    return(comp_rat)
  }

  chosen_strategy = strategy
  est_cr = NA_real_

  # Auto logic
  if (strategy == "auto") {
    if (verbose) {
      message(sprintf("[%s] Auto strategy:", tag))
    }
    # (without FE, continuous regressors mean "moments" whatever the
    # compression, so it isn't estimated)
    est_cr = if (length(fe) == 0 && any_continuous) {
      NA_real_
    } else {
      tryCatch(estimate_compression(), error = function(e) {
        NA_real_
      })
    }
    comp_size = attr(est_cr, "comp_size")
    fail_compress_ratio = !is.na(est_cr) && est_cr > compress_ratio
    fail_compress_nmax = !is.na(est_cr) && comp_size > compress_nmax

    if (verbose && !is.na(est_cr)) {
      compress_ratio_msg_sign = if (fail_compress_ratio) " exceeds " else " satisfies "
      message(paste0(
        "        - ",
        "compression ratio (", sprintf("%.2f", est_cr), ")",
        compress_ratio_msg_sign,
        "threshold (", compress_ratio, ")"
      ))
      # only print compress nmax message if it fails (edge case)
      if (fail_compress_nmax) {
        compress_nmax_msg_sign = if (fail_compress_nmax) " exceeds " else " satisfies "
        message(paste0(
          "        - ",
          "compressed data size (", prettyNum(comp_size, big.mark = ","), " rows)",
          compress_nmax_msg_sign,
          "threshold (", prettyNum(compress_nmax, big.mark = ","), " rows)"
        ))
      }
    }

    if (length(fe) == 0) {
      if (verbose) {
        if (any_continuous) {
          message("        - continuous variables detected")
        }
      }
      if (any_continuous || (fail_compress_ratio || fail_compress_nmax)) {
        chosen_strategy = "moments"
      } else {
        chosen_strategy = "compress"
      }
    } else if (length(fe) >= 1) {
      if (fail_compress_ratio || fail_compress_nmax) {
        chosen_strategy = "demean"
        if (length(fe) == 2) {
          # (weighted panels are never demeaned analytically: no need to check)
          is_balanced = if (is.null(weights)) dbreg_is_balanced_panel(inputs) else NA
          if (verbose) {
            if (!is.null(weights)) {
              message("        - weighted panel (direct FE solver, else alternating projections)")
            } else if (isTRUE(is_balanced)) {
              message("        - panel is balanced")
            } else {
              message("        - panel is unbalanced (direct FE solver, else alternating projections)")
            }
          }
        } else if (length(fe) > 2 && verbose) {
          message("        - more than 2 FEs (direct FE solver, else alternating projections)")
        }
      } else {
        chosen_strategy = "compress"
      }
    }
    if (verbose) {
      message("        - decision: ", chosen_strategy)
    }
    } else {
    chosen_strategy = strategy
    if (verbose) {
      message(sprintf("[%s] Using strategy: ", tag), chosen_strategy)
    }
  }

  # Guard unsupported combos
  if (chosen_strategy == "moments" && length(fe) > 0) {
    warning(
      "[dbreg] FE present; moments (no-FE) not applicable. Using compress."
    )
    chosen_strategy = "compress"
  }
  if (chosen_strategy == "demean" && length(fe) == 0) {
    warning("[dbreg] demean requires at least 1 FE. Using moments.")
    chosen_strategy = "moments"
  }

  inputs[["compression_ratio_est"]] = est_cr
  if (exists("is_balanced", inherits = FALSE)) {
    inputs[["is_balanced"]] = is_balanced
  }

  chosen_strategy
}

#' Finalize dbreg result object
#' @keywords internal
finalize_dbreg_result = function(result, inputs, chosen_strategy, class = "dbreg") {
  if (inputs[["sql_only"]]) {
    cat(result)
    return(invisible(result))
  }
  result = restore_result_names(result, inputs)
  if (inputs[["data_only"]]) {
    return(result)
  }
  result[["strategy"]] = chosen_strategy
  if (!is.null(inputs[["offset"]])) {
    result[["offset"]] = restore_names(inputs[["offset_col"]], inputs[["name_map"]])
    result[["offset_fun"]] = inputs[["offset_fun"]]
  }
  # i() columns (display names), for predict()
  result[["i_columns"]] = inputs[["i_columns"]]
  class(result) = c(class, class(result))
  result
}
