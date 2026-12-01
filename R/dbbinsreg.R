#' Run a binscatter regression on a database backend and plot the result
#'
#' @md
#' @description Performs binned regression entirely in SQL, returning plot-ready data with
#' estimated bin means or piecewise polynomial fits. The API is designed to be compatible
#' with the \pkg{binsreg} package by Cattaneo, Crump, Farrell, and Feng (2024).
#' Supports unconditional and conditional models (with controls and/or fixed effects).
#'
#' @param fml A \code{\link[stats]{formula}} representing the binscatter relation.
#'   The first variable on the RHS is the running variable; additional variables
#'   are controls. Fixed effects go after `|`. Examples:
#'   - `y ~ x`: simple binscatter
#'   - `y ~ x + w1 + w2`: binscatter with controls
#'   - `y ~ x | fe`: binscatter with fixed effects
#'   - `y ~ x + w1 + w2 | fe`: binscatter with controls and fixed effects
#' @inheritParams dbreg
#' @param points A vector `c(p, s)` specifying the polynomial degree \eqn{p} and
#'   smoothness \eqn{s} for the points (point estimates at bin means). Default is
#'   `c(0, 0)` for canonical binscatter (bin means). Set to `NULL` or `FALSE` to
#'   suppress points. The smoothness `s` must satisfy `s <= p`.
#' @param dots Alias for `points` for \code{\link[binsreg]{binsreg}} compatibility.
#'   If not `NULL`, overrides the `points` argument.
#' @param line A vector `c(p, s)` specifying the polynomial degree \eqn{p} and
#'   smoothness \eqn{s} for the line (evaluated on a grid within bins). Default
#'   is `NULL` (no line). Set to `TRUE` for `c(0, 0)` or a vector like `c(1, 1)`
#'   for piecewise linear with continuity constraints. The smoothness \eqn{s}
#'   must satisfy `s <= p`.
#' @param linegrid Number of evaluation points per bin for the line. Default is 20.
#' @param nbins Integer number of bins. Default is 20.
#' @param binspos Bin positioning method. One of either `"qs"` (quantile-spaced,
#'   equal-count bins, the default), `"es"` (evenly-spaced, equal-width bins),
#'   or a numeric vector of knot positions for manual specification.
#' @param randcut Numeric in the range `(0,1]`. Controls the random sampling
#'   fraction for bin boundary computation on large datasets. If `NULL` (the
#'   default), then sampling is automatic: `0.01` (1%) for datasets exceeding 1
#'   million rows and `1` (100%) otherwise. Note that sampling is only used for
#'   computing the bin boundaries, since this requires an expensive ranking
#'   operation. The subsequent, primary regression operations use all of the
#'   data (unless `sample_fit` is enabled).
#' @param sample_fit Logical or `NULL`. Controls whether the spline regression
#'   (`s > 0`) re-uses the same random sample (controlled by `randcut`) that is
#'   used for computing the bin boundaries. This trades off some precision for
#'   major speed gains on big datasets; see the `Smoothness Constraints` section
#'   below. If `NULL` (the default), sampling is enabled automatically when
#'   applicable, with a message. Explicitly set to `TRUE` to enable the same
#'   sampling behaviour, but without the message. Alternatively, set to `FALSE`
#'   to use the full dataset. Ignored when `s = 0`, since that estimation
#'   already runs on in-database aggregates.
#' @param plot Logical. If `TRUE` (the default), then a plot is automatically
#'   produced alongside the return `dbbinsreg` data object; see
#'   \code{\link{plot.dbbinsreg}}.
#' @param ci Logical. Calculate standard errors and confidence intervals for points?
#'   Default is `TRUE`.
#' @param cb Logical. Calculate simultaneous confidence bands using simulation?
#'   Default is `FALSE`.
#' @param vcov Character string or formula for standard errors. Options are
#'   `"HC1"` (default, heteroskedasticity-robust, matches
#'   \code{\link[binsreg]{binsreg}}), `"iid"`, or a one-sided formula for
#'    clustered standard errors (e.g., `~cluster_var`).
#' @param level Numeric in the range `[0,1]`, giving the confidence level for
#' the confidence levels and/or bands. Default is `0.95`.
#' @param nsims Number of simulation draws for confidence band computation.
#'   Default is 500. Only used when `cb = TRUE`.
#' @param strategy Acceleration strategy passed to \code{\link{dbreg}} for
#'   unconstrained estimation (`s = 0`). Without fixed effects, the default
#'   `"auto"` lets `dbreg()` choose `"compress"` when the binned data compress
#'   well (e.g. bin means, or a discrete `x`) and `"moments"` otherwise (e.g. a
#'   continuous `x` with `p > 0`, or continuous controls). With fixed effects,
#'   `"auto"` uses `"compress"`. Set `"compress"` to always compress. Ignored
#'   when smoothness `s > 0`.
#' @param plot Logical. If `TRUE` (default), a plot is produced as a side effect.
#'   Set to `FALSE` to suppress plotting.
#' @param ... Additional arguments passed to \code{\link{plot.dbbinsreg}}, which
#'   may in turn be passed to \code{\link[tinyplot]{tinyplot}}.
#'
#' @return A list of class "dbbinsreg" containing:
#' \describe{
#'   \item{points}{Data frame of the point estimates (one row per bin): `x`
#'     (bin mean), `bin`, and `fit` (fitted value). If `ci=TRUE` in the original
#'     call, then also includes the columns: `se`, `lwr`, and `upr`. Similarly,
#'     if `cb=TRUE`, then includes the columns: `cb_lwr` and `cb_upr`.}
#'   \item{line}{Data frame of the line estimates (multiple rows per bin): `x`,
#'     `bin`, `fit`. Only present if `line` is specified.}
#'   \item{bins}{Data frame with bin boundaries: `id` (bin number), `left`
#'     (left endpoint), `right` (right endpoint).}
#'   \item{model}{The fitted `dbreg` model object (for points).}
#'   \item{opt}{List of options used: `points`, `line`, `nbins`, `binspos`, etc.}
#' }
#' If `plot = TRUE` (the default), a binscatter plot is also produced as a
#' side effect. See \code{\link{plot.dbbinsreg}} for plot customization.
#' 
#' @section Comparison with binsreg:
#' 
#' The \code{dbbinsreg} function is deeply inspired by the \pkg{binsreg}
#' package (Cattaneo et al., 2024). The main difference is that
#' \code{dbbinsreg} performs most of its computation on a database backend,
#' employing various acceleration strategies, which makes it particularly suitable
#' for large datasets (which may not fit in memory). At the same time, the
#' database backend introduces its own set of tradeoffs. We cover the most
#' important points of similarity and difference below.
#' 
#' ## Core API and bin selection 
#'
#' We aim to mimic the \code{\link[binsreg]{binsreg}} API as much as possible.
#' Key parameter mappings include:
#' \itemize{
#'   \item `points` (alias `dots`): Point estimates at bin means
#'   \itemize{
#'     \item `c(0,0)`: Canonical binscatter (bin means)
#'     \item `c(p,0)`: Piecewise polynomial of degree \eqn{p}, no smoothness
#'     \item `c(p,s)`: Piecewise polynomial with \eqn{s} smoothness constraints
#'   }
#'   \item `line`: Same as `points` but evaluated on a finer grid for smooth visualization
#'   \item `binspos`: Bin positioning
#'   \itemize{
#'     \item `"qs"`: Quantile-spaced (equal count)
#'     \item `"es"`: Evenly-spaced (equal width)
#'   }
#' }
#'
#' **Important:** Unlike \code{\link[binsreg]{binsreg}}, \code{dbbinsreg} does
#' not automatically select the IMSE-optimal number of bins. Rather, users must
#' specify \code{nbins} manually (with a default of value of 20). For guidance
#' on bin selection, see \code{\link[binsreg]{binsregselect}} or Cattaneo et al.
#' (2024).
#'
#' ## Smoothness constraints
#'
#' When `s > 0`, the function fits a regression spline using a truncated power
#' basis. For degree \eqn{p} and smoothness \eqn{s}, the basis includes global
#' polynomial terms (\eqn{x, x^2, \ldots, x^p}) plus truncated power terms
#' \eqn{(x - \kappa_j)_+^r} at each interior knot \eqn{\kappa_j} for
#' \eqn{r = s, \ldots, p}. This enforces \eqn{C^{s-1}} continuity (continuous
#' derivatives up to order \eqn{s-1}) at bin boundaries. For example, `c(1,1)`
#' gives a piecewise linear fit that is continuous; `c(2,2)` gives a piecewise
#' quadratic with continuous first derivatives.
#'
#' **Important:** Unlike `s = 0` (which estimates from in-database aggregates),
#' `s > 0` requires row-level spline basis construction and can
#' be very slow on large datasets. As a result, \code{dbbinsreg} re-uses the
#' random sample (used to compute the bin boundaries) for estimating the spline
#' fits in these cases, ensuring much faster computation at the cost of reduced
#' precision. Users can override this behaviour by passing the
#' `sample_fit = FALSE` argument to rather estimate the spline regressions on
#' the full dataset.
#'
#' ## Confidence intervals vs confidence bands
#'
#' When `ci = TRUE` (default), pointwise confidence intervals (CIs) are computed
#' at each bin mean using standard asymptotic theory. When `cb = TRUE`,
#' simultaneous confidence bands (CBs) are computed using a simulation-based
#' sup-\eqn{t} procedure:
#' \enumerate{
#'   \item Draw `nsims` samples from the asymptotic distribution of the estimator
#'   \item Compute the supremum of the \eqn{t}-statistics across all bins for each draw
#'   \item Use the (\eqn{1-\alpha}) quantile of these suprema as the critical value
#' }
#'
#' The confidence band is wider than pointwise CIs and provides simultaneous
#' coverage: with (\eqn{1-\alpha}) probability, the entire true function lies
#' within the band. This is useful for making statements about the overall shape
#' of the relationship rather than individual point estimates.
#'
#' There are two important caveats, regarding \code{dbbinsreg}'s CB support:
#' - Unlike \code{\link[binsreg]{binsreg}}, which evaluates CB on a fine
#' grid within each bin, `dbbinsreg` computes CB only at bin means (same points
#' as CI). This is much simpler for our backend SQL implementation and should be
#' sufficient for most applications.
#' - CBs are currently only supported for unconstrained estimation (smoothness
#' `s = 0`). When `cb = TRUE` with `s > 0`, a warning is issued and CB is skipped.
#'
#' ## Note on quantile bin boundaries
#'
#' When using quantile-spaced bins (`binspos = "qs"`), `dbbinsreg` first finds
#' the quantile break values of the running variable and then assigns each row
#' to a bin by value, following the convention of
#' \code{\link[binsreg]{binsreg}}: the first bin is `[b0, b1]` and later bins are
#' `(b_{i-1}, b_i]`. For datasets up to 1 million rows (or `randcut = 1`), the
#' breaks are exact and use the same definition as \code{\link[stats]{quantile}}
#' with `type = 2`, so results match \code{\link[binsreg]{binsreg}}. For larger
#' datasets, the breaks are computed on a random sample (see `randcut`).
#'
#' Because bins are defined by value, tied values of `x` always share a bin,
#' and results don't depend on the backend or on row order. The flip side is
#' that heavy ties can make several quantile breaks equal. Repeated breaks are
#' dropped, so you can get fewer bins than `nbins` (a message says so). For
#' example, if 70% of the values are zero, then zero gets its own bin. For a
#' discrete `x`, consider passing the values as `binspos`.
#'
#' @references
#' Cattaneo, M. D., R. K. Crump, M. H. Farrell, and Y. Feng (2024).
#' On Binscatter. \emph{American Economic Review}, 114(5): 1488-1514.
#'
#' @seealso \code{\link{plot.dbbinsreg}} for plot customization,
#'   \code{\link{dbreg}} for the underlying regression engine,
#'   \code{\link[binsreg]{binsreg}} for the original implementation.
#' @importFrom stats quantile
#' @examples
#' #
#' ## In-memory data ----
#' 
#' # Like `dbreg`, we can pass in-memory R data frames to an ephemeral DuckDB
#' # connection via the `data` argument. 
#' 
#' # Canonical binscatter: bin means (default)
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10)
#' 
#' # You can pass additional plotting arguments via ... to (tiny)plot.dbbinsreg
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10,
#'           main = "A simple binscatter example", theme = "clean")
#' 
#' # Alternatively, save the object and plot later
#' bs = dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10, plot = FALSE)
#' plot(bs, main = "Same example, different theme", theme = "classic")
#' 
#' # Piecewise linear (p = 1), no smoothness (s = 0)
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10, points = c(1, 0))
#' 
#' # Piecewise linear (p = 1) with continuity (s = 1)
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10, points = c(1, 1))
#' 
#' # With line overlay for smooth visualization
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10, points = c(1, 1), line = TRUE)
#' 
#' # Different line smoothness to points
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10, points = c(0, 0), line = c(1, 1))
#' 
#' # With uniform confidence bands (much greater uncertainty)
#' set.seed(99)
#' dbbinsreg(weight ~ Time, data = ChickWeight, nbins = 10, cb = TRUE)
#' 
#' # Accounting for Diet "fixed effects" helps to resolve the situation
#' # (We'll also add a line and change the theme for a nicer plot)
#' dbbinsreg(weight ~ Time | Diet, data = ChickWeight, nbins = 10, cb = TRUE,
#'           line = c(1, 1), theme = "clean")
#' 
#' #
#' ## DBI connection ----
#' 
#' library(DBI)
#' con = dbConnect(duckdb::duckdb())
#' dbWriteTable(con, "cw", as.data.frame(ChickWeight))
#' 
#' dbbinsreg(weight ~ Time | Diet, conn = con, table = "cw", nbins = 10,
#'           theme = "clean")
#' # etc.
#' 
#' # See ?dbreg for more connection examples
#' 
#' # Clean up
#' dbDisconnect(con)
#' 
#' @export
dbbinsreg = function(
  fml,
  conn = NULL,
  table = NULL,
  data = NULL,
  path = NULL,
  points = c(0, 0),
  line = NULL,
  linegrid = 20,
  nbins = 20,
  binspos = "qs",
  randcut = NULL,
  sample_fit = NULL,
  ci = TRUE,
  cb = FALSE,
  vcov = NULL,
  level = 0.95,
  nsims = 500,
  strategy = c("auto", "compress"),
  plot = TRUE,
  verbose = getOption("dbreg.verbose", FALSE),
  dots = NULL,
  ...
) {
  
  # Handle dots as alias for points (binsreg compatibility)
  if (!is.null(dots)) {
    points = dots
  }

  # dots = list(...) ## unused at present (passed directly to plot.dbbinsreg)
  
  # Validate strategy
  strategy = match.arg(strategy)
  # "auto" is resolved per model in execute_unconstrained_binsreg(). The
  # constrained (s > 0) path ignores the strategy.
  
  # -------------------------------------------------------------------------
  # Process binsreg-style arguments: points, line, binspos
  # -------------------------------------------------------------------------
  
  # Parse points argument: c(p, s) or TRUE/FALSE/NULL
  points_p = 0L
  points_s = 0L
  points_on = TRUE
  
  if (is.null(points) || identical(points, FALSE)) {
    points_on = FALSE
  } else if (identical(points, TRUE)) {
    points_p = 0L
    points_s = 0L
  } else if (is.numeric(points) && length(points) == 2) {
    points_p = as.integer(points[1])
    points_s = as.integer(points[2])
    if (points_s > points_p) {
      stop("points: smoothness s must be <= degree p (got points = c(", points_p, ", ", points_s, "))")
    }
    # Note: p > 2 is now supported via truncated power spline basis
  } else {
    stop("points must be NULL, FALSE, TRUE, or a vector c(p, s) with p = degree, s = smoothness")
  }
  
  # Parse line argument: c(p, s) or TRUE/FALSE/NULL
  line_p = NULL
  line_s = NULL
  line_on = FALSE
  
  if (!is.null(line) && !identical(line, FALSE)) {
    line_on = TRUE
    if (identical(line, TRUE)) {
      # Default to same as points if TRUE
      line_p = points_p
      line_s = points_s
    } else if (is.numeric(line) && length(line) == 2) {
      line_p = as.integer(line[1])
      line_s = as.integer(line[2])
      if (line_s > line_p) {
        stop("line: smoothness s must be <= degree p (got line = c(", line_p, ", ", line_s, "))")
      }
      # Note: p > 2 is now supported via truncated power spline basis
    } else {
      stop("line must be NULL, FALSE, TRUE, or a vector c(p, s)")
    }
  }
  
  # Parse binspos argument: "qs", "es", or numeric vector
  if (is.character(binspos)) {
    if (!binspos %in% c("qs", "es")) {
      stop("binspos must be 'qs' (quantile-spaced), 'es' (evenly-spaced), or a numeric vector of knots")
    }
    partition_method = if (binspos == "qs") "quantile" else "equal"
    breaks = NULL
  } else if (is.numeric(binspos)) {
    # Manual knot positions
    partition_method = "manual"
    breaks = sort(binspos)
    nbins = length(breaks) - 1
    if (nbins < 1) {
      stop("binspos must have at least 2 values when specifying manual knots")
    }
  } else {
    stop("binspos must be 'qs', 'es', or a numeric vector of knot positions")
  }
  
  # Convert binsreg parameters to internal parameters
  # For now, we use the points parameters as the primary model
  degree = points_p

  smooth = points_s
  B = as.integer(nbins)
  
  # Validate linegrid
  if (!is.numeric(linegrid) || linegrid < 1) {
    stop("linegrid must be a positive integer")
  }
  linegrid = as.integer(linegrid)
  
  # Validate randcut (NULL is allowed for auto behavior)
  if (!is.null(randcut)) {
    if (!is.numeric(randcut) || length(randcut) != 1 || randcut <= 0 || randcut > 1) {
      stop("randcut must be NULL or a numeric value between 0 and 1")
    }
  }
  
  # Validate level (as decimal in [0,1], e.g., 0.95 for 95% CI)
  if (!is.numeric(level) || length(level) != 1 || level <= 0 || level >= 1) {
    stop("level must be a numeric value between 0 and 1 (e.g., 0.95 for 95% CI)")
  }
  # Convert to alpha for internal use
  alpha = 1 - level
  
  # Handle vcov / ci interaction
  # Default to HC1 (heteroskedasticity-robust) to match binsreg package
  if (isTRUE(ci) && is.null(vcov)) {
    vcov = "HC1"
  }
  
  # Parse vcov arguments using shared helper (dbbinsreg accepts more vcov types)
  vcov_parsed = parse_vcov_args(vcov, cluster = NULL, valid_types = c("iid", "hc1", "hc0", "hc2", "hc3"))
  cluster_var = vcov_parsed[["cluster_var"]]
  # Note: we keep vcov as-is for dbbinsreg (not normalized to vcov_type)
  
  # Parse formula using shared helper
  fml_parsed = parse_regression_formula(fml)
  fml = fml_parsed[["fml"]]
  y_name = fml_parsed[["yvar"]]
  fe = fml_parsed[["fe"]]
  
  # Check for interactions - dbbinsreg does not support them
  if (fml_parsed[["has_interactions"]]) {
    stop("dbbinsreg does not support interaction or i() terms (e.g., x * z, x:z or i(f)). ",
         "Please specify controls as separate additive terms (e.g., y ~ x + z).")
  }
  
  # For dbbinsreg: first RHS variable is the running variable, rest are controls
  rhs1_vars = fml_parsed[["xvars"]]
  x_name = rhs1_vars[1]
  controls = if (length(rhs1_vars) > 1) rhs1_vars[-1] else NULL
  
  # Validate derived parameters
  if (!is.numeric(B) || B < 1) {
    stop("nbins must be a positive integer")
  }
  
  # Set up database connection and data source using shared helper
  db_setup = setup_db_connection(conn, table, data, path, caller = "dbbinsreg")
  conn = db_setup[["conn"]]
  conn_managed = db_setup[["own_conn"]]
  table_name = db_setup[["table_name"]]
  registered_table = db_setup[["registered_table"]]
  is_duckdb = db_setup[["is_duckdb"]]

  # Give model variables SQL-safe names (see safe_source()); mapped back at the end
  src = safe_source(conn, paste("FROM", table_name), c(y_name, x_name, controls, fe, cluster_var))
  table_name = src[["table"]]
  name_map = src[["map"]]
  to_safe = src[["to_safe"]]
  y_name = to_safe(y_name)
  x_name = to_safe(x_name)
  controls = to_safe(controls)
  fe = to_safe(fe)
  cluster_var = to_safe(cluster_var)
  
  # Detect backend for SQL compatibility
  backend = detect_backend(conn)
  
  # Cleanup function for connection
  cleanup = function() {
    if (conn_managed && dbIsValid(conn)) {
      dbDisconnect(conn, shutdown = TRUE)
    }
  }
  on.exit(cleanup(), add = TRUE)
  
  # Cleanup registered table
  cleanup_registered = function() {
    if (!is.null(registered_table) && dbIsValid(conn)) {
      try(duckdb_unregister(conn, registered_table), silent = TRUE)
    }
  }
  on.exit(cleanup_registered(), add = TRUE)
  
  # Construct formula for display
  formula_str = if (!is.null(controls) && !is.null(fe)) {
    sprintf("%s ~ %s | %s | %s", y_name, x_name, paste(controls, collapse = " + "), paste(fe, collapse = " + "))
  } else if (!is.null(controls)) {
    sprintf("%s ~ %s | %s", y_name, x_name, paste(controls, collapse = " + "))
  } else if (!is.null(fe)) {
    sprintf("%s ~ %s | %s", y_name, x_name, paste(fe, collapse = " + "))
  } else {
    sprintf("%s ~ %s", y_name, x_name)
  }
  
  # Rows with a missing cluster are dropped when fitting clustered SEs, so they
  # must not count towards bins either
  cluster_filter = if (isTRUE(ci)) cluster_var else NULL
  # NaN is missing too, as in dbreg(), on the backends where it is a value
  # rather than a NULL (see sql_not_nan())
  nan_filter = sql_not_nan(conn, paste("FROM", table_name), c(y_name, x_name, controls, fe, cluster_filter))
  
  # -------------------------------------------------------------------------
  # BIN BREAKS: always value-based, computed once
  # -------------------------------------------------------------------------
  # Bins are defined by break values on x (binsreg's convention: bin 1 is
  # [b0, b1], bin i is (b_{i-1}, b_i]), so tied x values always share a bin and
  # every backend gives the same assignment. Quantile breaks are exact
  # (binsreg's quantile type 2) unless the data are large, in which case they
  # come from a random sample.
  # Auto behavior (randcut = NULL):
  #   - If >1M rows: compute breaks from a 1% sample
  #   - Otherwise: use all data
  # If user provides explicit randcut, use that regardless of row count.
  
  sampled_table_name = NULL
  n_rows_orig = NULL  # Track original dataset size
  if (partition_method != "manual") {
    # Rows that will be used: complete cases on every model variable
    where_sql = binsreg_where_sql(x_name, y_name, controls, fe, cluster_filter, nan_filter)
    count_expr = dialect_count(backend)
    # Break values live in double precision, in R and in every SQL comparison.
    # Comparing an exact-decimal (NUMERIC) column to a double literal can
    # otherwise exclude the extreme rows.
    x_dbl = dialect_cast_double(conn, x_name)
    count_sql = glue("
      SELECT {count_expr} AS n, COUNT(DISTINCT {x_name}) AS n_unique,
             MIN({x_dbl}) AS x_min, MAX({x_dbl}) AS x_max
      FROM {table_name}
      WHERE {where_sql}
    ")
    counts = db_query(conn, count_sql)
    n_rows = as.numeric(counts[["n"]])
    if (n_rows == 0) {
      stop("No complete observations to bin.", call. = FALSE)
    }
    n_rows_orig = n_rows  # Store original size
    n_unique_x = as.numeric(counts[["n_unique"]])
    x_min = as.numeric(counts[["x_min"]])
    x_max = as.numeric(counts[["x_max"]])
    if (!is.finite(x_min) || !is.finite(x_max)) {
      stop("`", x_name, "` contains non-finite values (NaN or Inf). ",
           "Please remove or recode them before binning.", call. = FALSE)
    }
    
    # Warn if nbins exceeds unique x values
    if (B > n_unique_x) {
      warning(sprintf(
        "nbins (%d) exceeds unique values of x (%d). Results may be misleading. Consider setting nbins = %d.",
        B, n_unique_x, n_unique_x
      ), call. = FALSE)
    }
    
    # Determine effective randcut
    if (is.null(randcut)) {
      # Auto: 1% if >1M rows, 100% otherwise
      effective_randcut = if (n_rows > 1e6) 0.01 else 1
    } else {
      # User override
      effective_randcut = randcut
    }
    
    sample_size = max(10000, ceiling(n_rows * effective_randcut))  # at least 10k rows
    sampled = effective_randcut < 1 && sample_size < n_rows
    
    # What the sample is used for: x values for quantile breaks, and/or a
    # table of sampled rows for the spline fit. Evenly spaced breaks only need
    # the full-data min and max, so they need no x sample.
    need_x_sample = partition_method == "quantile"
    
    # Sample if fraction < 1
    if (sampled) {
      if (verbose && need_x_sample) {
        message(sprintf("Dataset has %.1fM rows, computing breaks from %.0f%% sample...", 
                       n_rows / 1e6, effective_randcut * 100))
      }
      
      # Auto-enable sample_fit when NULL and s > 0
      if (is.null(sample_fit) && smooth > 0) {
        sample_fit = TRUE
        message(
          "Note: Using sampled data for spline regression (s > 0).",
          "\n  Silence this message by explicitly setting `sample_fit = TRUE`.",
          "\n  Or, use the full dataset by setting `sample_fit = FALSE`.")
      }
      
      # If sample_fit and smooth > 0, sample all columns into temp table
      # Otherwise just sample x for break computation
      if (isTRUE(sample_fit) && smooth > 0) {
        # Create temp table with sampled data (all columns needed for regression)
        sample_table_base = sprintf("__dbbinsreg_%s_sample", 
                                    gsub("[^0-9]", "", format(Sys.time(), "%Y%m%d_%H%M%S_%OS3")))
        sample_table = dialect_temp_name(backend, sample_table_base)
        
        # Pass to sample helper query generator (to handle different SQL dialects)
        sample_sql = dialect_sample(backend, "*", table_name, where_sql, sample_size, n_rows = n_rows)
        dialect_create_temp_table(backend, conn, sample_table, sample_sql)
        
        # Get x values from sample table for break computation
        if (need_x_sample) {
          x_sample = db_query(conn, glue("SELECT {x_dbl} AS {x_name} FROM {sample_table}"))[[x_name]]
        }
        
        # Store sample table name to use instead of full table
        sampled_table_name = sample_table
        
        if (verbose) {
          message(sprintf("Created sample table with up to %d rows for regression fitting.", sample_size))
        }
      } else if (need_x_sample) {
        # Just sample x values for break computation
        sample_sql = dialect_sample(backend, x_dbl, table_name, where_sql, sample_size, n_rows = n_rows)
        x_sample = db_query(conn, sample_sql)[[1]]
      }
      if (need_x_sample) x_sample = as.numeric(x_sample)
    }
    
    # Compute breaks based on partition method
    if (partition_method == "quantile") {
      probs = seq(0, 1, 1 / B)  # as binsreg does
      breaks = if (sampled) {
        # Sample quantiles, anchored at the true min and max so no rows are
        # lost. Each interior break is moved down to the nearest sampled value
        # (same bin assignment), so every interval holds at least one row.
        q = quantile(x_sample, probs = probs, na.rm = TRUE, names = FALSE, type = 2)
        sv = sort(unique(x_sample))
        c(x_min, sv[findInterval(q[-c(1, B + 1)], sv)], x_max)
      } else {
        query_quantile_breaks(conn, table_name, x_name, where_sql, n_rows, B,
                              x_min, x_max, backend)
      }
    } else {
      # Equal-width breaks over the full range
      breaks = seq(x_min, x_max, length.out = B + 1)
    }
    
    # Tied x values give repeated breaks; drop them (binsreg does the same)
    breaks_unique = dedupe_breaks(breaks)
    if (length(breaks_unique) < length(breaks)) {
      message(sprintf(
        "Ties in `x` reduced the number of bins from %d to %d.",
        B, length(breaks_unique) - 1L
      ))
    }
    breaks = breaks_unique
    B = length(breaks) - 1L
    
    if (verbose) {
      message(sprintf("Computed %d bins from %s.", B,
                      if (sampled) "sampled breaks" else "exact breaks"))
    }
  }
  
  # Cleanup sample table if created
  if (!is.null(sampled_table_name)) {
    on.exit(try(dbRemoveTable(conn, sampled_table_name, fail_if_missing = FALSE), silent = TRUE), add = TRUE)
  }
  
  # Bundle inputs (environment for reference semantics, consistent with dbreg)
  inputs = new.env(parent = emptyenv())
  env2env(
    environment(),
    inputs,
    c(
      "conn", "table_name", "sampled_table_name", "y_name", "x_name", "degree",
      "smooth", "controls", "fe", "cluster_var", "partition_method", "breaks",
      "ci", "cb", "nsims", "vcov", "alpha", "strategy", "sample_fit", "cluster_filter", "nan_filter",
      "n_rows_orig", "verbose", "linegrid", "points_on", "line_on", "binspos",
      "plot"
    )
  )
  inputs[["B"]] = as.integer(B)
  inputs[["formula"]] = as.formula(formula_str)
  # binsreg-style (p, s) specs
  inputs[["points"]] = if (points_on) c(points_p, points_s) else NULL
  inputs[["line"]] = if (line_on) c(line_p, line_s) else NULL

  # -------------------------------------------------------------------------
  # DISPATCH: Execute estimation based on points/line parameters
  # -------------------------------------------------------------------------
  # Following binsreg logic:
  # - If points and line have same (p,s): fit one model, use for both
  # - If different: fit separate models
  # - smooth > 0 uses constrained splines, smooth == 0 uses unconstrained piecewise
  
  # Determine if we need separate models
  need_separate_models = line_on && points_on && 
    (points_p != line_p || points_s != line_s)
  
  if (need_separate_models) {
    # Fit separate models for points and line
    result = execute_separate_binsreg(inputs)
  } else {
    # Single model for both points and line
    # Use unconstrained path for s=0 (bin dummies, can use compress strategy)
    # Use constrained path for s>0 (spline basis, requires row-level data)
    if (smooth == 0) {
      result = execute_unconstrained_binsreg(inputs)
    } else {
      result = execute_constrained_binsreg(inputs)
    }
  }
  
  # Map internal (safe) names back to display names
  if (length(name_map)) {
    result[["opt"]][["x_var"]] = restore_names(result[["opt"]][["x_var"]], name_map)
    result[["opt"]][["y_var"]] = restore_names(result[["opt"]][["y_var"]], name_map)
    result[["opt"]][["formula"]] = rename_expr_vars(result[["opt"]][["formula"]], name_map)
    # A single fit, or separate points/line fits
    restore_fit = function(fit) restore_result_names(fit, list(name_map = name_map, source_map = name_map))
    model = result[["model"]]
    if (!is.null(model[["coeftable"]])) {
      result[["model"]] = restore_fit(model)
    } else if (is.list(model)) {
      result[["model"]] = lapply(model, function(m) if (is.list(m)) restore_fit(m) else m)
    }
  }

  # Plot if requested
  if (isTRUE(inputs[["plot"]])) {
    plot(result, ...)
  }
  
  return(result)
}

#' Execute separate binsreg models for points and line
#' 
#' When points and line have different (p,s) parameters, we need to fit two separate
#' models following binsreg's approach. This function:
#' 1. Fits a model with points parameters (points.p, points.s) for data.dots
#' 2. Fits a model with line parameters (line.p, line.s) for data.line
#' 3. Combines results into single dbbinsreg output
#' 
#' @keywords internal
execute_separate_binsreg = function(inputs) {
  
  if (inputs[["verbose"]]) {
    cat("[dbbinsreg] Fitting separate models for points and line (different parameters)\n")
    cat(sprintf("        points = c(%d, %d), line = c(%d, %d)\n",
                inputs[["points"]][1], inputs[["points"]][2], inputs[["line"]][1], inputs[["line"]][2]))
  }
  
  # Save original parameters
  original_points = inputs[["points"]]
  original_line = inputs[["line"]]
  
  # -------------------------------------------------------------------------
  # Step 1: Fit model for POINTS using points parameters
  # -------------------------------------------------------------------------
  points_inputs = inputs
  points_inputs[["degree"]] = original_points[1]
  points_inputs[["smooth"]] = original_points[2]
  points_inputs[["line_on"]] = FALSE  # Only compute points
  points_inputs[["points_on"]] = TRUE
  
  if (points_inputs[["smooth"]] == 0) {
    points_result = execute_unconstrained_binsreg(points_inputs)
  } else {
    points_result = execute_constrained_binsreg(points_inputs)
  }
  
  # -------------------------------------------------------------------------
  # Step 2: Fit model for LINE using line parameters
  # -------------------------------------------------------------------------
  line_inputs = inputs
  line_inputs[["degree"]] = original_line[1]
  line_inputs[["smooth"]] = original_line[2]
  line_inputs[["line_on"]] = TRUE  # Only compute line
  line_inputs[["points_on"]] = FALSE
  line_inputs[["ci"]] = FALSE  # CIs only for points
  line_inputs[["cb"]] = FALSE  # CBs only for points
  
  if (line_inputs[["smooth"]] == 0) {
    line_result = execute_unconstrained_binsreg(line_inputs)
  } else {
    line_result = execute_constrained_binsreg(line_inputs)
  }
  
  # -------------------------------------------------------------------------
  # Step 3: Combine results
  # -------------------------------------------------------------------------
  result = list(
    points = points_result[["points"]],
    line = line_result[["line"]],
    bins = points_result[["bins"]],
    model = list(
      points = points_result[["model"]],
      line = line_result[["model"]]
    ),
    opt = list(
      points = original_points,
      line = original_line,
      nbins = points_result[["opt"]][["nbins"]],
      binspos = inputs[["binspos"]],
      N = points_result[["opt"]][["N"]],
      N_orig = inputs[["n_rows_orig"]],
      x_var = inputs[["x_name"]],
      y_var = inputs[["y_name"]],
      formula = inputs[["formula"]],
      level = points_result[["opt"]][["level"]],
      ci = inputs[["ci"]],
      vcov = inputs[["vcov"]]
    )
  )
  
  # Add knots if available
  if (!is.null(points_result[["knots"]])) {
    result[["knots"]] = list(points = points_result[["knots"]])
  }
  if (!is.null(line_result[["knots"]])) {
    if (is.null(result[["knots"]])) result[["knots"]] = list()
    result[["knots"]][["line"]] = line_result[["knots"]]
  }
  
  class(result) = "dbbinsreg"
  return(result)
}


#
## SQL Infrastructure Helpers ----
#

#' Complete-case filter shared by every dbbinsreg query
#'
#' Rows used for counting, sampling, bin breaks, bin assignment and fitting
#' must be the same, so they all use this filter. `cluster` is the clustering
#' variable when clustered SEs will be computed, since `dbreg()` drops rows where
#' it is missing. `nan_filter` holds the [sql_not_nan()] clauses of the same
#' variables.
#' @keywords internal
binsreg_where_sql = function(x_name, y_name, controls = NULL, fe = NULL, cluster = NULL, nan_filter = NULL) {
  vars = unique(c(y_name, x_name, controls, fe, cluster))
  paste(c(sprintf("%s IS NOT NULL", vars), nan_filter), collapse = " AND ")
}


#' Format numbers as SQL literals that round-trip exactly
#' @keywords internal
sql_num = function(v) sprintf("%.17g", v)


#' SQL expression that assigns x to bins defined by `breaks`
#'
#' Quantile breaks use binsreg's convention: bin 1 is `[b0, b1]` and bin i is
#' `(b_{i-1}, b_i]`, so tied values equal to a break stay with the lower bin. A
#' repeated first break (`b0 == b1`, from heavily tied x) gives a bin holding
#' only `x == b0`. Evenly spaced and user-supplied breaks (`binspos = "es"` or
#' `c(...)`) keep dbbinsreg's long-standing left-closed convention instead:
#' bin i is `[b_{i-1}, b_i)` and the last bin is closed on both ends. Rows
#' outside `[b0, b_B]` must be removed with [sql_bin_range()].
#' @keywords internal
sql_bin_case = function(x_name, breaks, left_closed = FALSE) {
  B = length(breaks) - 1L
  if (B <= 1L) return("1")
  op = if (left_closed) "<" else "<="
  whens = sprintf("WHEN %s %s %s THEN %d", x_name, op, sql_num(breaks[2:B]), seq_len(B - 1L))
  sprintf("CASE %s ELSE %d END", paste(whens, collapse = " "), B)
}


#' SQL filter that keeps x within the outer breaks
#' @keywords internal
sql_bin_range = function(x_name, breaks) {
  sprintf("%s >= %s AND %s <= %s",
          x_name, sql_num(breaks[1]), x_name, sql_num(breaks[length(breaks)]))
}


#' Exact quantile breaks computed in the database
#'
#' Reproduces `quantile(x, seq(0, 1, 1/B), type = 2)`, the definition binsreg
#' uses, including how R decides whether `n * p` is a whole number (a floating
#' point comparison; this matters for round `n`, e.g. `n = 2000`). One query:
#' count rows per distinct x, take a running sum, and pick out the needed
#' order statistics with conditional `MIN()`s. Only one row comes back. Values
#' are grouped first, so tied x values never end up on both sides of a break.
#' x is cast to double in SQL, so the breaks compare exactly with the same cast
#' in the bin assignment (also for integer64 and exact-decimal columns).
#'
#' When `snap = TRUE` (the default), a break that type 2 would put halfway
#' between two distinct values is moved down to the lower one. Every row gets
#' the same bin, but every interior break is then an observed value, so no
#' interval is empty once repeated breaks are dropped.
#'
#' @param n Number of rows matching `where_sql` (from the count query).
#' @param x_min,x_max Minimum and maximum of x over the same rows.
#' @return Numeric vector of `B + 1` breaks (may contain repeats).
#' @keywords internal
query_quantile_breaks = function(conn, table_name, x_name, where_sql, n, B,
                                 x_min, x_max, backend, snap = TRUE) {
  if (B <= 1L) return(c(x_min, x_max))
  # Same arithmetic as stats::quantile(type = 2): j = floor(n * p, with a small
  # fuzz); the quantile is x_(j + 1) if n * p > j, else the average of x_(j) and
  # x_(j + 1). R >= 4.6 applies the fuzz multiplicatively, older versions additively.
  nppm = n * seq(0, 1, 1 / B)[2:B]
  fuzz = 4 * .Machine$double.eps
  j = if ("fuzz" %in% names(formals(utils::getS3method("quantile", "default")))) {
    floor(nppm * (1 + fuzz))
  } else {
    floor(nppm + fuzz)
  }
  avg = !(nppm > j)
  lo = pmin(pmax(j, 1), n)       # x_(0) is taken to be x_(1)
  hi = pmin(j + 1, n)
  ranks = sort(unique(c(lo[avg], hi)))
  sel = sprintf("MIN(CASE WHEN cum >= %.0f THEN xv END) AS q%d", ranks, seq_along(ranks))
  count_expr = dialect_count(backend)
  x_dbl = dialect_cast_double(conn, x_name)
  sql = glue("
    SELECT {paste(sel, collapse = ', ')}
    FROM (
      SELECT xv,
             SUM(cnt) OVER (ORDER BY xv ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum
      FROM (
        SELECT {x_dbl} AS xv, {count_expr} AS cnt
        FROM {table_name}
        WHERE {where_sql}
        GROUP BY {x_dbl}
      ) __dbbinsreg_counts
    ) __dbbinsreg_cum
  ")
  res = db_query(conn, sql)
  # Convert column by column: unlist() would drop the class of integer64 columns
  vals = vapply(res, function(v) as.numeric(v[1]), numeric(1), USE.NAMES = FALSE)
  q_hi = vals[match(hi, ranks)]
  q_lo = vals[match(lo, ranks, nomatch = NA)]
  q = q_hi
  q[avg] = if (snap) q_lo[avg] else (q_lo[avg] + q_hi[avg]) / 2
  c(x_min, q, x_max)
}


#' Drop repeated bin breaks
#'
#' Tied x values give repeated quantile breaks, which would leave empty bins
#' and gaps in the bin numbering. Following binsreg, keep the first break and
#' the unique remaining ones; a repeated first break gives a bin holding just
#' the minimum value.
#' @keywords internal
dedupe_breaks = function(breaks) {
  c(breaks[1], unique(breaks[-1]))
}


#' Build the SQL that assigns each row to a bin
#'
#' Returns a SELECT statement (not executed) with the model columns plus a
#' `bin` column. Callers use it as a subquery so the data stay in the database.
#' Bins are always defined by value breaks (`inputs$breaks`), so the
#' assignment is deterministic and the same on every backend.
#' @keywords internal
binned_data_sql = function(inputs) {
  
  conn = inputs[["conn"]]
  x_name = inputs[["x_name"]]
  breaks = inputs[["breaks"]]
  controls = inputs[["controls"]]
  fe = inputs[["fe"]]
  
  # Build column list (deduplicated). x is returned as a double so geometry
  # and basis arithmetic don't use integer division or integer overflow on
  # integer columns.
  cols = unique(c(inputs[["y_name"]], x_name, controls, fe, inputs[["cluster_var"]]))
  x_dbl = dialect_cast_double(conn, x_name)
  col_exprs = ifelse(cols == x_name, sprintf("%s AS %s", x_dbl, x_name), cols)
  
  sprintf(
    "SELECT %s, %s AS bin FROM %s WHERE %s AND %s",
    paste(col_exprs, collapse = ", "),
    sql_bin_case(x_dbl, breaks, left_closed = inputs[["partition_method"]] != "quantile"),
    inputs[["table_name"]],
    binsreg_where_sql(x_name, inputs[["y_name"]], controls, fe, inputs[["cluster_filter"]], inputs[["nan_filter"]]),
    sql_bin_range(x_dbl, breaks)
  )
}


#' Compute bin geometry in the database
#'
#' One GROUP BY over the binned subquery: bin boundaries, midpoint, mean of x
#' and count per bin. Only `nbins` rows come back to R.
#' @keywords internal
query_bin_geometry = function(conn, binned_sql, x_name, backend) {
  count_expr = dialect_count(backend)
  geo_sql = glue("
    SELECT bin,
           MIN({x_name}) AS x_left,
           MAX({x_name}) AS x_right,
           (MIN({x_name}) + MAX({x_name})) / 2.0 AS x_mid,
           AVG({x_name}) AS x_mean,
           {count_expr} AS n
    FROM ({binned_sql}) __dbbinsreg_binned
    GROUP BY bin
    ORDER BY bin
  ")
  geo = db_query(conn, geo_sql)
  geo = data.frame(
    bin = as.integer(geo[["bin"]]),
    x_left = as.numeric(geo[["x_left"]]),
    x_right = as.numeric(geo[["x_right"]]),
    x_mid = as.numeric(geo[["x_mid"]]),
    x_mean = as.numeric(geo[["x_mean"]]),
    n = as.numeric(geo[["n"]])
  )
  geo = geo[!is.na(geo[["bin"]]), , drop = FALSE]
  geo[order(geo[["bin"]]), , drop = FALSE]
}


#' SQL expressions for the per-bin polynomial basis (binsreg compatible)
#'
#' Uses binsreg's basis: u = (x - x_left) / h, where h is the bin width, so u is
#' in [0, 1] within each bin. Returns one column per present bin and power:
#' `u_<bin>` and `u<d>_<bin>`, which are u^d inside the bin and 0 elsewhere.
#' These explicit columns stop the compress strategy pooling the interactions.
#' @keywords internal
basis_column_sql = function(geo, x_name, degree) {
  if (degree == 0) return(character())
  num = function(v) sprintf("%.17g", v)
  exprs = character()
  for (i in seq_len(nrow(geo))) {
    b = geo[["bin"]][i]
    h = geo[["x_right"]][i] - geo[["x_left"]][i]
    # A single-valued bin has h = 0; its slope terms are then all zero
    u = if (h > 0) {
      sprintf("((%s - %s) / %s)", x_name, num(geo[["x_left"]][i]), num(h))
    } else {
      "0.0"
    }
    for (d in seq_len(degree)) {
      u_pow = paste(rep(u, d), collapse = " * ")
      col = if (d == 1) paste0("u_", b) else paste0("u", d, "_", b)
      exprs = c(exprs, sprintf("CASE WHEN bin = %d THEN %s ELSE 0.0 END AS %s", b, u_pow, col))
    }
  }
  exprs
}


#' Execute unconstrained binned regression (smooth = 0)
#' 
#' Uses dbreg() with design matrix approach for fast unconstrained estimation.
#' Leverages compress strategy when possible for efficiency with high-dimensional
#' factor variables and fixed effects.
#' 
#' @keywords internal
execute_unconstrained_binsreg = function(inputs) {
  
  if (inputs[["verbose"]]) {
    cat("[dbbinsreg] Executing unconstrained binned regression (smooth = 0)\n")
  }
  
  # Bin assignment stays in the database; only bin-level results come back
  conn = inputs[["conn"]]
  x_name = inputs[["x_name"]]
  backend = detect_backend(conn)
  binned_sql = binned_data_sql(inputs)
  
  # Compute bin geometry
  geo = query_bin_geometry(conn, binned_sql, x_name, backend)
  
  # Filter out bins with insufficient observations for the requested degree
  # degree 0 needs >= 1 obs
  # degree 1 needs >= 2 obs
  # degree 2 needs >= 3 obs
  min_obs = inputs[["degree"]] + 1
  insufficient_bins = geo[["bin"]][geo[["n"]] < min_obs]
  
  if (length(insufficient_bins) > 0) {
    if (inputs[["verbose"]]) {
      cat(sprintf("[dbbinsreg] Dropping %d bins with insufficient observations (n < %d)\n", 
                  length(insufficient_bins), min_obs))
    }
    geo = geo[!geo[["bin"]] %in% insufficient_bins, , drop = FALSE]
  }
  present_bins = geo[["bin"]]
  if (length(present_bins) == 0) {
    stop(
      "No bins have enough observations for points/line degree ", inputs[["degree"]],
      " (each bin needs at least ", min_obs, "). Try fewer bins or a lower degree.",
      call. = FALSE
    )
  }
  
  # Regression source: bin as a categorical (string) column, plus basis columns
  reg_cols = unique(c(
    inputs[["y_name"]], inputs[["controls"]], inputs[["fe"]], inputs[["cluster_var"]]
  ))
  select_exprs = c(
    reg_cols,
    sprintf("%s AS bin", dialect_cast_string(backend, dialect_cast_int(backend, "bin"))),
    basis_column_sql(geo, x_name, inputs[["degree"]])
  )
  reg_sql = sprintf(
    "(SELECT %s FROM (%s) __dbbinsreg_binned WHERE bin IN (%s)) __dbbinsreg_reg",
    paste(select_exprs, collapse = ", "),
    binned_sql,
    paste(present_bins, collapse = ", ")
  )
  
  # Build formula based on degree
  y_name = inputs[["y_name"]]
  degree = inputs[["degree"]]
  controls = inputs[["controls"]]
  fe = inputs[["fe"]]
  
  if (degree == 0) {
    # Bin means: y ~ 0 + bin
    fml_rhs = "0 + bin"
    
  } else {
    # Piecewise polynomial: y ~ 0 + bin + u_1 + ... [+ u2_1 + ... + u{degree}_1 + ...]
    
    # Linear terms
    u_terms = paste0("u_", present_bins, collapse = " + ")
    fml_rhs = paste("0 + bin", u_terms, sep = " + ")
    
    # Higher-order polynomial terms
    # Note: In R, 2:1 produces c(2,1) not empty, so we need explicit check
    if (degree >= 2) {
      for (d in 2:degree) {
        ud_terms = paste0("u", d, "_", present_bins, collapse = " + ")
        fml_rhs = paste(fml_rhs, ud_terms, sep = " + ")
      }
    }
  }
  
  # Add controls if present
  if (!is.null(controls)) {
    control_terms = paste(controls, collapse = " + ")
    fml_rhs = paste(fml_rhs, control_terms, sep = " + ")
  }
  
  # Build full formula
  if (!is.null(fe)) {
    fe_terms = paste(fe, collapse = " + ")
    fml_str = sprintf("%s ~ %s | %s", y_name, fml_rhs, fe_terms)
  } else {
    fml_str = sprintf("%s ~ %s", y_name, fml_rhs)
  }
  
  fml = as.formula(fml_str)
  
  
  # Fit in the database, so only aggregates reach R. Without FE, pass "auto"
  # through: dbreg estimates the compression ratio and picks compress when the
  # binned data compress well, or moments when they don't (e.g. a continuous
  # basis or control, which can leave one cell per row). Both give identical
  # results. With FE, keep compress: demean drops the FE reference level, which
  # would shift the level of the points.
  strategy = inputs[["strategy"]]
  if (strategy == "auto" && !is.null(fe)) strategy = "compress"
  fit = dbreg(
    fml = fml,
    conn = conn,
    table = reg_sql,
    strategy = strategy,
    vcov = if (isTRUE(inputs[["ci"]])) inputs[["vcov"]] else "iid",
    verbose = inputs[["verbose"]]
  )
  
  # Downstream code expects bin ids as a factor (levels in bin order)
  geo[["bin"]] = factor(geo[["bin"]], levels = present_bins)
  
  # Extract V_beta if available
  V_beta = if (isTRUE(inputs[["ci"]]) && !is.null(fit[["vcov"]])) fit[["vcov"]] else NULL
  
  # Extract coefficients and construct output
  result = construct_output(inputs, fit, geo, V_beta)
  
  return(result)
}


#' Execute constrained binned regression (smooth > 0)
#' 
#' Uses regression splines with truncated power basis to enforce continuity 
#' constraints at bin boundaries.
#' 
#' @keywords internal
execute_constrained_binsreg = function(inputs) {
  
  if (inputs[["verbose"]]) {
    cat("[dbbinsreg] Executing constrained binscatter via regression splines (smooth = ", 
        inputs[["smooth"]], ")\n", sep = "")
  }
  
  # Extract inputs
  conn = inputs[["conn"]]
  # Use sample table if available (sample_fit = TRUE), otherwise full table
  use_sample = !is.null(inputs[["sampled_table_name"]])
  table_name = if (use_sample) inputs[["sampled_table_name"]] else inputs[["table_name"]]
  if (use_sample && inputs[["verbose"]]) {
    cat("[dbbinsreg] Using sampled data for regression (sample_fit = TRUE)\n")
  }
  x_name = inputs[["x_name"]]
  y_name = inputs[["y_name"]]
  B = inputs[["B"]]
  degree = inputs[["degree"]]
  smooth = inputs[["smooth"]]
  controls = inputs[["controls"]]
  fe = inputs[["fe"]]
  vcov_type = if (isTRUE(inputs[["ci"]])) inputs[["vcov"]] else "iid"
  
  # Get backend info
  backend = detect_backend(conn)
  count_expr = dialect_count(backend)
  
  # Create temp table name for binned data (with # prefix for SQL Server)
  base_table_name = sprintf("__dbbinsreg_%s_binned", 
                            gsub("[^0-9]", "", format(Sys.time(), "%Y%m%d_%H%M%S_%OS3")))
  binned_table = dialect_temp_name(backend, base_table_name)
  
  # Step 1: Create binned data table with bin assignments (value breaks,
  # same convention and filter as the unconstrained path)
  breaks = inputs[["breaks"]]
  bin_where = binsreg_where_sql(x_name, y_name, controls, fe, inputs[["cluster_filter"]], inputs[["nan_filter"]])
  x_dbl = dialect_cast_double(conn, x_name)
  bin_expr = sql_bin_case(x_dbl, breaks, left_closed = inputs[["partition_method"]] != "quantile")
  select_sql = glue("
    SELECT *, {bin_expr} AS bin
    FROM {table_name}
    WHERE {bin_where} AND {sql_bin_range(x_dbl, breaks)}
  ")
  dialect_create_temp_table(backend, conn, binned_table, select_sql)
  
  # Ensure cleanup of temp table
  on.exit(try(dbRemoveTable(conn, binned_table, fail_if_missing = FALSE), silent = TRUE), add = TRUE)
  
  # Compute bin geometry (boundaries and counts) using direct SQL
  geo_sql = glue("
    SELECT bin,
           MIN({x_name}) AS x_left,
           MAX({x_name}) AS x_right,
           (MIN({x_name}) + MAX({x_name})) / 2.0 AS x_mid,
           AVG({x_name}) AS x_mean,
           {count_expr} AS n
    FROM {binned_table}
    GROUP BY bin
    ORDER BY bin
  ")
  geo = db_query(conn, geo_sql)
  
  # Update B to actual number of bins (some may be empty)
  B = nrow(geo)
  
  # Step 2: Extract interior knots from bin boundaries
  # Knots are at x_right[1], x_right[2], ..., x_right[B-1]
  knots = extract_knots(geo)
  
  # Safety check: remove any NA knots

  if (anyNA(knots)) {
    warning("Some bin boundaries are NA; removing affected knots")
    knots = knots[!is.na(knots)]
  }
  
  if (inputs[["verbose"]]) {
    cat("[dbbinsreg] Using ", length(knots), " interior knots for spline basis\n", sep = "")
  }
  
  # Step 3: Build spline basis columns using SQL
  # We need to add columns to the binned table for the spline basis
  basis_names = character()
  basis_exprs = character()
  
  # Global polynomial part (excluding intercept, which dbreg handles)
  # x, x^2, x^3, ..., x^degree
  for (d in seq_len(degree)) {
    col_name = paste0("x", d, "_spline")
    basis_names = c(basis_names, col_name)
    if (d == 1) {
      # x^1 = x (no POWER needed)
      basis_exprs = c(basis_exprs, glue("{x_name} AS {col_name}"))
    } else {
      # x^d using POWER()
      basis_exprs = c(basis_exprs, glue("POWER({x_name}, {d}) AS {col_name}"))
    }
  }
  
  # Truncated power terms at each knot: (x - κ_j)₊^r for r = smooth, ..., degree
  # When degree=0 and smooth=0, r=0 creates step functions (bin indicators)
  for (j in seq_along(knots)) {
    kappa = knots[j]
    for (r in smooth:degree) {
      col_name = sprintf("knot%d_pow%d", j, r)
      
      if (r == 0) {
        # (x - κ)₊⁰ = step function: 1 if x > κ, 0 otherwise (bin indicator shift)
        expr = glue("CASE WHEN {x_name} > {kappa} THEN 1.0 ELSE 0.0 END AS {col_name}")
      } else if (r == 1) {
        # (x - κ)₊ = CASE WHEN x > κ THEN x - κ ELSE 0 END
        expr = glue("CASE WHEN {x_name} > {kappa} THEN {x_name} - {kappa} ELSE 0 END AS {col_name}")
      } else if (r == 2) {
        # (x - κ)₊² = CASE WHEN x > κ THEN (x - κ)² ELSE 0 END
        expr = glue("CASE WHEN {x_name} > {kappa} THEN ({x_name} - {kappa}) * ({x_name} - {kappa}) ELSE 0 END AS {col_name}")
      } else {
        # General case for r > 2
        expr = glue("CASE WHEN {x_name} > {kappa} THEN POWER({x_name} - {kappa}, {r}) ELSE 0 END AS {col_name}")
      }
      basis_names = c(basis_names, col_name)
      basis_exprs = c(basis_exprs, expr)
    }
  }
  
  # Create new table with basis columns (replace binned table)
  base_spline_name = sprintf("__dbbinsreg_%s_spline", 
                             gsub("[^0-9]", "", format(Sys.time(), "%Y%m%d_%H%M%S_%OS3")))
  spline_table = dialect_temp_name(backend, base_spline_name)
  
  basis_cols_sql = paste(basis_exprs, collapse = ",\n           ")
  spline_select_sql = glue("
    SELECT *,
           {basis_cols_sql}
    FROM {binned_table}
  ")
  dialect_create_temp_table(backend, conn, spline_table, spline_select_sql)
  on.exit(try(dbRemoveTable(conn, spline_table, fail_if_missing = FALSE), silent = TRUE), add = TRUE)
  
  # Step 4: Build formula for dbreg
  # y ~ basis_terms [+ controls] [| fe]
  rhs_terms = basis_names
  if (!is.null(controls) && length(controls) > 0) {
    rhs_terms = c(rhs_terms, controls)
  }
  rhs = paste(rhs_terms, collapse = " + ")
  
  if (!is.null(fe) && length(fe) > 0) {
    fe_part = paste(fe, collapse = " + ")
    fml_str = sprintf("%s ~ %s | %s", y_name, rhs, fe_part)
  } else {
    fml_str = sprintf("%s ~ %s", y_name, rhs)
  }
  fml = as.formula(fml_str)
  
  if (inputs[["verbose"]]) {
    cat("[dbbinsreg] Fitting regression spline \n")
  }
  
  # Warn if CB requested but not supported for constrained estimation

  if (isTRUE(inputs[["cb"]])) {
    warning("Confidence bands (cb) not yet supported for constrained estimation (smoothness > 0). Ignoring cb = TRUE.")
  }
  
  # Step 5: Run regression via dbreg
  # Pass the table name as `table` argument
  fit = dbreg(
    fml = fml,
    table = spline_table,  # Pass table name
    conn = conn,
    vcov = vcov_type,
    verbose = FALSE
  )
  
  # Step 6: Evaluate fitted spline at bin endpoints
  result = evaluate_spline_at_bins(fit, geo, knots, degree, smooth, basis_names, inputs)
  
  return(result)
}


#' Extract interior knots from bin geometry
#' 
#' @param geo Data frame with bin geometry (must have x_right column)
#' @return Numeric vector of K = B-1 interior knots
#' @keywords internal
extract_knots = function(geo) {
  B = nrow(geo)
  if (B <= 1) return(numeric(0))
  geo[["x_right"]][1:(B-1)]
}


#' Evaluate fitted spline at bin boundaries
#' 
#' @param fit dbreg fit object
#' @param geo Bin geometry data frame
#' @param knots Numeric vector of knot locations
#' @param degree Polynomial degree
#' @param smooth Smoothness level
#' @param basis_names Character vector of basis column names
#' @param inputs Original inputs list (for metadata)
#' 
#' @return Data frame with bin-level fitted values
#' @keywords internal
evaluate_spline_at_bins = function(fit, geo, knots, degree, smooth, basis_names, inputs) {
  
  B = nrow(geo)
  
  # Extract coefficients
  coef_tbl = fit[["coeftable"]]
  coefs = setNames(coef_tbl[, "estimate"], rownames(coef_tbl))
  
  # Get intercept
  intercept = if ("(Intercept)" %in% names(coefs)) coefs["(Intercept)"] else 0
  
  # Get variance-covariance matrix if CI requested
  V = if (isTRUE(inputs[["ci"]])) stats::vcov(fit) else NULL
  
  # Function to build basis vector at a given x value
  build_basis_vector = function(x_val) {
    bvec = numeric(length(basis_names))
    names(bvec) = basis_names
    
    # Global polynomial part: x^1, x^2, ..., x^degree
    for (d in seq_len(degree)) {
      col_name = paste0("x", d, "_spline")
      if (col_name %in% basis_names) {
        bvec[col_name] = x_val^d
      }
    }
    
    # Knot features
    for (j in seq_along(knots)) {
      for (r in smooth:degree) {
        col_name = sprintf("knot%d_pow%d", j, r)
        if (col_name %in% basis_names) {
          if (r == 0) {
            # Step function: 1 if x > knot, 0 otherwise
            bvec[col_name] = as.numeric(x_val > knots[j])
          } else {
            # Truncated power: (x - κ)₊^r
            bvec[col_name] = pmax(0, x_val - knots[j])^r
          }
        }
      }
    }
    bvec
  }
  
  # Evaluation function: ŷ(x) = intercept + b(x)' β
  # Note: bin argument is ignored for splines (global fit)
  eval_fn = function(x_val, bin) {
    bvec = build_basis_vector(x_val)
    beta_basis = coefs[basis_names]
    beta_basis[is.na(beta_basis)] = 0
    intercept + sum(bvec * beta_basis)
  }
  
  # SE function: sqrt(b(x)' V b(x))
  se_fn = if (!is.null(V)) {
    function(x_val, bin) {
      # Build full basis vector including intercept
      bvec_full = c(1, build_basis_vector(x_val))
      names(bvec_full)[1] = "(Intercept)"
      
      # Match to V dimensions
      v_names = rownames(V)
      bvec_matched = rep(0, length(v_names))
      names(bvec_matched) = v_names
      
      for (nm in names(bvec_full)) {
        if (nm %in% v_names) {
          bvec_matched[nm] = bvec_full[nm]
        }
      }
      
      var_pred = as.numeric(t(bvec_matched) %*% V %*% bvec_matched)
      if (var_pred < 0) {
        if (var_pred > -1e-10) var_pred = 0 else return(NA_real_)
      }
      sqrt(var_pred)
    }
  } else NULL
  
  # Use the unified output builder
  # Note: CB not yet supported for constrained spline estimation (would need delta method)
  build_dbbinsreg_output(inputs, fit, geo, eval_fn, se_fn, knots = knots, V_beta = NULL)
}


#' Construct output from unconstrained binned regression
#' 
#' @description Internal helper that transforms coefficient estimates from unconstrained
#' binned regression into the standard dbbinsreg output list format.
#' 
#' @keywords internal
construct_output = function(inputs, fit, geo, V_beta = NULL) {
  
  degree = inputs[["degree"]]
  B = nrow(geo)
  
  # Extract coefficients from coeftable
  if (is.null(fit[["coeftable"]])) {
    stop("No coefficients found in fit object")
  }
  
  coef_names = rownames(fit[["coeftable"]])
  coef_vals = fit[["coeftable"]][, "estimate"]
  names(coef_vals) = coef_names
  
  has_intercept = "(Intercept)" %in% coef_names
  
  # Helper to get SE of linear combination: sqrt(w' V w)
  get_se = function(coef_indices, weights) {
    if (is.null(V_beta)) return(NA_real_)
    idx = match(coef_indices, rownames(V_beta))
    if (anyNA(idx)) return(NA_real_)
    
    w = numeric(nrow(V_beta))
    w[idx] = weights
    
    var_val = as.numeric(t(w) %*% V_beta %*% w)
    if (var_val < 0) {
      if (var_val > -1e-10) var_val = 0 else return(NA_real_)
    }
    return(sqrt(var_val))
  }
  
  # Build evaluation function based on degree
  if (degree == 0) {
    # Degree 0: bin means (constant within bin)
    eval_fn = function(x_val, bin) {
      bin_col = paste0("bin", bin)
      if (!has_intercept) {
        if (bin_col %in% coef_names) coef_vals[bin_col] else NA_real_
      } else {
        if (bin == 1) {
          coef_vals["(Intercept)"]
        } else {
          coef_vals["(Intercept)"] + (if (bin_col %in% coef_names) coef_vals[bin_col] else 0)
        }
      }
    }
    
    se_fn = if (!is.null(V_beta)) {
      function(x_val, bin) {
        bin_col = paste0("bin", bin)
        if (!has_intercept) {
          if (bin_col %in% coef_names) get_se(bin_col, 1) else NA_real_
        } else {
          if (bin == 1) {
            get_se("(Intercept)", 1)
          } else {
            if (bin_col %in% coef_names) {
              get_se(c("(Intercept)", bin_col), c(1, 1))
            } else {
              get_se("(Intercept)", 1)
            }
          }
        }
      }
    } else NULL
    
  } else {
    # Degree >= 1: piecewise polynomial using normalized basis (binsreg compatible)
    # u = (x - x_left) / h where h is bin width, giving u in [0, 1]
    eval_fn = function(x_val, bin) {
      # Use the bin id, not the factor code: they differ when bins are missing
      bin = as.integer(as.character(bin))
      bin_col = paste0("bin", bin)
      bin_idx = which(geo[["bin"]] == bin)
      if (length(bin_idx) == 0) return(NA_real_)
      
      # Normalized basis: u = (x - x_left) / h (0 for a single-valued bin)
      x_left = geo[["x_left"]][bin_idx]
      h = geo[["x_right"]][bin_idx] - x_left
      u = if (h > 0) (x_val - x_left) / h else 0
      
      # Get intercept (b0)
      if (!has_intercept) {
        b0 = if (bin_col %in% coef_names) coef_vals[bin_col] else 0
      } else {
        if (bin == 1) {
          b0 = coef_vals["(Intercept)"]
        } else {
          b0 = coef_vals["(Intercept)"] + (if (bin_col %in% coef_names) coef_vals[bin_col] else 0)
        }
      }
      
      # Linear term
      b1_name = sprintf("u_%d", bin)
      b1 = if (b1_name %in% coef_names) coef_vals[b1_name] else 0
      
      # Start with intercept + linear term
      result = b0 + b1 * u
      
      # Higher-order polynomial terms: u^2, u^3, ..., u^degree
      # Note: In R, 2:1 produces c(2,1) not empty, so we need explicit check
      if (degree >= 2) {
        for (d in 2:degree) {
          bd_name = sprintf("u%d_%d", d, bin)
          bd = if (bd_name %in% coef_names) coef_vals[bd_name] else 0
          result = result + bd * u^d
        }
      }
      
      result
    }
    
    se_fn = if (!is.null(V_beta)) {
      function(x_val, bin) {
        bin = as.integer(as.character(bin))
        bin_col = paste0("bin", bin)
        bin_idx = which(geo[["bin"]] == bin)
        if (length(bin_idx) == 0) return(NA_real_)
        
        # Normalized basis: u = (x - x_left) / h (0 for a single-valued bin)
        x_left = geo[["x_left"]][bin_idx]
        h = geo[["x_right"]][bin_idx] - x_left
        u = if (h > 0) (x_val - x_left) / h else 0
        
        # Build coefficient indices and weights
        if (!has_intercept) {
          b0_idx = if (bin_col %in% coef_names) bin_col else NULL
          b0_w = if (!is.null(b0_idx)) 1 else NULL
        } else {
          if (bin == 1) {
            b0_idx = "(Intercept)"
            b0_w = 1
          } else {
            b0_idx = c("(Intercept)", if (bin_col %in% coef_names) bin_col else NULL)
            b0_w = c(1, if (bin_col %in% coef_names) 1 else NULL)
          }
        }
        
        # Linear term
        b1_name = sprintf("u_%d", bin)
        b1_idx = if (b1_name %in% coef_names) b1_name else NULL
        
        idx = c(b0_idx, b1_idx)
        w = c(b0_w, if (!is.null(b1_idx)) u else NULL)
        
        # Higher-order polynomial terms: u^2, u^3, ..., u^degree
        # Note: In R, 2:1 produces c(2,1) not empty, so we need explicit check
        if (degree >= 2) {
          for (d in 2:degree) {
            bd_name = sprintf("u%d_%d", d, bin)
            bd_idx = if (bd_name %in% coef_names) bd_name else NULL
            if (!is.null(bd_idx)) {
              idx = c(idx, bd_idx)
              w = c(w, u^d)
            }
          }
        }
        
        if (length(idx) == 0) return(NA_real_)
        get_se(idx, w)
      }
    } else NULL
  }
  
  # Use the new unified output builder
  build_dbbinsreg_output(inputs, fit, geo, eval_fn, se_fn, V_beta = V_beta)
}


#' Lagrange interpolation through 3 points
#' 
#' @param x_seq Vector of x values to interpolate at
#' @param x_pts 3-element vector of x control points
#' @param y_pts 3-element vector of y control points
#' 
#' @return Vector of interpolated y values
#' 
#' @keywords internal
lagrange_interp_3pt = function(x_seq, x_pts, y_pts) {
  y_seq = numeric(length(x_seq))
  for (j in seq_along(x_seq)) {
    xj = x_seq[j]
    l0 = ((xj - x_pts[2]) * (xj - x_pts[3])) / ((x_pts[1] - x_pts[2]) * (x_pts[1] - x_pts[3]))
    l1 = ((xj - x_pts[1]) * (xj - x_pts[3])) / ((x_pts[2] - x_pts[1]) * (x_pts[2] - x_pts[3]))
    l2 = ((xj - x_pts[1]) * (xj - x_pts[2])) / ((x_pts[3] - x_pts[1]) * (x_pts[3] - x_pts[2]))
    y_seq[j] = y_pts[1] * l0 + y_pts[2] * l1 + y_pts[3] * l2
  }
  return(y_seq)
}


#' Build dbbinsreg output list (binsreg-compatible format)
#' 
#' @description Creates the standard dbbinsreg output structure matching binsreg's
#' output format: data.dots (evaluated at bin means), data.line (on grid),
#' and data.bin (bin geometry).
#' 
#' @param inputs List of input parameters from dbbinsreg()
#' @param fit The dbreg model object
#' @param geo Data frame with bin geometry (x_left, x_right, x_mid, n, x_mean)
#' @param eval_fn Function that takes (x, bin) and returns fitted y values
#' @param se_fn Function that takes (x, bin) and returns standard errors (or NULL)
#' @param knots Optional vector of knots (for constrained estimation)
#' 
#' @return A list with class "dbbinsreg" containing:
#'   - data.dots: data.frame with columns x, bin, fit, se, lwr, upr (at bin means)
#'   - data.line: data.frame with columns x, bin, fit (on grid) - only if line requested
#'   - data.bin: data.frame with id, left, right
#'   - model: the dbreg fit object
#'   - opt: list of options (points, line, nbins, binspos, etc.)
#' 
#' @keywords internal
build_dbbinsreg_output = function(inputs, fit, geo, eval_fn, se_fn = NULL, knots = NULL, V_beta = NULL) {
  
  B = nrow(geo)
  alpha = inputs[["alpha"]]
  df = fit[["df_residual"]]
  crit_val = stats::qt(1 - alpha / 2, df = df)
  linegrid = inputs[["linegrid"]]
  
  # -------------------------------------------------------------------------
  # Build data.dots: evaluate at bin means (binsreg style)
  # -------------------------------------------------------------------------
  if (isTRUE(inputs[["points_on"]])) {
    # Evaluate at bin means
    x_mean = geo[["x_mean"]]
    fit_dots = sapply(seq_len(B), function(i) eval_fn(x_mean[i], geo[["bin"]][i]))
    
    if (!is.null(se_fn) && isTRUE(inputs[["ci"]])) {
      se_dots = sapply(seq_len(B), function(i) se_fn(x_mean[i], geo[["bin"]][i]))
      lwr = fit_dots - crit_val * se_dots
      upr = fit_dots + crit_val * se_dots
    } else {
      se_dots = rep(NA_real_, B)
      lwr = rep(NA_real_, B)
      upr = rep(NA_real_, B)
    }
    
    # Compute confidence band if requested
    if (isTRUE(inputs[["cb"]]) && !is.null(V_beta) && !all(is.na(se_dots))) {
      nsims = inputs[["nsims"]]
      # Simulate from N(0, V_beta) and compute sup-t critical value
      draws = MASS::mvrnorm(nsims, mu = rep(0, B), Sigma = V_beta[1:B, 1:B])
      sup_t = apply(abs(draws) / se_dots, 1, max)
      crit_cb = stats::quantile(sup_t, 1 - inputs[["alpha"]])
      cb_lwr = fit_dots - crit_cb * se_dots
      cb_upr = fit_dots + crit_cb * se_dots
    } else {
      cb_lwr = NULL
      cb_upr = NULL
    }
    
    data_dots = data.frame(
      x = x_mean,
      bin = geo[["bin"]],
      fit = fit_dots
    )
    if (!is.null(se_fn) && isTRUE(inputs[["ci"]])) {
      data_dots[["se"]] = se_dots
      data_dots[["lwr"]] = lwr
      data_dots[["upr"]] = upr
    }
    if (!is.null(cb_lwr)) {
      data_dots[["cb_lwr"]] = cb_lwr
      data_dots[["cb_upr"]] = cb_upr
    }
    rownames(data_dots) = NULL
  } else {
    data_dots = NULL
  }
  
  # -------------------------------------------------------------------------
  # Build data.line: evaluate on grid within each bin
  # -------------------------------------------------------------------------
  if (isTRUE(inputs[["line_on"]])) {
    line_list = vector("list", B)
    
    for (i in seq_len(B)) {
      # Generate grid points within bin
      x_seq = seq(geo[["x_left"]][i], geo[["x_right"]][i], length.out = linegrid)
      fit_line = sapply(x_seq, eval_fn, bin = geo[["bin"]][i])
      
      line_list[[i]] = data.frame(
        x = x_seq,
        bin = geo[["bin"]][i],
        fit = fit_line
      )
    }
    
    data_line = do.call(rbind, line_list)
    rownames(data_line) = NULL
  } else {
    data_line = NULL
  }
  
  # -------------------------------------------------------------------------
  # Build bins: bin geometry
  # -------------------------------------------------------------------------
  data_bin = data.frame(
    id = geo[["bin"]],
    left = geo[["x_left"]],
    right = geo[["x_right"]]
  )
  rownames(data_bin) = NULL
  
  # -------------------------------------------------------------------------
  # Build opt: options list (binsreg style)
  # -------------------------------------------------------------------------
  opt = list(
    points = inputs[["points"]],
    line = inputs[["line"]],
    nbins = B,
    binspos = inputs[["binspos"]],
    N = sum(geo[["n"]]),
    N_orig = inputs[["n_rows_orig"]],
    x_var = inputs[["x_name"]],
    y_var = inputs[["y_name"]],
    formula = inputs[["formula"]],
    level = (1 - alpha) * 100,  # Convert back to percentage for display
    ci = inputs[["ci"]],
    cb = inputs[["cb"]],
    vcov = inputs[["vcov"]]
  )
  
  # -------------------------------------------------------------------------
  # Build result list
  # -------------------------------------------------------------------------
  result = list(
    points = data_dots,
    line = data_line,
    bins = data_bin,
    model = fit,
    opt = opt
  )
  
  # Add knots if provided (constrained estimation)
  if (!is.null(knots)) {
    result[["knots"]] = knots
  }
  
  class(result) = "dbbinsreg"

  if (isTRUE(plot)) {
    plot(result)
  }

  return(result)
}