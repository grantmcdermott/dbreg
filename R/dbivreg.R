#' Instrumental-variables regression on a database backend
#'
#' @description
#' Estimates a linear IV model via exact sufficient statistics on a database
#' backend. The current implementation supports three exact strategies:
#'
#' - `strategy = "moments"` for models without absorbed fixed effects.
#' - `strategy = "compress"` for repeated no-FE design rows.
#' - `strategy = "demean"` for one or more absorbed fixed effects.
#'
#' Multi-way fixed effects (more than two, or two that are unbalanced or
#' weighted) are solved exactly from sufficient statistics, with alternating
#' projections as a fallback (see [dbreg-options]).
#'
#' @param fml A fixest-style IV formula. Use `y ~ x1 + x2 | d ~ z` for models
#'   without absorbed fixed effects, and `y ~ x1 + x2 | fe1 + fe2 + fe3 | d ~ z`
#'   when fixed effects are present. The IV block must always be the final
#'   pipe-separated block. Regressors and instruments can include interactions
#'   and `fixest`-style `i()` terms (see [sql_model_matrix()]).
#' @param conn Database connection, or `NULL` to create an ephemeral DuckDB
#'   connection.
#' @param table,data,path Mutually exclusive data source arguments with
#'   precedence `table > data > path`.
#' @param weights Optional observation-weight column, as a character string or
#'   a one-sided formula (e.g. `~w`).
#' @param vcov Character string or one-sided clustering formula. Character
#'   options are `"iid"` and `"hc1"`. Multiway (`~a + b`) and interacted
#'   (`~a^b`) clustering are supported, as in [dbreg()], with clustered tests
#'   on G - 1 degrees of freedom.
#' @param strategy Character string selecting the IV backend. Supported values
#'   are `"auto"` (default), `"moments"`, `"demean"` (alias `"within"`),
#'   `"compress"`, and `"mundlak"`. The latter currently errors because it is
#'   not yet implemented for IV. As in [dbreg()], `"auto"` chooses
#'   `"compress"` when the data compress well (see `compress_ratio` and
#'   `compress_nmax`), and otherwise `"moments"` (no FE) or `"demean"` (FE).
#'   Since IV compression does not yet support fixed effects, models with FE
#'   always use `"demean"`.
#' @param compress_ratio,compress_nmax Thresholds (compression ratio and
#'   maximum compressed rows) that decide whether `strategy = "auto"` chooses
#'   `"compress"`. Same defaults and meaning as in [dbreg()]; see its
#'   *Acceleration Strategies* section.
#' @param cluster Optional clustering variables, supplied as a one-sided
#'   formula or character vector (see [dbreg()]).
#' @param ssc Character string controlling the small-sample correction for
#'   clustered standard errors. Options are `"full"` (default) or `"nested"`.
#'   With `"nested"`, fixed effects nested within the cluster variable are
#'   excluded from K, matching the default behavior of `fixest::feols`. See
#'   [dbreg()] for details.
#' @param sql_only Logical indicating whether to return only the underlying SQL
#'   query.
#' @param data_only Logical indicating whether to return only the aggregated
#'   sufficient statistics. With `strategy = "compress"`, these are the columns
#'   starting with `dbreg_` (`dbreg_n`, `dbreg_sum_w`, `dbreg_sum_wy`, ...).
#' @param drop_missings Logical indicating whether incomplete cases should be
#'   dropped.
#' @param verbose Logical indicating whether progress messages are printed.
#' @param ... Additional unused arguments.
#'
#' @return A list of class `"dbivreg"` and `"dbreg"`.
#' @seealso [dbreg()] for OLS and GLMs, and the "Instrumental variables"
#'   vignette (`vignette("iv", package = "dbreg")`).
#' @examples
#' # Simulated data: d is endogenous (correlated with u), z1 and z2 are
#' # valid instruments
#' set.seed(7)
#' n = 2000
#' dat = data.frame(x = rnorm(n), z1 = rnorm(n), z2 = rnorm(n),
#'                  g = sample(10, n, replace = TRUE), u = rnorm(n))
#' dat$d = 0.6 * dat$z1 + 0.4 * dat$z2 + 0.5 * dat$u + rnorm(n)
#' dat$y = 1 + 0.5 * dat$x + 1.5 * dat$d + dat$g / 10 + dat$u
#'
#' # 2SLS, with first-stage and overidentification diagnostics
#' dbivreg(y ~ x | d ~ z1 + z2, data = dat, vcov = "hc1")
#'
#' # With absorbed fixed effects and clustered standard errors
#' dbivreg(y ~ x | g | d ~ z1 + z2, data = dat, vcov = ~g)
#'
#' @export
dbivreg = function(
  fml,
  conn = NULL,
  table = NULL,
  data = NULL,
  path = NULL,
  weights = NULL,
  vcov = c("iid", "hc1"),
  strategy = c("auto", "moments", "demean", "within", "compress", "mundlak"),
  compress_ratio = NULL,
  compress_nmax = 1e6,
  cluster = NULL,
  ssc = c("full", "nested"),
  sql_only = FALSE,
  data_only = FALSE,
  drop_missings = TRUE,
  verbose = getOption("dbreg.verbose", FALSE),
  ...
) {
  verbose = isTRUE(verbose)
  strategy = match.arg(strategy)
  ssc = match.arg(ssc)
  if (strategy == "within") {
    strategy = "demean"
  }
  dots = list(...)
  if (length(dots)) {
    dot_names = names(dots)
    if (is.null(dot_names)) {
      dot_names = rep("", length(dots))
    }
    legacy_args = intersect(dot_names, c("endog", "instruments"))
    if (length(legacy_args) > 0) {
      stop(
        "`endog` and `instruments` are no longer supported. ",
        "Use fixest-style IV formulas like `y ~ x | d ~ z` or `y ~ x | fe1 + fe2 | d ~ z`."
      )
    }
    stop(
      "Unused arguments: ",
      paste(ifelse(nzchar(dot_names), paste0("`", dot_names, "`"), "<unnamed>"), collapse = ", ")
    )
  }

  weights = parse_weights(weights)
  vcov_parsed = parse_vcov_args(vcov, cluster, valid_types = c("iid", "hc1"))
  vcov_type_req = vcov_parsed[["vcov_type"]]
  cluster_var = vcov_parsed[["cluster_var"]]
  cluster_dims = vcov_parsed[["cluster_dims"]]

  # Collect the (normalised) arguments into the `inputs` environment, which
  # the rest of the pipeline reads from and writes to (reference semantics)
  inputs = new.env(parent = emptyenv())
  env2env(
    environment(),
    inputs,
    c(
      "fml", "conn", "table", "data", "path", "weights", "vcov_type_req",
      "cluster_var", "cluster_dims", "ssc", "strategy", "compress_ratio", "compress_nmax",
      "sql_only", "data_only", "drop_missings", "verbose"
    )
  )
  # Release any connection/registration we create, including on errors during
  # input processing (process_dbivreg_inputs() records them in `inputs` first)
  on.exit(release_db_setup(inputs[["conn"]], inputs[["own_conn"]], inputs[["registered_table"]]), add = TRUE)

  # Process and validate inputs (writes parsed/derived fields into `inputs`)
  process_dbivreg_inputs(inputs)

  chosen_strategy = choose_dbivreg_strategy(inputs)

  result = switch(
    chosen_strategy,
    "moments" = execute_iv_moments_strategy(inputs),
    "compress" = execute_iv_compress_strategy(inputs),
    "demean" = execute_iv_demean_strategy(inputs),
    stop("Unknown IV strategy: ", chosen_strategy)
  )

  finalize_dbreg_result(result, inputs, chosen_strategy, class = c("dbivreg", "dbreg"))
}

#' Process and validate dbivreg inputs
#'
#' Reads the user arguments from the `inputs` environment (see [dbivreg()]) and
#' writes the parsed and derived fields back into it: the database connection,
#' the IV design blocks, the filtered `from_statement`, etc.
#'
#' @param inputs Environment created by [dbivreg()].
#' @keywords internal
process_dbivreg_inputs = function(inputs) {
  env2env(inputs, environment(), c(
    "fml", "conn", "table", "data", "path", "weights", "cluster_var",
    "compress_ratio", "drop_missings"
  ))

  parsed_fml = dbivreg_parse_formula(fml)
  yvar = parsed_fml[["yvar"]]
  fe = parsed_fml[["fe"]]

  db_setup = setup_db_connection(conn, table, data, path, caller = "dbivreg")
  conn = db_setup[["conn"]]
  own_conn = db_setup[["own_conn"]]
  from_statement = db_setup[["from_statement"]]
  registered_table = db_setup[["registered_table"]]
  # Record the connection straight away so the caller can release it, even if
  # validation below fails
  env2env(environment(), inputs, c("conn", "own_conn", "registered_table"))

  # Raw variables behind X and Z: their distinct tuples define the compress
  # cells, so the "auto" strategy estimates compression over them
  raw_vars = unique(c(parsed_fml[["exog_vars"]], parsed_fml[["endog_vars"]], parsed_fml[["instr_vars"]]))
  # Only the "auto" strategy without FE uses this (see choose_dbivreg_strategy())
  any_continuous = inputs[["strategy"]] == "auto" && !length(fe) &&
    !is.null(registered_table) &&
    any_continuous_vars(data, raw_vars, conn, from_statement)
  weights_display = weights

  # Give model variables SQL-safe names (see safe_source()) and re-parse;
  # results are mapped back to display names at the end
  src = safe_source(conn, from_statement, c(model_vars(fml), weights, cluster_var))
  from_statement = src[["from_statement"]]
  name_map = src[["map"]]
  parsed_fml = dbivreg_parse_formula(src[["to_safe"]](fml))
  yvar = parsed_fml[["yvar"]]
  fe = parsed_fml[["fe"]]
  raw_vars = src[["to_safe"]](raw_vars)
  weights = src[["to_safe"]](weights)
  cluster_var = src[["to_safe"]](cluster_var)
  if (!is.null(inputs[["cluster_dims"]])) {
    inputs[["cluster_dims"]] = lapply(inputs[["cluster_dims"]], src[["to_safe"]])
  }
  inputs[["name_map"]] = name_map
  inputs[["source_map"]] = name_map

  # In-memory data are checked by (display) column name; otherwise the database
  # is probed using the (safe) source names
  validate_weights(if (is.null(data)) weights else weights_display, data, conn, from_statement)
  from_statement = filter_estimation_sample(
    from_statement,
    vars = c(
      yvar,
      parsed_fml[["exog_vars"]],
      parsed_fml[["endog_vars"]],
      parsed_fml[["instr_vars"]],
      fe,
      cluster_var
    ),
    weights = weights,
    drop_missings = drop_missings,
    conn = conn
  )

  design_source = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
  intercept = parsed_fml[["intercept"]]
  designs = dbivreg_shared_i_aliases(list(
    dbivreg_expand_block(parsed_fml[["exog_rhs"]], conn, design_source, fe, intercept),
    dbivreg_expand_block(parsed_fml[["endog_rhs"]], conn, design_source, fe),
    dbivreg_expand_block(parsed_fml[["instr_rhs"]], conn, design_source, fe)
  ))
  exog_design = designs[[1]]
  endog_design = designs[[2]]
  instr_design = designs[[3]]
  register_factor_display(
    inputs,
    c(exog_design[["factor_levels"]], endog_design[["factor_levels"]], instr_design[["factor_levels"]]),
    rbind(exog_design[["level_aliases"]], endog_design[["level_aliases"]], instr_design[["level_aliases"]]),
    rbind(exog_design[["i_columns"]], endog_design[["i_columns"]], instr_design[["i_columns"]])
  )
  # Without an intercept, factor coding of the endogenous/instrument blocks
  # would depend on the combined X and Z designs; not supported yet
  if (!intercept && length(c(endog_design[["factor_levels"]], instr_design[["factor_levels"]]))) {
    stop(
      "No-intercept IV models with factor endogenous regressors or instruments are not supported yet.",
      call. = FALSE
    )
  }

  if (!length(endog_design[["names"]])) {
    stop("At least one endogenous regressor is required in the IV block.")
  }
  if (!length(instr_design[["names"]])) {
    stop("At least one excluded instrument is required in the IV block.")
  }

  display = function(x) paste(standardize_coef_names(restore_names(x, inputs[["name_map"]])), collapse = ", ")
  overlap_x_endog = intersect(exog_design[["names"]], endog_design[["names"]])
  if (length(overlap_x_endog) > 0) {
    stop(
      "Endogenous regressors cannot also appear as included exogenous regressors. ",
      "Overlapping term(s): ",
      display(overlap_x_endog)
    )
  }
  overlap_endog_iv = intersect(endog_design[["names"]], instr_design[["names"]])
  if (length(overlap_endog_iv) > 0) {
    stop(
      "Excluded instruments cannot also appear as endogenous regressors. ",
      "Overlapping term(s): ",
      display(overlap_endog_iv)
    )
  }
  overlap_exog_iv = intersect(exog_design[["names"]], instr_design[["names"]])
  if (length(overlap_exog_iv) > 0) {
    warning(
      "Included exogenous regressors are already valid instruments. ",
      "Dropping duplicate entries from the excluded-instrument block: ",
      display(overlap_exog_iv)
    )
    keep_iv = !instr_design[["names"]] %in% overlap_exog_iv
    instr_design[["sql"]] = instr_design[["sql"]][keep_iv]
    instr_design[["names"]] = instr_design[["names"]][keep_iv]
  }
  if (length(instr_design[["names"]]) < length(endog_design[["names"]])) {
    stop("Need at least as many excluded instrument columns as endogenous regressor columns.")
  }

  x_all_sql = c(exog_design[["sql"]], endog_design[["sql"]])
  x_all_names = c(exog_design[["names"]], endog_design[["names"]])
  z_all_names = c(exog_design[["names"]], instr_design[["names"]])

  union_map = c(
    stats::setNames(x_all_sql, x_all_names),
    stats::setNames(instr_design[["sql"]], instr_design[["names"]])
  )
  union_map = union_map[!duplicated(names(union_map))]
  union_names = names(union_map)
  union_sql = unname(union_map)

  structural_fml = dbivreg_structural_formula(
    yvar = yvar,
    exog_rhs = parsed_fml[["exog_rhs_text"]],
    endog_rhs = parsed_fml[["endog_rhs_text"]],
    fe_rhs = parsed_fml[["fe_rhs_text"]],
    env = parsed_fml[["env"]]
  )
  exog_names = exog_design[["names"]]
  exog_sql = exog_design[["sql"]]
  endog_names = endog_design[["names"]]
  endog_sql = endog_design[["sql"]]
  instr_names = instr_design[["names"]]
  instr_sql = instr_design[["sql"]]
  endog_vars = standardize_coef_names(endog_names)
  instr_vars = standardize_coef_names(instr_names)
  xvars = raw_vars
  compress_ratio = resolve_compress_ratio(compress_ratio, fe)
  is_balanced = NULL
  caller = "dbivreg"

  env2env(environment(), inputs, c(
    "structural_fml", "yvar", "fe", "exog_names", "exog_sql", "endog_names",
    "endog_sql", "instr_names", "instr_sql", "endog_vars", "instr_vars",
    "x_all_names", "z_all_names", "union_names", "union_sql", "from_statement",
    "xvars", "any_continuous", "compress_ratio", "is_balanced", "caller",
    "intercept", "weights", "cluster_var"
  ))
  invisible(inputs)
}

#' @keywords internal
choose_dbivreg_strategy = function(inputs) {
  env2env(inputs, environment(), c("strategy", "fe", "verbose"))

  if (strategy == "auto" && length(fe) > 0) {
    # IV compress does not (yet) support FE, so auto can only pick demean;
    # skip the compression estimate (a full SELECT DISTINCT) it wouldn't use
    chosen_strategy = "demean"
    if (verbose) {
      message("[dbivreg] Auto strategy: demean (FE present; compress does not support FE here)")
    }
  } else if (strategy == "auto") {
    # Shared with dbreg()
    chosen_strategy = choose_strategy(inputs)
  } else {
    chosen_strategy = strategy
    if (verbose) {
      message("[dbivreg] Using strategy: ", chosen_strategy)
    }
  }

  if (chosen_strategy == "mundlak") {
    stop(
      "dbivreg() does not yet implement strategy = '",
      chosen_strategy,
      "'. Supported IV strategies are 'moments', 'compress', and 'demean'."
    )
  }
  if (chosen_strategy == "compress" && length(fe) > 0) {
    stop(
      "strategy = 'compress' is only available without fixed effects in dbivreg(). ",
      "Use strategy = 'demean' or strategy = 'auto' when fixed effects are present."
    )
  }
  if (chosen_strategy == "moments" && length(fe) > 0) {
    stop(
      "strategy = 'moments' is only available without fixed effects. ",
      "Use strategy = 'demean' or strategy = 'auto'."
    )
  }
  if (chosen_strategy == "demean" && length(fe) < 1) {
    stop(
      "strategy = 'demean' requires at least one fixed effect. ",
      "Use strategy = 'moments' or strategy = 'auto' for models without fixed effects."
    )
  }

  chosen_strategy
}

#' @keywords internal
execute_iv_moments_strategy = function(inputs) {
  frame = build_base_frame(inputs, inputs[["union_sql"]], inputs[["union_names"]])
  dbivreg_run_frame(inputs, frame, "IV moments")
}

#' @keywords internal
execute_iv_demean_strategy = function(inputs) {
  frame = build_demean_frame(inputs, inputs[["union_sql"]], inputs[["union_names"]], tag = "dbivreg")
  on.exit(frame[["cleanup"]](), add = TRUE)
  dbivreg_run_frame(inputs, frame, "demeaned IV")
}

# Moments pass over a frame, then the 2SLS fit with SQL score-pass meat
#' @keywords internal
dbivreg_run_frame = function(inputs, frame, label) {
  env2env(inputs, environment(), c(
    "yvar", "union_names", "conn", "sql_only", "verbose", "weights",
    "data_only", "fe"
  ))
  moments_sql = frame_moments_sql(frame, yvar, union_names, conn)
  if (sql_only) {
    return(moments_sql)
  }
  if (verbose) {
    message(sprintf("[dbivreg] Executing %s%s SQL\n", if (!is.null(weights)) "weighted " else "", label))
  }
  moments_df = db_query(conn, moments_sql)
  if (data_only) {
    return(moments_df)
  }
  S = cross_moments(moments_df, union_names, yvar, intercept = frame[["intercept"]])
  # Variables far from zero are centered and summed again (#97)
  centered = center_moments(inputs, frame, S, yvar, union_names, moments_sql)
  S = centered[["S"]]
  frame = centered[["frame"]]
  moments_sql = centered[["sql"]]
  # Variables absorbed by the fixed effects (see execute_demean_strategy())
  # are dropped from the regressors and instruments
  absorbed = character(0)
  if (length(fe)) {
    absorbed = absorbed_regressors(inputs, frame, inputs[["union_sql"]], union_names, diag(S))
    for (nm in c("exog_names", "endog_names", "instr_names", "x_all_names", "z_all_names")) {
      inputs[[nm]] = setdiff(inputs[[nm]], absorbed)
    }
    # (the model must still be an IV model, and identified)
    if (!length(inputs[["endog_names"]])) {
      stop("[dbivreg] All endogenous regressors are absorbed by the fixed effects: ", paste(absorbed, collapse = ", "), ".", call. = FALSE)
    }
    if (length(inputs[["instr_names"]]) < length(inputs[["endog_names"]])) {
      stop(
        "[dbivreg] Fewer excluded instruments than endogenous regressors once those absorbed by the fixed effects are dropped (",
        paste(absorbed, collapse = ", "), ").", call. = FALSE
      )
    }
    inputs[["endog_vars"]] = standardize_coef_names(inputs[["endog_names"]])
    inputs[["instr_vars"]] = standardize_coef_names(inputs[["instr_names"]])
    if (verbose && length(absorbed)) {
      message(sprintf("[dbivreg] %d variable(s) absorbed by the fixed effects: %s", length(absorbed), paste(absorbed, collapse = ", ")))
    }
  }
  out = dbivreg_finalize_fit(
    inputs = inputs,
    S = S,
    n_total = moments_df[["n_total"]],
    n_fe_levels = setNames(
      vapply(seq_along(fe), function(k) as.numeric(moments_df[[sprintf("n_fe%d", k)]]), numeric(1)),
      fe
    ),
    meats_fn = function(fits, ys) fit_meats(fits, frame, ys, inputs),
    query_string = moments_sql,
    center = frame[["center"]]
  )
  if (length(absorbed)) {
    out[["collin.var"]] = standardize_coef_names(absorbed)
  }
  out
}

#' @keywords internal
execute_iv_compress_strategy = function(inputs) {
  env2env(inputs, environment(), c(
    "fe", "conn", "yvar", "union_names", "weights", "union_sql", "sql_only",
    "verbose", "data_only", "intercept", "vcov_type_req", "cluster_var"
  ))
  if (length(fe) > 0) {
    stop(
      "strategy = 'compress' is only available without fixed effects in dbivreg(). ",
      "Use strategy = 'demean' or strategy = 'auto' when fixed effects are present."
    )
  }

  frame = build_base_frame(inputs, union_sql, union_names)

  # Compress on all of X and Z: each cell is constant in both
  group_cols_sql = paste(union_names, collapse = ", ")
  compress_query = function(y_sql) {
    moment_terms = build_weighted_moment_terms(
      y_sql = y_sql,
      weights_expr = frame[["weights_expr"]],
      prefix_terms = dialect_count(conn, alias = "dbreg_n"),
      include_w_sq = TRUE,
      count = dialect_count(conn),
      # Internal columns can't collide with the grouping (user) columns
      prefix = "dbreg_"
    )
    paste0(
      frame[["cte_sql"]],
      "\nSELECT ", group_cols_sql, ",\n  ", paste(moment_terms, collapse = ",\n  "), ",\n",
      # Cell ids, reproducible in later queries (see compute_meat_cluster_compress_sql())
      "  ROW_NUMBER() OVER (ORDER BY ", group_cols_sql, ") AS dbreg_cell",
      "\nFROM base\nGROUP BY ", group_cols_sql
    )
  }
  compress_sql = compress_query(dialect_cast_double(conn, yvar))
  if (sql_only) {
    return(compress_sql)
  }
  if (verbose) {
    message(if (!is.null(weights)) "[dbivreg] Executing weighted compressed IV SQL\n" else "[dbivreg] Executing compressed IV SQL\n")
  }
  dat = db_query(conn, compress_sql, keys = union_names)
  if (data_only) {
    dat[["dbreg_cell"]] = NULL
    return(dat)
  }

  n_total = sum(dat[["dbreg_n"]])
  compression_ratio = nrow(dat) / max(n_total, 1)
  if (verbose && compression_ratio > 0.8) {
    warning(paste0(
      sprintf("[dbivreg] compression ineffective (%.1f%% of original rows). ", 100 * compression_ratio),
      "Consider strategy = 'moments'."
    ))
  }

  # Cell-level design over the union of X and Z, and the cross moments
  # U'WU, U'Wy, y'Wy (exact, since U is constant within cells)
  design = prepare_model_data(dat[, union_names, drop = FALSE], union_names)
  U = as.matrix(design)
  center = NULL
  y_center = 0
  if (intercept) {
    U = cbind("(Intercept)" = 1, U)
    # Variables far from zero are centered (#97): the columns of U here, and
    # the outcome in a second pass over the data. The fits are on the shifted
    # variables until uncenter_fit().
    centered = center_design(U, dat[["dbreg_sum_w"]])
    U = centered[["X"]]
    center = centered[["center"]]
    centered = center_compressed_y(inputs, dat, compress_query, union_names)
    if (!is.null(centered[["center"]])) {
      dat = centered[["dat"]]
      compress_sql = centered[["sql"]]
      center = c(center, centered[["center"]])
      y_center = center[[yvar]]
    }
  }
  S = rbind(
    cbind(crossprod(U, dat[["dbreg_sum_w"]] * U), crossprod(U, dat[["dbreg_sum_wy"]])),
    c(crossprod(dat[["dbreg_sum_wy"]], U), sum(dat[["dbreg_sum_wy_sq"]]))
  )
  dimnames(S) = list(c(colnames(U), yvar), c(colnames(U), yvar))

  # Meat from the cells: HC1 from within-cell residual sums of squares;
  # clustered from cluster-by-cell residual sums (one query, shared by the
  # 2SLS fit and its first stages, whose outcomes are cell columns)
  vcov_type = vcov_type_req
  cells_from = paste0("FROM (", frame[["base_sql"]], ") AS base")
  # Many clusters but few cells: sum the scores by cluster in the database
  cluster_sql = vcov_type == "cluster" && use_cluster_sql(nrow(dat), ncol(U), inputs)
  cells = if (vcov_type == "cluster" && !cluster_sql) {
    query_cluster_cells(inputs, cells_from, union_names, y_center)
  }
  meats_fn = function(fits, ys) {
    if (!vcov_type %in% c("hc1", "cluster")) {
      return(vector("list", length(fits)))
    }
    scores = unique(lapply(fits, `[[`, "scores"))
    if (cluster_sql && length(scores) == 1) {
      # One query for the 2SLS fit and its first stages (shared instruments)
      yhats = lapply(fits, function(fit) as.numeric(U[, fit[["x"]], drop = FALSE] %*% fit[["coef"]]))
      y_cells = lapply(ys, function(y) if (y != yvar) U[, y])
      return(compute_meat_cluster_compress_sql(inputs, cells_from, union_names, dat[["dbreg_cell"]], U[, scores[[1]], drop = FALSE], yhats, y_cells, y_shift = y_center))
    }
    if (vcov_type == "cluster" && is.null(cells)) {
      cells = query_cluster_cells(inputs, cells_from, union_names, y_center)
    }
    Map(function(fit, y) {
      Z = U[, fit[["scores"]], drop = FALSE]
      yhat = as.numeric(U[, fit[["x"]], drop = FALSE] %*% fit[["coef"]])
      if (vcov_type == "cluster") {
        return(cluster_meat_from_cells(
          cells, dat, union_names, inputs, Z, yhat,
          y_cell = if (y != yvar) U[, y]
        ))
      }
      # Sum of (squared) weights times y and y^2 per cell; a first-stage
      # outcome is itself a cell column
      w = if (is.null(weights)) dat[["dbreg_sum_w"]] else dat[["dbreg_sum_w2"]]
      if (y == yvar) {
        wy = if (is.null(weights)) dat[["dbreg_sum_wy"]] else dat[["dbreg_sum_w2y"]]
        wy_sq = if (is.null(weights)) dat[["dbreg_sum_wy_sq"]] else dat[["dbreg_sum_w2y_sq"]]
      } else {
        wy = w * U[, y]
        wy_sq = w * U[, y]^2
      }
      crossprod(Z, (wy_sq - 2 * yhat * wy + w * yhat^2) * Z)
    }, fits, ys)
  }

  result = dbivreg_finalize_fit(
    inputs = inputs,
    S = S,
    n_total = n_total,
    n_fe_levels = numeric(0),
    meats_fn = meats_fn,
    query_string = compress_sql,
    center = center
  )
  result[["nobs"]] = nrow(dat)
  result[["compression_ratio"]] = compression_ratio
  result
}

#' @keywords internal
dbivreg_finalize_fit = function(inputs, S, n_total, n_fe_levels, meats_fn, query_string, center = NULL) {
  env2env(inputs, environment(), c(
    "x_all_names", "z_all_names", "vcov_type_req", "instr_names",
    "endog_names", "structural_fml", "endog_vars", "instr_vars", "yvar", "fe",
    "weights", "ssc"
  ))
  has_intercept = "(Intercept)" %in% rownames(S)
  x_names_full = c(if (has_intercept) "(Intercept)", x_all_names)
  z_names_full = c(if (has_intercept) "(Intercept)", z_all_names)
  fit = fit_2sls(S, yvar, x_names_full, z_names_full)
  betahat = fit[["coef"]]
  rss = fit[["rss"]]

  n_fe = length(n_fe_levels)
  df_fe = if (n_fe == 0) 0 else sum(n_fe_levels) - (n_fe - 1)
  df_res = max(n_total - length(x_names_full) - df_fe, 1)
  # For ssc = "nested", exclude nested FE parameters from the CR1 K
  nested_levels = 0L
  if (vcov_type_req == "cluster" && ssc == "nested") {
    nested_levels = nested_fe_df(inputs)
  }
  n_params = length(x_names_full) + df_fe - nested_levels

  tss = moment_tss(S, yvar)

  # First stages: each endogenous regressor on the instruments
  endog = if (length(instr_names)) endog_names else character(0)
  fs_fits = lapply(endog, function(y) fit_ols(S, y, z_names_full))

  # Score pass: residuals from the structural regressors (and the first
  # stages), all scored on the instruments in one pass; fit_2sls() projects
  # the structural meat into coefficient space
  meats = meats_fn(c(list(fit), fs_fits), c(yvar, endog))
  meat = meats[[1]]
  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = if (has_intercept) "moments" else "demean",
    XtX_inv = fit[["bread"]],
    rss = rss,
    df_res = df_res,
    nobs_orig = n_total,
    n_params = n_params,
    meat = fit[["project_meat"]](meat)
  )
  # `S` and the meats are of variables shifted by `center` (see
  # center_moments()), which leaves the diagnostics below unchanged
  est = uncenter_fit(betahat, vcov_mat, center, yvar)
  betahat = est[["coef"]]
  vcov_mat = est[["vcov"]]
  attr(vcov_mat, "rss") = rss
  attr(vcov_mat, "tss") = tss

  vcov_mat = fix_multiway_vcov(vcov_mat)
  coeftable = gen_coeftable(betahat, vcov_mat, df_res)
  iv_diagnostics = compute_dbivreg_diagnostics(
    inputs = inputs,
    S = S,
    fs_fits = fs_fits,
    fs_meats = meats[-1],
    fit = fit,
    z = z_names_full,
    has_intercept = has_intercept,
    n_total = n_total,
    df_fe = df_fe,
    meat = meat,
    nested_levels = nested_levels
  )

  out = list(
    coeftable = coeftable,
    vcov = vcov_mat,
    fml = structural_fml,
    yvar = yvar,
    xvars = standardize_coef_names(x_names_full[x_names_full != "(Intercept)"]),
    fe = fe,
    weights = weights,
    query_string = query_string,
    nobs = 1L,
    nobs_orig = n_total,
    estimator = "2SLS",
    endogenous = endog_vars,
    instruments = instr_vars,
    diagnostics = iv_diagnostics,
    df_residual = df_res,
    n_fe_levels = if (n_fe > 0) n_fe_levels else NULL
  )
  # Per-FE counts by position (n_fe1, n_fe2, ...)
  for (k in seq_len(n_fe)) {
    out[[sprintf("n_fe%d", k)]] = unname(n_fe_levels[k])
  }
  out
}

#' @keywords internal
dbivreg_structural_formula = function(yvar, exog_rhs, endog_rhs, fe_rhs = NULL, env = parent.frame()) {
  rhs = paste(exog_rhs, "+", endog_rhs)
  if (!is.null(fe_rhs)) {
    rhs = paste(rhs, "|", fe_rhs)
  }
  Formula(stats::as.formula(paste(yvar, "~", rhs), env = env))
}

#' Parse a fixest-style IV formula
#'
#' Walks the call tree. Since `~` is left-associative, `y ~ x | fe | d ~ z`
#' parses as `(y ~ x | fe | d) ~ z`: the outer right-hand side holds the
#' instruments, and the inner right-hand side splits on top-level `|` into
#' the exogenous, (optional) fixed-effects and endogenous blocks.
#'
#' @keywords internal
dbivreg_parse_formula = function(fml) {
  if (inherits(fml, "Formula")) {
    fml = formula(fml)
  }
  if (!inherits(fml, "formula")) {
    stop("`fml` must be a formula.")
  }
  usage = "`y ~ x | d ~ z` or `y ~ x | fe1 + fe2 | d ~ z`"
  is_op = function(e, op) is.call(e) && identical(e[[1]], as.name(op)) && length(e) == 3L
  if (length(fml) != 3L || !is_op(fml[[2]], "~")) {
    stop("dbivreg() requires a fixest-style IV formula: ", usage, ".")
  }

  env = environment(fml)
  inner = fml[[2]]
  instr_expr = fml[[3]]
  if (is_op(instr_expr, "|")) {
    stop("The IV block must be the final pipe-separated block: ", usage, ".")
  }
  split_pipes = function(e) {
    if (is_op(e, "|")) c(split_pipes(e[[2]]), list(e[[3]])) else list(e)
  }
  blocks = split_pipes(inner[[3]])
  if (!(length(blocks) %in% c(2L, 3L))) {
    stop("dbivreg() requires a fixest-style IV formula with the IV block last: ", usage, ".")
  }

  text = function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")
  rhs = function(e) stats::as.formula(call("~", e), env = env)

  yvar = all.vars(inner[[2]])
  if (length(yvar) != 1L) {
    stop("Exactly one outcome variable required.")
  }
  check_simple_terms(text(inner[[2]]), "outcome", allow_interactions = FALSE)
  exog_expr = blocks[[1]]
  endog_expr = blocks[[length(blocks)]]
  check_simple_terms(attr(terms(rhs(exog_expr)), "term.labels"), "exogenous regressors")
  check_simple_terms(attr(terms(rhs(endog_expr)), "term.labels"), "endogenous regressors")
  check_simple_terms(attr(terms(rhs(instr_expr)), "term.labels"), "instruments")

  fe = NULL
  fe_rhs_text = NULL
  if (length(blocks) == 3L) {
    fe_rhs = rhs(blocks[[2]])
    fe_terms = attr(terms(fe_rhs), "term.labels")
    fe_vars = all.vars(fe_rhs)
    if (!length(fe_terms)) {
      stop("Fixed-effects block cannot be empty.")
    }
    if (length(fe_terms) != length(fe_vars) || !all(fe_terms %in% fe_vars)) {
      stop("Fixed effects must be specified as simple additive variable names.")
    }
    fe = unique(fe_terms)
    fe_rhs_text = text(blocks[[2]])
  }
  # With FE the intercept is absorbed, so `- 1` / `0 +` only matters without FE
  intercept = !is.null(fe) || attr(terms(rhs(exog_expr)), "intercept") == 1L

  list(
    fml = fml,
    env = env,
    yvar = yvar,
    exog_rhs = rhs(exog_expr),
    exog_rhs_text = text(exog_expr),
    exog_vars = model_vars(exog_expr),
    endog_rhs = rhs(endog_expr),
    endog_rhs_text = text(endog_expr),
    endog_vars = model_vars(endog_expr),
    instr_rhs = rhs(instr_expr),
    instr_rhs_text = text(instr_expr),
    instr_vars = model_vars(instr_expr),
    fe = fe,
    fe_rhs_text = fe_rhs_text,
    intercept = intercept
  )
}

#' Expand the right-hand side of the structural formula into SQL
#'
#' Expands the right-hand side into SQL expressions for the design matrix,
#' including fixed effects if specified.
#' @keywords internal
dbivreg_expand_block = function(rhs_formula, conn, table, fe_vars = character(), intercept = TRUE) {
  if (is.null(fe_vars)) {
    fe_vars = character()
  }
  sql_design = sql_model_matrix(
    rhs_formula,
    conn,
    table,
    expand = "all",
    fe_vars = fe_vars,
    intercept = intercept
  )
  if (anyDuplicated(sql_design$aliases) > 0) {
    dupes = unique(sql_design$aliases[duplicated(sql_design$aliases)])
    stop(
      "IV design matrix contains duplicate column names: ",
      paste(standardize_coef_names(dupes), collapse = ", ")
    )
  }
  list(
    sql = sql_design$select_exprs,
    names = sql_design$aliases,
    factor_levels = sql_design$factor_levels,
    level_aliases = sql_design$level_aliases,
    i_columns = sql_design[["i_columns"]],
    vars = model_vars(rhs_formula),
    term_labels = attr(terms(rhs_formula), "term.labels")
  )
}

#' Give `i()` columns the same alias in every IV block
#'
#' [sql_model_matrix()] numbers `i()` aliases per call, so blocks expanded
#' separately could reuse an alias for different columns. Re-alias them by
#' their SQL instead: identical columns share an alias, which keeps the
#' name-based overlap checks between blocks working.
#' @param designs List of [dbivreg_expand_block()] results.
#' @keywords internal
dbivreg_shared_i_aliases = function(designs) {
  is_i = lapply(designs, function(d) d[["names"]] %in% d[["i_columns"]][["alias"]])
  i_sql = unique(unlist(Map(function(d, i) d[["sql"]][i], designs, is_i)))
  Map(function(d, i) {
    old = d[["names"]][i]
    new = paste0("dbreg_i", match(d[["sql"]][i], i_sql))
    d[["names"]][i] = new
    d[["i_columns"]][["alias"]] = new[match(d[["i_columns"]][["alias"]], old)]
    d
  }, designs, is_i)
}

#' @keywords internal
compute_dbivreg_diagnostics = function(
  inputs,
  S,
  fs_fits,
  fs_meats,
  fit,
  z,
  has_intercept,
  n_total,
  df_fe,
  meat,
  nested_levels = 0L
) {
  overid = compute_dbivreg_overid(inputs, S, fit, z, n_total, meat)
  list(
    first_stage_f = compute_dbivreg_first_stage_f(inputs, S, n_total, df_fe, has_intercept),
    first_stage_wald = compute_dbivreg_first_stage_wald(
      inputs = inputs,
      fs_fits = fs_fits,
      fs_meats = fs_meats,
      has_intercept = has_intercept,
      n_total = n_total,
      df_fe = df_fe,
      nested_levels = nested_levels
    ),
    overid = overid,
    sargan = if (identical(overid$test, "Sargan")) overid else NULL,
    hansen_j = if (identical(overid$test, "Hansen J")) overid else NULL
  )
}

#' @keywords internal
compute_dbivreg_first_stage_f = function(inputs, S, n_total, df_fe, has_intercept) {
  env2env(inputs, environment(), c("instr_names", "endog_names", "exog_names"))
  excluded = instr_names
  endogenous = endog_names
  if (!length(excluded) || !length(endogenous)) {
    return(NULL)
  }

  unrestricted = c(if (has_intercept) "(Intercept)", exog_names, excluded)
  restricted = c(if (has_intercept) "(Intercept)", exog_names)
  q = length(excluded)
  df2 = max(n_total - length(unrestricted) - df_fe, 1)
  out = lapply(endogenous, function(y_name) {
    rss_u = fit_ols(S, y_name, unrestricted)[["rss"]]
    rss_r = if (length(restricted)) fit_ols(S, y_name, restricted)[["rss"]] else S[y_name, y_name]
    stat = max(((rss_r - rss_u) / q) / (rss_u / df2), 0)
    list(stat = stat, p = stats::pf(stat, q, df2, lower.tail = FALSE), df1 = q, df2 = df2)
  })
  names(out) = standardize_coef_names(endogenous)
  out
}

#' @keywords internal
compute_dbivreg_first_stage_wald = function(
  inputs,
  fs_fits,
  fs_meats,
  has_intercept,
  n_total,
  df_fe,
  nested_levels = 0L
) {
  env2env(inputs, environment(), c(
    "instr_names", "endog_names", "exog_names", "vcov_type_req"
  ))
  excluded = instr_names
  endogenous = endog_names
  if (!length(excluded) || !length(endogenous)) {
    return(NULL)
  }

  unrestricted = c(if (has_intercept) "(Intercept)", exog_names, excluded)
  q = length(excluded)
  df_res = max(n_total - length(unrestricted) - df_fe, 1)
  vcov_type = vcov_type_req
  n_params = length(unrestricted) + df_fe - if (vcov_type == "cluster") nested_levels else 0L
  # (as fixest, the F test's df2 is N - K of the vcov, so excludes nested FE)
  df2 = max(n_total - n_params, 1)
  out = Map(function(fit_u, meat_u) {
    vcov_u = compute_vcov(
      vcov_type = vcov_type,
      strategy = if (has_intercept) "moments" else "demean",
      XtX_inv = fit_u[["bread"]],
      rss = fit_u[["rss"]],
      df_res = df_res,
      nobs_orig = n_total,
      n_params = n_params,
      meat = meat_u
    )
    beta_q = fit_u[["coef"]][excluded, , drop = FALSE]
    vcov_q = as.matrix(vcov_u[excluded, excluded, drop = FALSE])
    stat = tryCatch({
      if (qr(vcov_q, tol = 1e-10)$rank < q) {
        stop("first-stage covariance of the excluded instruments is singular")
      }
      max(as.numeric(Matrix::t(beta_q) %*% solve_with_fallback(vcov_q, beta_q)$betahat) / q, 0)
    }, error = function(e) dbivreg_diag_unavailable("First-stage Wald test", e))
    list(
      stat = stat,
      p = stats::pf(stat, q, df2, lower.tail = FALSE),
      df1 = q,
      df2 = df2,
      vcov = format_vcov_label(vcov_type, attr(vcov_u, "n_clusters"))
    )
  }, fs_fits, fs_meats)
  names(out) = standardize_coef_names(endogenous)
  out
}

#' @keywords internal
compute_dbivreg_overid = function(inputs, S, fit, z, n_total, meat = NULL) {
  env2env(inputs, environment(), c("instr_names", "endog_names", "vcov_type_req", "yvar"))
  df = length(instr_names) - length(endog_names)
  iid = identical(vcov_type_req, "iid")
  test_name = if (iid) "Sargan" else "Hansen J"
  na_out = list(stat = NA_real_, p = NA_real_, df = max(df, 0L), test = test_name)
  if (df <= 0 || (!iid && is.null(meat))) {
    return(na_out)
  }
  y = yvar
  x = fit[["x"]]
  # Sample moment conditions Z'e at coefficients b
  moments = function(b) S[z, y, drop = FALSE] - S[z, x, drop = FALSE] %*% b

  stat = tryCatch({
    if (iid) {
      # Sargan: Z'e (Z'Z)^-1 Z'e / sigma^2 at the 2SLS estimate
      m = moments(fit[["coef"]])
      as.numeric(Matrix::t(m) %*% solve_with_fallback(S[z, z, drop = FALSE], m)$betahat) / (fit[["rss"]] / n_total)
    } else {
      # Hansen J: minimised efficient-GMM criterion. Two-step GMM with the
      # moment covariance (meat) estimated from the 2SLS residuals.
      if (qr(meat, tol = 1e-10)$rank < ncol(meat)) {
        stop("moment covariance is singular (e.g. fewer clusters than instruments)")
      }
      W = solve_with_fallback(meat, diag(ncol(meat)))[["XtX_inv"]]
      m = moments(fit_gmm(S, y, x, z, W)[["coef"]])
      as.numeric(Matrix::t(m) %*% W %*% m)
    }
  }, error = function(e) dbivreg_diag_unavailable(paste(test_name, "test"), e))
  if (is.na(stat)) {
    return(na_out)
  }
  stat = max(stat, 0)
  list(
    stat = stat,
    p = stats::pchisq(stat, df = df, lower.tail = FALSE),
    df = df,
    test = test_name
  )
}

# Diagnostics are reported as unavailable (with a warning) rather than
# aborting an otherwise valid fit
dbivreg_diag_unavailable = function(what, e) {
  warning("[dbivreg] ", what, " unavailable: ", conditionMessage(e), call. = FALSE)
  NA_real_
}

#' Print method for `dbivreg` objects
#'
#' @param x A `dbivreg` object.
#' @param ... Additional unused arguments.
#' @export
print.dbivreg = function(x, ...) {
  ct = x[["coeftable"]]
  colnames(ct) = c("Estimate", "Std. Error", "t value", "Pr(>|t|)")

  se_type = attr(x$vcov, "type")
  n_clusters = attr(x$vcov, "n_clusters")
  se_type = format_vcov_label(se_type, n_clusters)

  if (x$strategy == "compress") {
    cat("Compressed 2SLS estimation, Dep. Var.:", x$yvar, "\n")
    cat(
      "Observations.:",
      prettyNum(x$nobs_orig, big.mark = ","),
      "(original) |",
      prettyNum(x$nobs, big.mark = ","),
      "(compressed)",
      "\n"
    )
  } else if (x$strategy == "moments") {
    cat("Moments-based 2SLS estimation, Dep. Var.:", x$yvar, "\n")
    cat("Observations.:", prettyNum(x$nobs_orig, big.mark = ","), "\n")
  } else if (x$strategy == "demean") {
    mstring = if (length(x$fe) == 1) {
      "Demeaned"
    } else if (length(x$fe) == 2) {
      "Double Demeaned"
    } else {
      "Multi-way Demeaned"
    }
    cat(mstring, "2SLS estimation, Dep. Var.:", x$yvar, "\n")
    cat("Observations.:", prettyNum(x$nobs_orig, big.mark = ","), "\n")
  }
  cat("Endogenous:", paste(x$endogenous, collapse = ", "), "\n")
  cat("Excluded instruments:", paste(x$instruments, collapse = ", "), "\n")
  cat("Standard Errors:", se_type, "\n")
  if (!is.null(x$diagnostics$first_stage_f)) {
    fst_lines = vapply(
      names(x$diagnostics$first_stage_f),
      function(nm) {
        diag = x$diagnostics$first_stage_f[[nm]]
        sprintf("%s = %.3f (p=%.3g)", nm, diag$stat, diag$p)
      },
      character(1)
    )
    cat("First-stage F:", paste(fst_lines, collapse = ", "), "\n")
  }
  if (!identical(se_type, "IID") && !is.null(x$diagnostics$first_stage_wald)) {
    wald_lines = vapply(
      names(x$diagnostics$first_stage_wald),
      function(nm) {
        diag = x$diagnostics$first_stage_wald[[nm]]
        sprintf("%s = %.3f (p=%.3g)", nm, diag$stat, diag$p)
      },
      character(1)
    )
    cat("First-stage Wald:", paste(wald_lines, collapse = ", "), "\n")
  }
  if (!is.null(x$diagnostics$overid) && is.finite(x$diagnostics$overid$stat)) {
    cat(
      paste0("Over-ID (", x$diagnostics$overid$test, "):"),
      sprintf("%.3f (p=%.3g, df=%d)", x$diagnostics$overid$stat, x$diagnostics$overid$p, x$diagnostics$overid$df),
      "\n"
    )
  }

  print_coeftable(ct, gof_vals = gof(x), has_fes = !is.null(x$fe))
  invisible(ct)
}
