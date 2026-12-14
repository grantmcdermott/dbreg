# Strategy execution functions for dbreg
# Each function takes an inputs environment and returns a result list.

#' Execute moments strategy (no fixed effects)
#' @keywords internal
execute_moments_strategy = function(inputs) {
  env2env(
    inputs,
    environment(), c(
      "from_statement", "conn", "sql_only", "verbose",
      "data_only", "vcov_type_req", "fml", "fe", "intercept", "xvars", "yvar",
      "weights", "compression_ratio_est"
    )
  )
  # Get SQL expressions for design matrix terms
  # For interactions/factors, this expands to CASE WHEN expressions
  # Expand factors and interactions to SQL expressions (numeric terms pass
  # through unchanged)
  table_ref = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
  sql_design = sql_model_matrix(
    fml,
    conn,
    table_ref,
    expand = "all",
    fe_vars = fe,
    intercept = intercept
  )
  xvars_sql = sql_design[["select_exprs"]]
  xvar_names = sql_design[["aliases"]]
  register_factor_display(inputs, sql_design[["factor_levels"]], sql_design[["level_aliases"]], sql_design[["i_columns"]])
  
  frame = build_base_frame(inputs, xvars_sql, xvar_names)
  # With factor regressors, the moments are aggregated by factor cells
  plan = factor_moments_plan(sql_design, inputs)
  moments_sql = if (is.null(plan)) frame_moments_sql(frame, yvar, xvar_names, conn) else factor_moments_sql(plan, inputs)

  if (sql_only) {
    return(moments_sql)
  }
  if (verbose) {
    message(if (!is.null(weights)) "[dbreg] Executing weighted moments SQL\n" else "[dbreg] Executing moments SQL\n")
  }
  moments_df = db_query(conn, moments_sql)
  if (data_only) {
    return(moments_df)
  }
  if (is.null(plan)) {
    n_total = moments_df[["n_total"]]
    S = cross_moments(moments_df, xvar_names, yvar, intercept = frame[["intercept"]])
  } else {
    n_total = sum(as.numeric(moments_df[["dbreg_n"]]))
    S = factor_cross_moments(plan, moments_df)
  }
  # Variables far from zero are centered and summed again (#97)
  centered = center_moments(inputs, frame, S, yvar, xvar_names, moments_sql, plan, moments_df)
  S = centered[["S"]]
  frame = centered[["frame"]]
  moments_sql = centered[["sql"]]
  plan = centered[["plan"]]
  vars_all = c(if (frame[["intercept"]]) "(Intercept)", xvar_names)
  p = length(vars_all)
  fit = fit_ols(S, yvar, vars_all, drop_collinear = TRUE, verbose = verbose)
  betahat = fit[["coef"]]
  p = length(fit[["x"]])
  rss = fit_rss(fit, frame, yvar, S, inputs)
  tss = moment_tss(S, yvar)
  df_res = max(n_total - p, 1)
  
  # Compute meat matrix if needed (HC1 or cluster)
  meat = if (!is.null(plan) && vcov_type_req == "hc1") {
    factor_meat_hc1(plan, fit, inputs)
  } else if (!is.null(plan) && vcov_type_req == "cluster") {
    factor_meat_cluster(plan, fit, inputs)
  }
  if (is.null(meat)) {
    meat = fit_meat(fit, frame, yvar, inputs)
  }
  
  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = "moments",
    XtX_inv = fit[["bread"]],
    rss = rss,
    df_res = df_res,
    nobs_orig = n_total,
    n_params = p,
    meat = meat
  )
  est = uncenter_fit(betahat, vcov_mat, frame[["center"]], yvar)
  betahat = est[["coef"]]
  vcov_mat = est[["vcov"]]
  attr(vcov_mat, "rss") = rss
  attr(vcov_mat, "tss") = tss

  vcov_mat = fix_multiway_vcov(vcov_mat)
  coeftable = gen_coeftable(betahat, vcov_mat, df_res)

  list(
    coeftable = coeftable,
    vcov = vcov_mat,
    fml = fml,
    yvar = yvar,
    xvars = standardize_coef_names(xvars),
    fe = NULL,
    weights = weights,
    query_string = moments_sql,
    nobs = 1L,
    nobs_orig = n_total,
    strategy = "moments",
    compression_ratio_est = compression_ratio_est,
    df_residual = df_res,
    collin.var = standardize_coef_names(fit[["dropped"]])
  )
}

#' Execute demean strategy (1+ fixed effects)
#' 
#' Double demeaning / within estimator. Gives identical coefficients to 
#' fixed effects regression.
#' 
#' @keywords internal
execute_demean_strategy = function(inputs) {
  env2env(
    inputs,
    environment(),
    c(
      "from_statement", "conn", "sql_only", "data_only",
      "vcov_type_req", "fml", "fe", "xvars", "yvar", "verbose", "weights",
      "compression_ratio_est"
    )
  )
  # Expand factors and interactions to SQL expressions (numeric terms pass
  # through unchanged)
  table_ref = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
  sql_design = sql_model_matrix(
    fml,
    conn,
    table_ref,
    expand = "all",
    fe_vars = fe
  )
  xvars_sql = sql_design[["select_exprs"]]
  xvar_names = sql_design[["aliases"]]
  register_factor_display(inputs, sql_design[["factor_levels"]], sql_design[["level_aliases"]], sql_design[["i_columns"]])
  
  frame = build_demean_frame(inputs, xvars_sql, xvar_names)
  on.exit(frame[["cleanup"]](), add = TRUE)
  demean_sql = frame_moments_sql(frame, yvar, xvar_names, conn)
  if (sql_only) {
    return(demean_sql)
  }

  # Execute SQL and build matrices
  if (verbose) {
    message(if (!is.null(weights)) "[dbreg] Executing weighted demean SQL\n" else "[dbreg] Executing demean SQL\n")
  }
  demean_df = db_query(conn, demean_sql)
  if (data_only) {
    return(demean_df)
  }
  n_total = demean_df[["n_total"]]
  n_fe_levels = vapply(seq_along(fe), function(k) {
    val = demean_df[[sprintf("n_fe%d", k)]]
    if (is.null(val)) 1L else as.integer(val)
  }, integer(1))

  S = cross_moments(demean_df, xvar_names, yvar, intercept = FALSE)
  # Regressors absorbed by the fixed effects, demeaned to noise
  absorbed = absorbed_regressors(inputs, frame, xvars_sql, xvar_names, diag(S))
  if (length(absorbed) == length(xvar_names)) {
    stop("[dbreg] All regressors are absorbed by the fixed effects: ", paste(absorbed, collapse = ", "), ".", call. = FALSE)
  }
  if (verbose && length(absorbed)) {
    message(sprintf("[dbreg] %d variable(s) absorbed by the fixed effects: %s", length(absorbed), paste(absorbed, collapse = ", ")))
  }
  fit = fit_ols(S, yvar, setdiff(xvar_names, absorbed), drop_collinear = TRUE, verbose = verbose)
  betahat = fit[["coef"]]
  xvar_names_kept = fit[["x"]]
  collin_vars = intersect(xvar_names, c(absorbed, fit[["dropped"]]))
  p_kept = length(xvar_names_kept)
  rss = fit[["rss"]]
  n_fe = length(fe)
  df_fe = sum(n_fe_levels) - (n_fe - 1)
  df_res = max(n_total - p_kept - df_fe, 1)
  
  # Compute meat matrix if needed (HC1 or cluster)
  meat = fit_meat(fit, frame, yvar, inputs)
  n_params_cluster = p_kept + df_fe - nested_fe_df(inputs, n_fe_levels)  # K for CR1
  
  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = "demean",
    XtX_inv = fit[["bread"]],
    rss = rss,
    df_res = df_res,
    nobs_orig = n_total,
    n_params = n_params_cluster,
    meat = meat
  )
  attr(vcov_mat, "rss") = rss
  attr(vcov_mat, "tss") = moment_tss(S, yvar)
  attr(vcov_mat, "within_df") = n_total - df_fe  # TSS is of demeaned y

  vcov_mat = fix_multiway_vcov(vcov_mat)
  coeftable = gen_coeftable(betahat, vcov_mat, df_res)

  list(
    coeftable = coeftable,
    vcov = vcov_mat,
    fml = fml,
    yvar = yvar,
    xvars = standardize_coef_names(xvar_names_kept),
    collin.var = standardize_coef_names(collin_vars),
    fe = fe,
    weights = weights,
    query_string = demean_sql,
    nobs = 1L,
    nobs_orig = n_total,
    strategy = "demean",
    compression_ratio_est = compression_ratio_est,
    df_residual = df_res,
    n_fe_levels = n_fe_levels
  )
}

#' Execute true Mundlak/CRE strategy
#'
#' Regresses Y on X plus group means of X for each fixed effect.
#' Y is NOT demeaned - predictions are on the original scale.
#'
#' @keywords internal
execute_mundlak_strategy = function(inputs) {
  env2env(
    inputs,
    environment(), c(
      "from_statement", "conn", "cluster_var", "sql_only",
      "verbose", "data_only", "vcov_type_req", "yvar", "fe", "fml", "xvars",
      "weights", "compression_ratio_est"
    )
  )
  n_fe = length(fe)

  if (n_fe == 0) {
    stop("mundlak strategy requires at least one fixed effect")
  }

  # Expand factors and interactions to SQL expressions (numeric terms pass
  # through unchanged)
  table_ref = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
  sql_design = sql_model_matrix(
    fml,
    conn,
    table_ref,
    expand = "all",
    fe_vars = fe
  )
  xvars_sql = sql_design[["select_exprs"]]
  xvar_names = sql_design[["aliases"]]
  register_factor_display(inputs, sql_design[["factor_levels"]], sql_design[["level_aliases"]], sql_design[["i_columns"]])
  
  weights_expr_base = sql_weight_expr(weights)
  weights_expr_aug = if (is.null(weights)) NULL else sql_weight_expr("weights")


  # Build base CTE with expanded columns AND original xvars (for group means)
  base_select = c(fe, yvar, xvars)
  for (i in seq_along(xvar_names)) {
    # Only add expanded terms that aren't already in original xvars
    if (!xvar_names[i] %in% xvars) {
      base_select = c(base_select, sprintf("%s AS %s", xvars_sql[i], xvar_names[i]))
    }
  }
  if (!is.null(weights) && !weights %in% c(fe, yvar, xvars, xvar_names)) {
    base_select = c(base_select, weights)
  }
  base_select = c(base_select, setdiff(cluster_var, c(fe, yvar, xvars, xvar_names, weights)))

  # Group means of every regressor column (incl. factor dummies and
  # interactions), one set per FE. Anything less isn't FE-equivalent (#77).
  # Means get opaque internal names, with display names registered below.
  cte_parts = character(0)
  join_parts = character(0)
  aug_bar_parts = character(0)
  xbar_all = character(0)
  for (k in seq_along(fe)) {
    fe_k = fe[k]
    xbar_k = if (length(xvar_names)) sprintf("dbreg_bar%d_%d", k, seq_along(xvar_names)) else character(0)
    xbar_all = c(xbar_all, xbar_k)
    means_cols = vapply(
      seq_along(xvar_names),
      function(i) sql_weighted_mean(xvar_names[i], weights_expr_base, xbar_k[i], conn),
      character(1)
    )
    cte_parts = c(cte_parts, if (length(means_cols)) {
      sprintf("fe%d_means AS (SELECT %s, %s FROM base GROUP BY %s)", k, fe_k, paste(means_cols, collapse = ", "), fe_k)
    } else {
      sprintf("fe%d_means AS (SELECT DISTINCT %s FROM base)", k, fe_k)
    })
    join_parts = c(join_parts, sprintf("JOIN fe%d_means m%d ON b.%s = m%d.%s", k, k, fe_k, k, fe_k))
    aug_bar_parts = c(aug_bar_parts, paste0("m", k, ".", xbar_k))
  }

  # Select columns for augmented table (include FE for counting)
  aug_select_parts = c(sprintf("b.%s", fe), sprintf("b.%s", yvar), sprintf("b.%s", xvar_names))
  cl_pass = setdiff(cluster_var, c(fe, yvar, xvar_names))
  aug_select_parts = c(aug_select_parts, sprintf("b.%s AS %s", cl_pass, cl_pass))
  if (!is.null(weights)) {
    aug_select_parts = c(aug_select_parts, sprintf("b.%s AS weights", weights))
  }
  aug_select = paste(c(aug_select_parts, aug_bar_parts), collapse = ", ")

  # Display names for the means: "<coef name>_bar_<fe>"
  map = inputs[["name_map"]]
  coef_map = map
  is_var = names(coef_map) %in% names(inputs[["source_map"]])
  coef_map[is_var] = coef_var_name(coef_map[is_var])
  term_display = standardize_coef_names(restore_names(xvar_names, coef_map))
  fe_display = restore_names(fe, map)
  mundlak_means = data.frame(
    term = rep(term_display, length(fe)),
    fe = rep(fe_display, each = length(xvar_names)),
    name = paste0(rep(term_display, length(fe)), "_bar_", rep(fe_display, each = length(xvar_names)))
  )
  inputs[["name_map"]] = c(map, setNames(mundlak_means[["name"]], xbar_all))

  # Regressors before means, so collinearity (e.g. a regressor that's constant
  # within groups) drops the mean and keeps the regressor, as in CRE
  all_regressors = c(xvar_names, xbar_all)

  frame = list(
    cte_sql = paste0(
      "WITH base AS (SELECT ", paste(base_select, collapse = ", "), " ", from_statement, "),\n",
      paste(cte_parts, collapse = ",\n"), ",\n",
      "augmented AS (SELECT ", aug_select, " FROM base b ", paste(join_parts, collapse = " "), ")"
    ),
    cte_name = "augmented",
    cols = setNames(c(yvar, all_regressors), c(yvar, all_regressors)),
    weights_expr = weights_expr_aug,
    intercept = TRUE,
    cast = TRUE,
    prefix_terms = c(
      dialect_count(conn, alias = "n_total"),
      if (n_fe >= 1) dialect_count(conn, fe[1], distinct = TRUE, alias = "n_fe1") else "1 AS n_fe1",
      if (n_fe >= 2) dialect_count(conn, fe[2], distinct = TRUE, alias = "n_fe2") else "1 AS n_fe2"
    )
  )
  mundlak_sql = frame_moments_sql(frame, yvar, all_regressors, conn)

  if (sql_only) {
    return(mundlak_sql)
  }

  if (verbose) {
    message(if (!is.null(weights)) "[dbreg] Executing weighted mundlak SQL\n" else "[dbreg] Executing mundlak SQL\n")
  }
  mundlak_df = db_query(conn, mundlak_sql)
  if (data_only) {
    return(mundlak_df)
  }

  n_total = mundlak_df[["n_total"]]
  n_fe1 = mundlak_df[["n_fe1"]]
  n_fe2 = mundlak_df[["n_fe2"]]

  S = cross_moments(mundlak_df, all_regressors, yvar)
  # Variables far from zero are centered and summed again (#97)
  centered = center_moments(inputs, frame, S, yvar, all_regressors, mundlak_sql)
  S = centered[["S"]]
  frame = centered[["frame"]]
  mundlak_sql = centered[["sql"]]
  vars_all = c("(Intercept)", all_regressors)
  p = length(vars_all)
  fit = fit_ols(S, yvar, vars_all, drop_collinear = TRUE, verbose = verbose)
  betahat = fit[["coef"]]
  p = length(fit[["x"]])
  rss = fit[["rss"]]
  tss = moment_tss(S, yvar)
  df_res = max(n_total - p, 1)

  # Compute meat matrix if needed (HC1 or cluster)
  meat = fit_meat(fit, frame, yvar, inputs)

  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = "mundlak",
    XtX_inv = fit[["bread"]],
    rss = rss,
    df_res = df_res,
    nobs_orig = n_total,
    n_params = p,
    meat = meat
  )
  est = uncenter_fit(betahat, vcov_mat, frame[["center"]], yvar)
  betahat = est[["coef"]]
  vcov_mat = est[["vcov"]]
  attr(vcov_mat, "rss") = rss
  attr(vcov_mat, "tss") = tss

  vcov_mat = fix_multiway_vcov(vcov_mat)
  coeftable = gen_coeftable(betahat, vcov_mat, df_res)

  list(
    coeftable = coeftable,
    vcov = vcov_mat,
    fml = fml,
    yvar = yvar,
    xvars = standardize_coef_names(xvar_names),
    collin.var = fit[["dropped"]],
    fe = fe,
    weights = weights,
    query_string = mundlak_sql,
    nobs = 1L,
    nobs_orig = n_total,
    strategy = "mundlak",
    compression_ratio_est = compression_ratio_est,
    df_residual = df_res,
    mundlak_means = mundlak_means,
    n_fe1 = n_fe1,
    n_fe2 = n_fe2
  )
}

#' Execute compress strategy (groupby compression)
#' @keywords internal
execute_compress_strategy = function(inputs) {
  env2env(
    inputs,
    environment(),
    c(
      "has_interactions", "conn", "sql_only", "data_only", "vcov_type_req",
      "fml", "fe", "xvars", "weights", "yvar", "verbose", "intercept",
      "compression_ratio_est"
    )
  )
  from_statement = inputs[["from_statement"]]
  # catch for sampled (limited) queries
  if (grepl("LIMIT\\s+\\d+\\s*$", from_statement, ignore.case = TRUE)) {
    from_statement = glue("FROM (SELECT * {from_statement})")
  }

  # Handle interactions: expand to SQL expressions
  if (isTRUE(has_interactions)) {
    # Extract table name from FROM statement for sql_model_matrix
    table_ref = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
    
    # Get SQL expansions for RHS terms (expand interactions only, keep main effects as-is)
    sql_design = sql_model_matrix(
      fml,
      conn,
      table_ref,
      expand = "interactions",
      fe_vars = fe,
      intercept = intercept
    )
    
    # Build SELECT expressions with aliases
    select_exprs = paste0(sql_design[["select_exprs"]], " AS ", sql_design[["aliases"]])
    xvars_sql = paste(select_exprs, collapse = ", ")
    xvar_names = sql_design[["aliases"]]
    register_factor_display(inputs, sql_design[["factor_levels"]], sql_design[["level_aliases"]], sql_design[["i_columns"]])
  } else {
    xvars_sql = paste(xvars, collapse = ", ")
    xvar_names = xvars
  }
  
  weights_expr = sql_weight_expr(weights)
  # FE columns (no expansion needed - used for grouping)
  fe_sql = if (length(fe)) paste(fe, collapse = ", ") else NULL
  
  # Combined columns for SELECT and GROUP BY
  all_cols_sql = if (!is.null(fe_sql)) paste(xvars_sql, fe_sql, sep = ", ") else xvars_sql
  group_cols = if (!is.null(fe_sql)) c(xvar_names, fe) else xvar_names
  group_cols_sql = paste(group_cols, collapse = ", ")
  # Outcome cast to double: SUM() of an integer column is an integer, and
  # dbreg_sum_wy / dbreg_sum_w below would truncate on Postgres, SQL Server
  # and SQLite. Internal columns carry the dbreg_ prefix so they can't collide
  # with the grouping (user) columns
  compress_sql = function(y_sql) {
    moment_terms = build_weighted_moment_terms(
      y_sql = y_sql,
      weights_expr = weights_expr,
      prefix_terms = dialect_count(conn, alias = "dbreg_n"),
      include_w_sq = TRUE,
      count = dialect_count(conn),
      prefix = "dbreg_"
    )
    paste0(
      "WITH cte AS (\n    SELECT\n        ",
      all_cols_sql,
      ",\n        ",
      paste(moment_terms, collapse = ",\n        "),
      "\n    ",
      from_statement,
      "\n    GROUP BY ",
      group_cols_sql,
      "\n    )\n    SELECT\n    *,\n    dbreg_sum_wy / dbreg_sum_w AS dbreg_mean_y,\n    sqrt(dbreg_sum_w) AS dbreg_wts,\n",
      # Cell ids, reproducible in later queries (see compute_meat_cluster_compress_sql())
      "    ROW_NUMBER() OVER (ORDER BY ", group_cols_sql, ") AS dbreg_cell\n    FROM cte"
    )
  }
  query_string = compress_sql(dialect_cast_double(conn, yvar))

  if (sql_only) {
    return(query_string)
  }
  if (verbose) {
    message(if (!is.null(weights)) "[dbreg] Executing weighted compress strategy SQL\n" else "[dbreg] Executing compress strategy SQL\n")
  }
  compressed_dat = db_query(conn, query_string, keys = group_cols)
  nobs_orig = sum(compressed_dat[["dbreg_n"]])
  nobs_comp = nrow(compressed_dat)
  compression_ratio = nobs_comp / max(nobs_orig, 1)

  if (verbose && compression_ratio > 0.8) {
    warning(paste0(
      sprintf(
        "[dbreg] compression ineffective (%.1f%% of original rows). ",
        100 * compression_ratio
      ),
      sprintf("Consider strategy = '%s'.", if (length(fe)) "demean" else "moments")
    ))
  }

  if (data_only) {
    compressed_dat[["dbreg_cell"]] = NULL
    return(prepare_model_data(compressed_dat, character(), fe))
  }

  design_vars = if (isTRUE(has_interactions)) xvar_names else xvars
  model_data = prepare_model_data(compressed_dat, design_vars, fe)
  # Factor dummies (incl. FE) built in R are named after their (safe) variable
  # and level; register display names for them
  is_cat = vapply(c(design_vars, fe), function(v) {
    v %in% names(model_data) && (is.factor(model_data[[v]]) || is.character(model_data[[v]]))
  }, logical(1))
  register_factor_display(inputs, lapply(setNames(nm = c(design_vars, fe)[is_cat]), function(v) unique(model_data[[v]])))
  X = sparse.model.matrix(
    reformulate(c(design_vars, fe), intercept = intercept),
    model_data
  )
  if (ncol(X) == 0) {
    stop("Design matrix has zero columns.")
  }
  term_labels = c("(Intercept)", attr(terms(reformulate(c(design_vars, fe))), "term.labels"))
  fe_cols = colnames(X)[term_labels[attr(X, "assign") + 1] %in% fe]
  # FE dummies first, so that the collinearity check drops a regressor the FE
  # absorb rather than a dummy, as demean and fixest do (the formula's column
  # order is restored after the solve)
  x_cols = colnames(X)
  if (length(fe)) X = X[, order(!x_cols %in% c("(Intercept)", fe_cols)), drop = FALSE]
  # Variables far from zero are centered (#97): the regressors here, and the
  # outcome in a second pass over the data. The fit is on the shifted
  # variables until uncenter_fit().
  has_const = "(Intercept)" %in% colnames(X)
  centered = center_design(X, compressed_dat[["dbreg_sum_w"]])
  X = centered[["X"]]
  center = centered[["center"]]
  y_center = 0
  centered = center_compressed_y(inputs, compressed_dat, compress_sql, group_cols)
  if (!is.null(centered[["center"]])) {
    compressed_dat = centered[["dat"]]
    query_string = centered[["sql"]]
    y_center = centered[["center"]][[yvar]]
    if (has_const) {
      center = c(center, centered[["center"]])
    }
  }
  # The cells now hold the sums of the shifted outcome. Without a constant to
  # absorb the shift, the outcome itself is fitted.
  Y = compressed_dat[["dbreg_mean_y"]] + if (has_const) 0 else y_center
  wts = compressed_dat[["dbreg_wts"]]
  Xw = X * wts
  Yw = Y * wts
  XtX = crossprod(Xw)
  XtY = crossprod(Xw, Yw)

  # Detect and handle collinearity
  collin = detect_collinearity(XtX, XtY, verbose = verbose)
  XtX = collin[["XtX"]]
  XtY = collin[["Xty"]]
  collin_vars = collin[["drop_names"]]
  if (collin[["collinear"]]) {
    keep_idx = match(collin[["keep_names"]], colnames(X))
    X = X[, keep_idx, drop = FALSE]
  }

  solve_result = solve_with_fallback(XtX, XtY, collin[["chol"]])
  betahat = solve_result[["betahat"]]
  XtX_inv = solve_result[["XtX_inv"]]
  if (is.null(dim(betahat))) {
    betahat = matrix(betahat, ncol = 1)
  }
  rownames(betahat) = colnames(X)
  if (length(fe)) {
    o = order(match(colnames(X), x_cols))
    X = X[, o, drop = FALSE]
    betahat = betahat[o, , drop = FALSE]
    XtX_inv = XtX_inv[o, o, drop = FALSE]
  }
  # Fitted values of the shifted outcome
  yhat = as.numeric(X %*% betahat) - if (has_const) 0 else y_center

  sum_w = compressed_dat[["dbreg_sum_w"]]
  sum_wy = compressed_dat[["dbreg_sum_wy"]]
  sum_wy_sq = compressed_dat[["dbreg_sum_wy_sq"]]
  rss_g = sum_wy_sq - 2 * yhat * sum_wy + sum_w * (yhat^2)
  rss_total = sum(rss_g)
  # Parameters as fixest and the demean strategy count them (fixest's
  # K.exact = FALSE): the kept slopes plus sum(levels) - (n_fe - 1) for the
  # FE and intercept, however many FE dummies were dropped as collinear
  fe_levels = vapply(fe, function(f) length(unique(model_data[[f]])), numeric(1))
  n_params = if (length(fe)) {
    sum(!colnames(X) %in% c(fe_cols, "(Intercept)")) + sum(fe_levels) - (length(fe) - 1)
  } else {
    ncol(X)
  }
  df_res = max(nobs_orig - n_params, 1)

  # Calculate TSS for R2
  sum_wy_total = sum(compressed_dat[["dbreg_sum_wy"]])
  sum_wy_sq_total = sum(compressed_dat[["dbreg_sum_wy_sq"]])
  sum_w_total = sum(compressed_dat[["dbreg_sum_w"]])
  tss = sum_wy_sq_total - (sum_wy_total^2 / sum_w_total)
  
  # For clustered SEs, need to query cluster-by-cell stats
  meat = NULL
  n_params_cluster = n_params - nested_fe_df(inputs, fe_levels, from_statement)  # K for CR1
  if (vcov_type_req == "hc1" && !is.null(weights)) {
    sum_w2 = compressed_dat[["dbreg_sum_w2"]]
    sum_w2y = compressed_dat[["dbreg_sum_w2y"]]
    sum_w2y_sq = compressed_dat[["dbreg_sum_w2y_sq"]]
    rss_g_w2 = sum_w2y_sq - 2 * yhat * sum_w2y + sum_w2 * (yhat^2)
    meat = crossprod(X, Diagonal(x = as.numeric(rss_g_w2)) %*% X)
  }
  if (vcov_type_req == "cluster") {
    # Cells are keyed on the expanded columns, so expose them (and only the
    # other columns the query needs) to it
    cells_from = if (isTRUE(has_interactions)) {
      cols = setdiff(unique(c(inputs[["cluster_var"]], yvar, weights, fe)), xvar_names)
      paste0("FROM (SELECT ", paste(c(cols, xvars_sql), collapse = ", "), " ", from_statement, ") AS dbreg_cells")
    } else {
      from_statement
    }
    # Many clusters but few cells: sum the scores by cluster in the database
    # instead of fetching one row per cluster and cell
    meat = if (use_cluster_sql(nrow(compressed_dat), ncol(X), inputs)) {
      compute_meat_cluster_compress_sql(inputs, cells_from, group_cols, compressed_dat[["dbreg_cell"]], X, list(yhat), y_shift = y_center)[[1]]
    } else {
      compute_meat_cluster_compress(inputs, cells_from, group_cols, compressed_dat, X, yhat, y_shift = y_center)
    }
  }
  
  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = "compress",
    XtX_inv = XtX_inv,
    rss = rss_total,
    df_res = df_res,
    nobs_orig = nobs_orig,
    n_params = n_params_cluster,
    X = X,
    rss_g = rss_g,
    meat = meat
  )
  est = uncenter_fit(betahat, vcov_mat, center, yvar)
  betahat = est[["coef"]]
  vcov_mat = est[["vcov"]]
  attr(vcov_mat, "rss") = rss_total
  attr(vcov_mat, "tss") = tss

  # Coefficient names for xvars (excluding intercept and FE dummies)
  # Match coefficients that start with any design_var name
  all_coef_names = standardize_coef_names(rownames(betahat))
  design_pattern = paste0("^(", paste(standardize_coef_names(design_vars), collapse = "|"), ")")
  is_coef = all_coef_names != "(Intercept)" & grepl(design_pattern, all_coef_names)
  coef_names = all_coef_names[is_coef]
  vcov_mat = fix_multiway_vcov(vcov_mat, if (length(fe)) is_coef else TRUE)
  coeftable = gen_coeftable(betahat, vcov_mat, df_res)

  return(
    list(
      coeftable = coeftable,
      data = model_data,
      vcov = vcov_mat,
      fml = fml,
      yvar = yvar,
      xvars = standardize_coef_names(xvars),
      collin.var = standardize_coef_names(collin_vars),
      coef_names = coef_names,
      fe = fe,
      weights = weights,
      query_string = query_string,
      nobs = nobs_comp,
      nobs_orig = nobs_orig,
      strategy = "compress",
      compression_ratio = compression_ratio,
      compression_ratio_est = compression_ratio_est,
      df_residual = df_res
    )
  )
}

#' Degrees of freedom of FE nested in the clusters
#'
#' Under `ssc = "nested"` with clustered SEs, the FE parameters left out of K
#' for the CR1 correction, as fixest's default `K.fixef = "nonnested"`: the
#' levels less one, summed over the FE nested in a cluster dimension (each FE
#' value in a single cluster; in an interacted one, `a^b`, in a single value
#' of each variable). As fixest, an FE that is itself a cluster dimension is
#' nested without a check, and if every cluster dimension is an FE the other
#' FE are not checked. The rest are checked in one scan, which groups the
#' rows by the FE and cluster columns.
#'
#' @param fe_levels Number of levels of each FE, in the order of `fe`.
#' @return 0 unless `ssc = "nested"` with clustered SEs.
#' @keywords internal
nested_fe_df = function(inputs, fe_levels, from_statement = inputs[["from_statement"]]) {
  env2env(inputs, environment(), c("conn", "fe", "cluster_var", "cluster_dims", "ssc", "vcov_type_req"))
  if (!identical(vcov_type_req, "cluster") || !identical(ssc, "nested") || !length(fe)) {
    return(0)
  }
  dims = vapply(cluster_dims, paste, character(1), collapse = "^")
  nested = fe %in% dims
  if (!all(nested) && !all(dims %in% fe)) {
    check = which(!nested)
    cols = paste(unique(c(fe[check], cluster_var)), collapse = ", ")
    # (FE i is nested in dimension j if none of its levels spans two clusters)
    ij = expand.grid(i = check, j = seq_along(cluster_dims))
    parts = sprintf(
      "SELECT %d AS dbreg_fe, COUNT(*) AS dbreg_bad FROM (SELECT %s FROM dbreg_nest GROUP BY %s HAVING %s) dbreg_n%d",
      ij[["i"]], fe[ij[["i"]]], fe[ij[["i"]]],
      vapply(cluster_dims[ij[["j"]]], function(d) paste(sprintf("COUNT(DISTINCT %s) > 1", d), collapse = " OR "), character(1)),
      seq_len(nrow(ij))
    )
    with = paste0("WITH dbreg_nest AS (SELECT ", cols, " FROM (SELECT * ", from_statement, ") t GROUP BY ", cols, ")\n")
    nested[check] = tryCatch({
      res = db_query_union(conn, with, parts)
      check %in% res[["dbreg_fe"]][as.numeric(res[["dbreg_bad"]]) == 0]
    }, error = function(e) {
      # Fall back to keeping the FE in K (larger, conservative SEs), but say so
      warning(
        "[dbreg] Could not check whether the fixed effects are nested in '",
        paste(cluster_var, collapse = "', '"), "' (", conditionMessage(e), "). Treating them as not nested ",
        "for the ssc = \"nested\" correction.",
        call. = FALSE
      )
      FALSE
    })
  }
  sum(pmax(fe_levels[nested] - 1, 0))
}
