# Estimation frames
#
# A frame is the CTE that both the moments pass and the score pass read from.
# Each build_*_frame() returns a list with:
#   cte_sql, cte_name  CTE text and the name of its final table
#   cols               named character: variable name -> SQL column in cte_name
#   weights_expr       SQL weight expression in cte_name (NULL if unweighted)
#   intercept          whether the frame keeps a constant (FALSE once demeaned)
#   cast               whether moments CAST columns before aggregating
#   prefix_terms       count aggregates (n_total, n_fe1, ...)
#   ap_tol             tolerance of alternating projections, if they were run
#                      (else 0): the size of the noise left in demeaned columns
#   cleanup            function dropping any temp tables the frame created
# build_base_frame() also returns base_sql, the bare SELECT behind the CTE.

# SELECT list: id columns, the outcome, aliased regressors, then any extra
# (weights, cluster) columns not already selected
frame_select = function(y, x_sql, x_names, id_cols = NULL, extra = NULL) {
  c(
    id_cols,
    y,
    sprintf("%s AS %s", x_sql, x_names),
    setdiff(unique(extra), c(id_cols, y, x_names))
  )
}

#' Untransformed estimation frame
#'
#' Selects the outcome, regressors (aliased to `x_names`), weights and cluster
#' columns into a `base` CTE.
#'
#' @param inputs Inputs environment.
#' @param x_sql,x_names SQL expressions and column names for the regressors.
#' @keywords internal
build_base_frame = function(inputs, x_sql, x_names) {
  env2env(
    inputs,
    environment(),
    c("yvar", "weights", "cluster_var", "from_statement", "conn", "intercept")
  )
  y = yvar
  sel = frame_select(y, x_sql, x_names, extra = c(weights, cluster_var))
  base_sql = paste0("SELECT ", paste(sel, collapse = ", "), " ", from_statement)
  list(
    cte_sql = paste0("WITH base AS (\n  ", base_sql, "\n)"),
    cte_name = "base",
    base_sql = base_sql,
    cols = setNames(c(y, x_names), c(y, x_names)),
    weights_expr = sql_weight_expr(weights),
    intercept = !isFALSE(intercept),
    cast = FALSE,
    prefix_terms = dialect_count(conn, alias = "n_total"),
    cleanup = function() invisible(NULL)
  )
}

#' Regressors absorbed by the fixed effects
#'
#' A regressor that the fixed effects absorb is demeaned to noise: rounding
#' (exact zeros only when the group means are exact), plus the residual of
#' alternating projections (AP) when they were used. [detect_collinearity()]
#' judges the demeaned moments alone, so it can't tell that noise from a small
#' regressor. A regressor is absorbed when its demeaned sum of squares is
#' within the noise of demeaning: per row, 1e6 epsilons of the size of its
#' values (their root mean square before demeaning), plus 10 times the AP
#' tolerance after AP. The noise is relative to the size of the values, not to
#' their variation, so a regressor whose within variation is small next to its
#' between variation is kept, as by fixest.
#'
#' @inheritParams build_base_frame
#' @param frame Demeaned frame (its `ap_tol`; see [build_demean_frame()]).
#' @param ss Demeaned sums of squares, named by `x_names`.
#' @return Names of the absorbed regressors.
#' @keywords internal
absorbed_regressors = function(inputs, frame, x_sql, x_names, ss) {
  base = build_base_frame(inputs, x_sql, x_names)
  w = if (is.null(base[["weights_expr"]])) "1.0" else base[["weights_expr"]]
  x = dialect_cast_double(inputs[["conn"]], x_names)
  sql = paste0(
    base[["cte_sql"]], "\nSELECT SUM(", w, ") AS sum_w, ",
    paste(sprintf("SUM(%s * %s * %s) AS ss%d", w, x, x, seq_along(x)), collapse = ", "), " FROM base"
  )
  raw = as.numeric(db_query(inputs[["conn"]], sql)[1, ])
  noise = (1e6 * .Machine[["double.eps"]])^2 * raw[-1] + raw[1] * (10 * frame[["ap_tol"]])^2
  x_names[which(ss[x_names] <= noise)]
}

#' Demeaned (within) estimation frame
#'
#' Sweeps out the fixed effects from the outcome and regressors, producing
#' `<var>_tilde` columns in a `demeaned` CTE. One FE and balanced, unweighted
#' two-way panels are demeaned analytically in SQL. Otherwise (3+ FE, or two
#' FE that are weighted or unbalanced) the FE are solved directly from
#' sufficient statistics ([build_fe_solver_frame()]), or by alternating
#' projections (see `dbreg.ap_solver` in [dbreg-options]), into temp tables
#' that `cleanup()` drops.
#'
#' @inheritParams build_base_frame
#' @param tag Prefix for messages, e.g. `"dbreg"`.
#' @keywords internal
build_demean_frame = function(inputs, x_sql, x_names, tag = "dbreg") {
  env2env(
    inputs,
    environment(),
    c(
      "conn", "fe", "yvar", "weights", "cluster_var", "verbose", "sql_only",
      "from_statement"
    )
  )
  y = yvar
  vars = c(y, x_names)
  w_base = sql_weight_expr(weights)

  use_ap = length(fe) > 2
  if (length(fe) == 2) {
    is_balanced = inputs[["is_balanced"]]
    if (is.null(is_balanced)) {
      is_balanced = dbreg_is_balanced_panel(inputs)
    }
    use_ap = !is.null(weights) || !isTRUE(is_balanced)
  }
  if (use_ap && sql_only) {
    stop(sprintf("[%s] sql_only is not supported for alternating projections.", tag), call. = FALSE)
  }

  # Direct solver first (R/fe_solver.R; see `dbreg.ap_solver` in
  # [dbreg-options]). AP remains the fallback.
  if (use_ap) {
    solver = getOption("dbreg.ap_solver", "auto")
    if (!(is.character(solver) && length(solver) == 1L && solver %in% c("auto", "moments", "iterative"))) {
      stop(sprintf("[%s] dbreg.ap_solver must be \"auto\", \"moments\" or \"iterative\".", tag), call. = FALSE)
    }
    backend = detect_backend(conn)
    if (solver != "iterative") {
      # Remote backends send the FE crosstabs over the network into R: under
      # "auto", cap their rows (narrow rows, and AP is the dearer fallback,
      # hence a higher default than compress_nmax; an explicit "moments" is
      # not capped, as an explicit "compress" isn't)
      max_collect = Inf
      if (solver == "auto" && backend != "duckdb") {
        max_collect = getOption("dbreg.fe_max_crosstab", 1e7)
        if (!(is.numeric(max_collect) && length(max_collect) == 1L && !is.na(max_collect) && max_collect > 0)) {
          stop(sprintf("[%s] dbreg.fe_max_crosstab must be a positive number.", tag), call. = FALSE)
        }
      }
      # A failed solve, the cap or memory falls back to AP. Other errors are
      # bugs on the tested backends; elsewhere they are more likely SQL
      # dialect gaps, so "auto" falls back with a warning asking for a report
      tested = backend %in% fe_solver_tested_backends
      fallback = function(e) {
        if (solver == "moments") stop(e)
        message(sprintf("[%s] Direct FE solver not used (%s); using alternating projections", tag, conditionMessage(e)))
        NULL
      }
      untested_failure = function(e) {
        report = fe_solver_report(conn, backend, e)
        if (solver == "moments") {
          stop(sprintf("[%s] %s", tag, report), call. = FALSE)
        }
        warning(sprintf(
          "[%s] %s\nUsing alternating projections instead. To skip the direct solver, set options(dbreg.ap_solver = \"iterative\").",
          tag, report
        ), call. = FALSE)
        NULL
      }
      direct = tryCatch(
        build_fe_solver_frame(inputs, x_sql, x_names, tag = tag, max_collect = max_collect),
        dbreg_fe_unsolved = fallback,
        error = function(e) {
          if (grepl("cannot allocate", conditionMessage(e))) {
            fallback(e)
          } else if (!tested) {
            untested_failure(e)
          } else {
            stop(e)
          }
        }
      )
      if (!is.null(direct)) {
        return(direct)
      }
    }
  }
  if (use_ap && verbose) {
    message(sprintf("[%s] Using alternating projections for FE demeaning", tag))
  }

  cleanup = function() invisible(NULL)
  if (use_ap) {
    ap_res = dbreg_alternating_projections(inputs, x_sql, x_names)
    ap_tables = c(ap_res[["table"]], ap_res[["base_table"]])
    cleanup = function() {
      backend = detect_backend(conn)
      for (tbl in ap_tables) {
        dialect_drop_table(backend, conn, tbl)
      }
    }
    cte_sql = paste0("WITH demeaned AS (SELECT * FROM ", ap_res[["table"]], ")")
    weights_expr = "__w"
  } else {
    # Analytic demeaning: subtract group means for each FE (and add back the
    # overall mean for two-way panels)
    means = function(alias, suffix, group = NULL) {
      cols = vapply(vars, function(v) sql_weighted_mean(v, w_base, paste0(v, suffix), conn), character(1))
      sprintf(
        "%s AS (SELECT %s FROM base%s)",
        alias,
        paste(c(group, cols), collapse = ", "),
        if (is.null(group)) "" else paste0(" GROUP BY ", group)
      )
    }
    if (length(fe) == 1) {
      mean_ctes = means("group_means", "_mean", fe[1])
      tilde = sprintf("(b.%s - gm.%s_mean) AS %s_tilde", vars, vars, vars)
      joins = sprintf("JOIN group_means gm ON b.%s = gm.%s", fe[1], fe[1])
    } else {
      mean_ctes = c(
        means("unit_means", "_u", fe[1]),
        means("time_means", "_t", fe[2]),
        means("overall", "_o")
      )
      tilde = sprintf("(b.%s - um.%s_u - tm.%s_t + o.%s_o) AS %s_tilde", vars, vars, vars, vars, vars)
      joins = c(
        sprintf("JOIN unit_means um ON b.%s = um.%s", fe[1], fe[1]),
        sprintf("JOIN time_means tm ON b.%s = tm.%s", fe[2], fe[2]),
        "CROSS JOIN overall o"
      )
    }
    passthrough = c(
      if (!is.null(weights)) sprintf("b.%s AS weights", weights),
      if (!is.null(cluster_var) && !cluster_var %in% fe) sprintf("b.%s AS %s", cluster_var, cluster_var)
    )
    sel = frame_select(y, x_sql, x_names, id_cols = fe, extra = c(weights, cluster_var))
    cte_sql = paste0(
      "WITH base AS (\n  SELECT ", paste(sel, collapse = ", "), " ", from_statement, "\n),\n",
      paste(mean_ctes, collapse = ",\n"), ",\n",
      "demeaned AS (\n  SELECT ", paste(c(paste0("b.", fe), tilde, passthrough), collapse = ",\n    "),
      "\n  FROM base b\n  ", paste(joins, collapse = "\n  "), "\n)"
    )
    weights_expr = if (is.null(weights)) NULL else sql_weight_expr("weights")
  }

  list(
    cte_sql = cte_sql,
    cte_name = "demeaned",
    cols = setNames(paste0(vars, "_tilde"), vars),
    weights_expr = weights_expr,
    intercept = FALSE,
    cast = TRUE,
    prefix_terms = c(
      dialect_count(conn, alias = "n_total"),
      vapply(seq_along(fe), function(k) dialect_count(conn, fe[k], distinct = TRUE, alias = sprintf("n_fe%d", k)), character(1))
    ),
    ap_tol = if (use_ap) getOption("dbreg.ap_tol", 1e-10) else 0,
    cleanup = cleanup
  )
}

#' Moments query over an estimation frame
#'
#' Appends the cross-moment aggregates for `y` and `x` (names in `frame$cols`)
#' to the frame's CTE. Read the result back with [cross_moments()].
#'
#' @param frame Result of a `build_*_frame()` function.
#' @param y,x Outcome and regressor names.
#' @param conn Database connection (for the cast type).
#' @keywords internal
frame_moments_sql = function(frame, y, x, conn) {
  col = function(v) {
    sql = unname(frame[["cols"]][v])
    if (frame[["cast"]]) dialect_cast_double(conn, sql) else sql
  }
  terms = build_weighted_moment_terms(
    y_sql = col(y),
    x_sql = col(x),
    weights_expr = frame[["weights_expr"]],
    intercept = frame[["intercept"]],
    prefix_terms = frame[["prefix_terms"]],
    count = dialect_count(conn)
  )
  paste0(
    frame[["cte_sql"]], ",\nmoments AS (\n  SELECT\n    ",
    paste(terms, collapse = ",\n    "),
    "\n  FROM ", frame[["cte_name"]], "\n)\nSELECT * FROM moments"
  )
}

# Cross-moments by factor cells
#
# With factor regressors (or i() terms), every design column is a function of
# the categorical variables (the "cell" of a row) times a product of numeric
# variables: a dummy is c(cell), i(f, x) is c(cell) * x. Expanding the dummies
# makes the moments pass sum p^2 / 2 products per row, most of them zero.
# Instead, one GROUP BY over the cells sums the products of the few distinct
# numeric parts, and R assembles
#
#   (X'WX)[j, k] = sum over cells c of c_j(c) c_k(c) M_c[j, k]
#
# with M_c[j, k] the sum of w times the numeric parts of columns j and k over
# the rows of cell c. Exact (up to rounding), since c_j is constant within a
# cell. The same aggregation with weights (w e)^2 gives the HC1 meat.

#' Cross-moments by factor cells
#'
#' `factor_moments_plan()` describes the columns of the moment matrix (the
#' intercept, the regressors and the outcome), `factor_moments_sql()` writes
#' the query (one row per cell), `factor_cross_moments()` assembles the matrix
#' from its result, and `factor_meat_hc1()` returns the HC1 meat of a fit.
#'
#' @param sql_design Result of [sql_model_matrix()].
#' @param inputs Inputs environment.
#' @return `factor_moments_plan()` returns `NULL` when the rows are not
#'   aggregated by cells: no categorical variable, `data_only`,
#'   `drop_missings = FALSE` (missing values make a cell's sums differ from
#'   the row-wise ones, where a dummy's zeros are not missing), a variable
#'   that is both categorical and numeric (`i(f) + f`), or a table of cells
#'   that could exceed `getOption("dbreg.factor_moments_max", 5e7)` values
#'   (at most one cell per combination of levels or missing values, times
#'   the columns of the query; `0` turns the cells off).
#' @keywords internal
factor_moments_plan = function(sql_design, inputs) {
  env2env(inputs, environment(), c("yvar", "conn", "intercept", "data_only", "drop_missings"))
  levels = sql_design[["factor_levels"]]
  # Columns of the moment matrix: name, SQL and numeric variables of each
  const = !isFALSE(intercept)
  cols = c(if (const) "(Intercept)", sql_design[["aliases"]], yvar)
  exprs = c(if (const) "1.0", sql_design[["select_exprs"]], yvar)
  num = c(if (const) list(NULL), sql_design[["numeric_vars"]], list(yvar))
  # SQL of the numeric part of each column
  num_sql = vapply(num, function(v) {
    if (length(v)) paste(dialect_cast_double(conn, sort(v)), collapse = " * ") else "1.0"
  }, character(1))
  # Values in the table of cells: per cell, the value of each column, the
  # count and the sums over pairs of distinct numeric parts
  q = length(unique(num_sql))
  size = prod(lengths(levels) + 1) * (length(cols) + 1 + q * (q + 1) / 2)
  max_size = getOption("dbreg.factor_moments_max", 5e7)
  if (
    !length(levels) || isTRUE(data_only) || !isTRUE(drop_missings) || any(names(levels) %in% unlist(num)) ||
      !(max_size > 0) || size > max_size
  ) {
    return(NULL)
  }
  list(
    cols = cols,
    exprs = stats::setNames(exprs, cols),
    num_sql = num_sql,
    group_vars = names(levels),
    num_vars = unique(unlist(num))
  )
}

#' @rdname factor_moments_plan
#' @param plan Result of `factor_moments_plan()`.
#' @param weights_expr SQL weight of each row, or `NULL`.
factor_moments_sql = function(plan, inputs, weights_expr = sql_weight_expr(inputs[["weights"]])) {
  u = unique(plan[["num_sql"]])
  ab = which(upper.tri(diag(length(u)), diag = TRUE), arr.ind = TRUE)
  sums = sprintf("dbreg_m%d_%d", ab[, 1], ab[, 2])
  paste0(
    factor_cells_cte(plan, inputs, weights_expr, sprintf("SUM(dbreg_w * %s * %s) AS %s", u[ab[, 1]], u[ab[, 2]], sums)),
    "SELECT ", paste(sprintf("%s AS dbreg_c%d", plan[["exprs"]], seq_along(plan[["exprs"]])), collapse = ", "),
    ", dbreg_n, ", paste(sums, collapse = ", "), "\nFROM design"
  )
}

# The CTEs shared by the factor-cell queries: `base` (the cell variables, the
# numeric variables and the weight `dbreg_w` of each row), `cells` (one row per
# combination of `by` and the cell variables, with the count and `sums`) and
# `design` (the cells, with the numeric variables set to 1, so that a
# column's expression gives its value in the cell)
factor_cells_cte = function(plan, inputs, weights_expr, sums, by = NULL) {
  g = paste(unique(c(by, plan[["group_vars"]])), collapse = ", ")
  paste0(
    "WITH base AS (\n  SELECT ", paste(unique(c(by, plan[["group_vars"]], plan[["num_vars"]])), collapse = ", "), ", ",
    if (is.null(weights_expr)) "1.0" else weights_expr, " AS dbreg_w ", inputs[["from_statement"]], "\n),\n",
    "cells AS (\n  SELECT ", g, ", ", dialect_count(inputs[["conn"]], alias = "dbreg_n"), ",\n    ",
    paste(sums, collapse = ",\n    "),
    "\n  FROM base\n  GROUP BY ", g, "\n),\n",
    "design AS (\n  SELECT cells.*, ", paste(sprintf("1.0 AS %s", plan[["num_vars"]]), collapse = ", "), " FROM cells\n)\n"
  )
}

#' @rdname factor_moments_plan
#' @param cells Result of the query of `factor_moments_sql()`, read with
#'   [db_query()] (no integer64 columns).
factor_cross_moments = function(plan, cells) {
  cols = plan[["cols"]]
  key = match(plan[["num_sql"]], unique(plan[["num_sql"]]))
  # Values of the columns in the cells, by numeric part: sparse, since a cell
  # has one level of each factor
  C = lapply(seq_len(max(key)), function(a) {
    v = cells[sprintf("dbreg_c%d", which(key == a))]
    nz = lapply(v, function(x) which(x != 0))
    Matrix::sparseMatrix(
      i = unlist(nz), j = rep(seq_along(v), lengths(nz)), x = unlist(Map(`[`, v, nz)),
      dims = c(nrow(cells), length(v))
    )
  })
  S = matrix(0, length(cols), length(cols), dimnames = list(cols, cols))
  for (a in seq_along(C)) {
    for (b in seq_along(C)) {
      M = cells[[sprintf("dbreg_m%d_%d", min(a, b), max(a, b))]]
      S[key == a, key == b] = as.matrix(Matrix::crossprod(C[[a]], Matrix::Diagonal(x = M) %*% C[[b]]))
    }
  }
  S
}

#' @rdname factor_moments_plan
#' @param fit Result of [fit_ols()].
factor_meat_hc1 = function(plan, fit, inputs) {
  x = fit[["x"]]
  we = factor_weighted_resid(plan, fit, inputs)
  cells = db_query(inputs[["conn"]], factor_moments_sql(plan, inputs, paste(we, we, sep = " * ")))
  factor_cross_moments(plan, cells)[x, x, drop = FALSE]
}

#' @rdname factor_moments_plan
#' @details `factor_meat_cluster()` returns the cluster meat of a fit: the sums
#'   of `w e` times each distinct numeric part, by cluster and cell, then each
#'   cluster's scores (a column's value in the cell times its numeric part's
#'   sum), summed over the cluster's cells in SQL. Only one row per cluster is
#'   read, as in the row-wise score pass, but the rows are summed over a few
#'   numeric parts rather than over every column. `NULL` (use the row-wise
#'   pass) when the cluster variable is also a numeric variable of the design.
factor_meat_cluster = function(plan, fit, inputs) {
  env2env(inputs, environment(), c("conn", "cluster_var"))
  if (cluster_var %in% plan[["num_vars"]]) {
    return(NULL)
  }
  x = fit[["x"]]
  u = unique(plan[["num_sql"]])
  key = match(plan[["num_sql"]], u)
  names(key) = plan[["cols"]]
  sums = sprintf("SUM(dbreg_w * %s) AS dbreg_t%d", u, seq_along(u))
  scores = sprintf("SUM((%s) * dbreg_t%d) AS dbreg_s%d", plan[["exprs"]][x], key[x], seq_along(x))
  sql = paste0(
    factor_cells_cte(plan, inputs, factor_weighted_resid(plan, fit, inputs), sums, by = cluster_var),
    "SELECT ", paste(scores, collapse = ", "), "\nFROM design\nGROUP BY ", cluster_var
  )
  res = db_query(conn, sql)
  meat = crossprod(as.matrix(res[sprintf("dbreg_s%d", seq_along(x))]))
  dimnames(meat) = list(x, x)
  attr(meat, "n_clusters") = nrow(res)
  meat
}

# SQL of w e, the weighted residual of each row
factor_weighted_resid = function(plan, fit, inputs) {
  env2env(inputs, environment(), c("conn", "yvar", "weights"))
  x = fit[["x"]]
  b = fit[["coef"]][, 1]
  slopes = setdiff(x, "(Intercept)")
  xb = sql_linear_predictor(unname(plan[["exprs"]][slopes]), b[slopes], if ("(Intercept)" %in% x) b[["(Intercept)"]])
  paste(c(sql_weight_expr(weights), dialect_cast_double(conn, sprintf("(%s - %s)", yvar, xb))), collapse = " * ")
}
