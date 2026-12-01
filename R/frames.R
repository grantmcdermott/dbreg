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
