# Generalized linear models by iteratively reweighted least squares (IRLS)
#
# Each IRLS step is a weighted least squares fit of the working response z on
# the regressors, with working weights w, both SQL expressions of the linear
# predictor eta of the previous step:
#
#   mu = linkinv(eta),  w = w_prior * mu'^2 / V(mu),  z = eta + (y - mu) / mu'
#
# with mu' = dmu/deta. A step is thus the linear model on the source with z
# and w as two more columns: the frames (frames.R), fit_ols() and the score
# pass are reused as they are, with z as the outcome and w as the weights.
# X'WX and X'Wz are summed in SQL at each step; R only solves the small
# system.
#
# The state of the iterations is eta = x'b + c + FE values: the coefficients,
# a constant, and with fixed effects one small table of values per FE, keyed
# by its levels (from the FE values that the direct solver,
# build_fe_solver_frame(), leaves in tables for every column: those of z
# less those of X times the coefficients). eta is linear in the state, so
# step halving averages two states. The iterations, their convergence on the
# deviance and step halving are those of fixest::feglm().
#
# Variance: the last step's bread is (X'WX)^-1 (the expected information, as
# glm() and feglm()), and its scores w (z - x'b) x = w_prior (y - mu) mu' / V(mu) x
# are the GLM scores, so the iid, HC1 and clustered variances are those of
# the linear model. iid is scaled by the dispersion: 1 for binomial and
# Poisson; for the quasi families, the Pearson statistic over the residual
# degrees of freedom, i.e. the last step's RSS over them.

#' Family of a GLM
#'
#' @param family A family object, function or name, as for [stats::glm()].
#' @return The family object, or `NULL` for gaussian with identity link (OLS).
#' @keywords internal
glm_family = function(family) {
  if (is.character(family)) {
    family = get(family, mode = "function", envir = asNamespace("stats"))
  }
  if (is.function(family)) {
    family = family()
  }
  if (!inherits(family, "family")) {
    stop("`family` must be a family object, function or name, e.g. poisson().", call. = FALSE)
  }
  key = paste(family[["family"]], family[["link"]])
  if (key == "gaussian identity") {
    return(NULL)
  }
  supported = c(
    paste(rep(c("binomial", "quasibinomial"), each = 3), c("logit", "probit", "cloglog")),
    "poisson log", "quasipoisson log"
  )
  if (!key %in% supported) {
    stop(
      "Supported families: gaussian, binomial and quasibinomial (logit, probit or cloglog link), ",
      "poisson and quasipoisson (log link).",
      call. = FALSE
    )
  }
  family
}

# SQL of a family, as templates: mu (inverse link of {eta}), mu_eta (dmu/deta,
# of {eta} and {mu}), start (eta at glm()'s starting values, from {y} and
# the prior weights {w}), var (variance function of {mu}) and dev (unit
# deviance of {y} and {mu}); `bounds` of eta inside which mu is in (0, 1),
# up to machine epsilon (as glm()'s links). `backend` (a name or connection)
# picks the SQL of the natural logarithm (see dialect_ln())
glm_family_sql = function(family, backend) {
  eps = .Machine[["double.eps"]]
  floor_eps = function(x) sprintf("(CASE WHEN %1$s < %2$.17g THEN %2$.17g ELSE %1$s END)", x, eps)
  ln = function(x) dialect_ln(backend, x)
  logit_start = ln("({w} * {y} + 0.5) / ({w} * (1 - {y}) + 0.5)")
  link = switch(
    family[["link"]],
    logit = list(
      bounds = c(-30, 30), mu = "1 / (1 + EXP(-{eta}))", mu_eta = "{mu} * (1 - {mu})", start = logit_start
    ),
    probit = list(
      bounds = c(-1, 1) * -stats::qnorm(eps), mu = sql_pnorm("{eta}"),
      mu_eta = floor_eps("EXP(-0.5 * {eta} * {eta}) / 2.5066282746310002"),
      # (no inverse normal in SQL: the logit start, scaled to the probit one
      # for 0/1 outcomes; any start converges to the same estimates)
      start = sprintf("%.17g * %s", stats::qnorm(0.75) / stats::qlogis(0.75), logit_start)
    ),
    cloglog = list(
      bounds = c(log(-log1p(-eps)), log(-log(eps))),
      # (1 - exp(-x) by its series for small x, where it would cancel)
      mu = "CASE WHEN EXP({eta}) < 1e-3 THEN EXP({eta}) * (1 - EXP({eta}) * (0.5 - EXP({eta}) * (1.0 / 6 - EXP({eta}) / 24))) ELSE 1 - EXP(-EXP({eta})) END",
      mu_eta = floor_eps("EXP({eta} - EXP({eta}))"),
      start = ln(paste0("-", ln("({w} * (1 - {y}) + 0.5) / ({w} + 1)")))
    ),
    # (mu floored at epsilon as by glm(): otherwise mu'^2 / V(mu) = mu' * mu' / mu
    # blows up where exp() underflows)
    # (eta bounded so that EXP() stays finite: Postgres and SQL Server raise
    # an error on float overflow and underflow, where DuckDB gives Inf or 0.
    # The bound, exp(+-700), is just inside the range of a double. Below it,
    # mu is at its floor anyway; above it, the deviance is taken as
    # non-finite (`overflow`), as an overflow makes it on DuckDB, so that step
    # halving goes on. The working weight is mu itself (mu'^2 / V(mu) with
    # mu' = V(mu) = mu), not a square that would overflow first.)
    log = list(
      bounds = c(-1, 1) * (log(.Machine[["double.xmax"]]) - 10), overflow = TRUE,
      mu = floor_eps("EXP({eta})"), mu_eta = "{mu}", weight = "{mu}", start = ln("{y} + 0.1")
    )
  )
  ylogy = paste0("CASE WHEN {y} > 0 THEN {y} * ", ln("{y} / {mu}"), " ELSE 0 END")
  binomial = family[["family"]] %in% c("binomial", "quasibinomial")
  variance = if (binomial) {
    list(var = "{mu} * (1 - {mu})", dev = paste0("2 * (", ylogy, " + CASE WHEN {y} < 1 THEN (1 - {y}) * ", ln("(1 - {y}) / (1 - {mu})"), " ELSE 0 END)"))
  } else {
    list(var = "{mu}", dev = paste0("2 * (", ylogy, " - ({y} - {mu}))"))
  }
  c(link, variance, binomial = binomial)
}

# Standard normal CDF of the SQL expression `x`: Hart's rational approximation
# with a continued fraction in the tail (as in West, 2005). Relative error
# below 1e-13 for |x| < 5, about 1e-8 where the CDF is below 1e-12
sql_pnorm = function(x) {
  a = sprintf("ABS(%s)", x)
  horner = function(cf) Reduce(function(acc, k) sprintf("(%s * %s + %.17g)", acc, a, k), rev(cf)[-1], sprintf("%.17g", cf[length(cf)]))
  p = c(220.206867912376, 221.213596169931, 112.079291497871, 33.912866078383, 6.37396220353165, 0.700383064443688, 0.0352624965998911)
  q = c(440.413735824752, 793.826512519948, 637.333633378831, 296.564248779674, 86.7807322029461, 16.064177579207, 1.75566716318264, 0.0883883476483184)
  e = sprintf("EXP(-0.5 * %s * %s)", x, x)
  cfrac = sprintf("(%1$s + 1 / (%1$s + 2 / (%1$s + 3 / (%1$s + 4 / (%1$s + 0.65)))))", a)
  lower = sprintf(
    "(CASE WHEN %s < 7.0710678118654755 THEN %s * %s / %s ELSE %s / (2.5066282746310002 * %s) END)",
    a, e, horner(p), horner(q), e, cfrac
  )
  sprintf("(CASE WHEN %s < 0 THEN %s ELSE 1 - %s END)", x, lower, lower)
}

# Fill the placeholders of a template
glm_fill = function(template, ...) as.character(glue::glue_data(list(...), template))

# Source of an IRLS step: the rows of `from_statement` with the linear
# predictor `lp` (list(eta, joins): SQL in their columns and those of the
# joins), eta bounded, mu, mu' and the working response dbreg_z (less the
# offset, which the regression doesn't fit) and weights dbreg_w (`pw`: the
# prior weights)
glm_working_from = function(from_statement, fsql, lp, y, pw, offset = NULL) {
  b = fsql[["bounds"]]
  etac = if (is.null(b)) "dbreg_eta" else sprintf("CASE WHEN dbreg_eta < %1$.17g THEN %1$.17g WHEN dbreg_eta > %2$.17g THEN %2$.17g ELSE dbreg_eta END", b[1], b[2])
  paste0(
    "FROM (SELECT *, dbreg_eta", if (!is.null(offset)) paste0(" - ", offset), " + (", y, " - dbreg_mu) / dbreg_mueta AS dbreg_z, ",
    pw, " * ", if (is.null(fsql[["weight"]])) paste0("dbreg_mueta * dbreg_mueta / (", glm_fill(fsql[["var"]], mu = "dbreg_mu"), ")") else glm_fill(fsql[["weight"]], mu = "dbreg_mu"), " AS dbreg_w\n",
    "  FROM (SELECT *, ", glm_fill(fsql[["mu_eta"]], eta = "dbreg_etac", mu = "dbreg_mu"), " AS dbreg_mueta\n",
    "  FROM (SELECT *, ", glm_fill(fsql[["mu"]], eta = "dbreg_etac"), " AS dbreg_mu\n",
    "  FROM (SELECT *, ", etac, " AS dbreg_etac\n",
    "  FROM (SELECT t.*, ", lp[["eta"]], " AS dbreg_eta FROM (SELECT * ", from_statement, ") t",
    paste0("\n  ", lp[["joins"]], collapse = ""), ") e) c) m) d) g"
  )
}

# Linear predictor of a state of the iterations, list(b, c, tables): x'b + c
# + the values in `tables` (columns dbreg_key, dbreg_a) at each row's level
# of the FE `fe`, plus the offset
glm_eta = function(state, x_sql, fe = NULL, offset = NULL) {
  k = seq_along(state[["tables"]])
  list(
    eta = sql_linear_predictor(c(x_sql, sprintf("COALESCE(a%d.dbreg_a, 0)", k), offset), c(state[["b"]], rep(1, length(k) + length(offset))), state[["c"]]),
    joins = sprintf("LEFT JOIN %s a%d ON t.%s = a%d.dbreg_key", state[["tables"]], k, fe, k)
  )
}

# Drops, until none is left, the FE levels whose outcome is all 0 (or, for
# binomial, all 1): their FE would be infinite (fixest's fixef.rm =
# "perfect_fit"). The dropped levels go to tables made by `new_table()`, so
# that each round filters the rows with a small join.
glm_drop_perfect_fit = function(inputs, binomial, new_table) {
  env2env(inputs, environment(), c("conn", "fe", "yvar", "from_statement"))
  backend = detect_backend(conn)
  perfect = paste0("MAX(", yvar, ") <= 0", if (binomial) paste0(" OR MIN(", yvar, ") >= 1"))
  repeat {
    before = from_statement
    for (f in fe) {
      levels_sql = glue("SELECT {f} FROM (SELECT * {from_statement}) t GROUP BY {f} HAVING {perfect}")
      if (nrow(dbGetQuery(conn, dialect_limit(backend, levels_sql, 1)))) {
        from_statement = glue("FROM (SELECT * {from_statement}) t WHERE {f} NOT IN (SELECT {f} FROM {new_table(levels_sql)})")
      }
    }
    if (identical(before, from_statement)) {
      return(from_statement)
    }
  }
}

# Strategy of a GLM: "moments" without FE, "demean" with them
glm_strategy = function(inputs) {
  env2env(inputs, environment(), c("strategy", "fe", "sql_only", "data_only"))
  if (!strategy %in% c("auto", "moments", "demean")) {
    stop('GLMs support strategy = "auto", "moments" or "demean".', call. = FALSE)
  }
  if (sql_only || data_only) {
    stop("sql_only and data_only are not supported for GLMs.", call. = FALSE)
  }
  if (length(fe)) "demean" else "moments"
}

#' Execute a GLM by IRLS
#'
#' See the header of `R/glm.R`.
#'
#' @param inputs Inputs environment.
#' @param chosen_strategy `"moments"` (no FE) or `"demean"`.
#' @keywords internal
execute_glm_strategy = function(inputs, chosen_strategy) {
  env2env(inputs, environment(), c(
    "conn", "fml", "fe", "yvar", "xvars", "weights", "intercept", "family",
    "from_statement", "vcov_type_req", "ssc", "verbose", "offset"
  ))
  fsql = glm_family_sql(family, conn)
  pw = if (is.null(weights)) "1.0" else weights
  max_iter = getOption("dbreg.glm_max_iter", 25L)
  tol = getOption("dbreg.glm_tol", 1e-8)

  table_ref = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
  sql_design = sql_model_matrix(fml, conn, table_ref, expand = "all", fe_vars = fe, intercept = intercept)
  x_sql = sql_design[["select_exprs"]]
  x_names = sql_design[["aliases"]]
  register_factor_display(inputs, sql_design[["factor_levels"]], sql_design[["level_aliases"]], sql_design[["i_columns"]])
  vars = c(if (!length(fe) && intercept) "(Intercept)", x_names)

  # FE are demeaned by the direct solver, which leaves the FE values the
  # iterations carry (see the header). Alternating projections leave only the
  # demeaned rows, so where a linear model would fall back to them, a GLM
  # stops instead. With one FE, the solve is exact (its means) and there is
  # no crosstab, as in the analytic demeaning of a linear model: the solver
  # options don't apply.
  backend = detect_backend(conn)
  fe_opts = list(solver = "moments", backend = backend, max_collect = Inf, tested = backend %in% fe_solver_tested_backends)
  if (length(fe) > 1) {
    fe_opts = fe_solver_options(conn)
    if (fe_opts[["solver"]] == "iterative") {
      stop(
        "[dbreg] GLMs with more than one FE need the direct FE solver, but options(dbreg.ap_solver = \"iterative\") asks for alternating projections. ",
        "Set dbreg.ap_solver to \"auto\" or \"moments\".",
        call. = FALSE
      )
    }
  }
  fe_frame = function(step) {
    glm_stop = function(e) {
      stop("[dbreg] The direct FE solver, which GLMs with FE need (they have no alternating-projections fallback), failed: ", e, call. = FALSE)
    }
    tryCatch(
      build_fe_solver_frame(step, x_sql, x_names, max_collect = fe_opts[["max_collect"]]),
      dbreg_fe_unsolved = function(e) glm_stop(conditionMessage(e)),
      error = function(e) {
        glm_stop(if (fe_opts[["tested"]]) conditionMessage(e) else fe_solver_report(conn, fe_opts[["backend"]], e))
      }
    )
  }

  range_y = db_query(conn, glue("SELECT MIN({yvar}) AS lo, MAX({yvar}) AS hi {from_statement}"))
  if (range_y[["lo"]] < 0 || (fsql[["binomial"]] && range_y[["hi"]] > 1)) {
    stop(
      if (fsql[["binomial"]]) "The outcome must be between 0 and 1 for binomial families." else "The outcome must be non-negative for Poisson families.",
      call. = FALSE
    )
  }

  # Temporary tables (dropped levels, FE values of the states), dropped once
  # nothing reads them
  tabs = new.env()
  tabs[["live"]] = character(0)
  tabs[["n"]] = 0L
  seed = paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sprintf("%06d", sample.int(1e6, 1)))
  new_table = function(sql) {
    tabs[["n"]] = tabs[["n"]] + 1L
    tb = dialect_temp_name(backend, sprintf("dbreg_glm_%s_%d", seed, tabs[["n"]]))
    dialect_create_temp_table(backend, conn, tb, sql)
    tabs[["live"]] = c(tabs[["live"]], tb)
    tb
  }
  # (a detached state's upload, see state_table(), goes with it, after it)
  tabs[["uploads"]] = character(0)
  drop_tables = function(tb) {
    up = tabs[["uploads"]]
    tb = unique(c(tb, unname(up[intersect(tb, names(up))])))
    for (x in tb) dialect_drop_table(backend, conn, x)
    tabs[["live"]] = setdiff(tabs[["live"]], tb)
    tabs[["uploads"]] = up[setdiff(names(up), tb)]
  }
  # The FE values of a state (columns dbreg_key, dbreg_a) for FE `f`. Where
  # temporary objects keep their lineage (dialect_temp_keeps_lineage()), each
  # state would carry the plans of every iteration before it, which read one
  # another along several paths: the values are read into R and written back,
  # joined to a table of the levels of `f` made once, so that the plan of a
  # state is that of these two tables only.
  detach = dialect_temp_keeps_lineage(conn)
  state_table = function(sql, f) {
    tb = new_table(sql)
    if (!detach) {
      return(tb)
    }
    if (is.null(tabs[["levels"]][[f]])) {
      tabs[["levels"]][[f]] = new_table(paste0(
        "SELECT ", f, " AS dbreg_key, ROW_NUMBER() OVER (ORDER BY ", f, ") AS idx FROM (SELECT * ", from_statement, ") t GROUP BY ", f
      ))
    }
    lt = tabs[["levels"]][[f]]
    # (a NULL value, left out, stays NULL: a level missing from the table
    # reads as NULL in the LEFT JOINs of glm_eta() and halfway())
    v = dbGetQuery(conn, paste0(
      "SELECT l.idx, s.dbreg_a FROM ", tb, " s JOIN ", lt, " l ON s.dbreg_key = l.dbreg_key WHERE s.dbreg_a IS NOT NULL"
    ))
    drop_tables(tb)
    tabs[["n"]] = tabs[["n"]] + 1L
    up = dialect_temp_name(backend, sprintf("dbreg_glm_%s_%d", seed, tabs[["n"]]))
    tabs[["live"]] = c(tabs[["live"]], up)
    dialect_write_temp_table(backend, conn, up, data.frame(idx = as.numeric(v[["idx"]]), dbreg_a = as.numeric(v[["dbreg_a"]])))
    out = new_table(paste0("SELECT l.dbreg_key, u.dbreg_a FROM ", lt, " l JOIN ", up, " u ON l.idx = u.idx"))
    tabs[["uploads"]][[out]] = up
    out
  }
  frame = prev = NULL
  on.exit({
    for (f in list(prev, frame)) if (!is.null(f)) f[["cleanup"]]()
    drop_tables(rev(tabs[["live"]]))
  }, add = TRUE)
  if (length(fe)) {
    from_statement = glm_drop_perfect_fit(inputs, fsql[["binomial"]], new_table)
  }

  # Each step is a linear model on the working columns
  step = new.env()
  env2env(inputs, step)
  step[["yvar"]] = "dbreg_z"
  step[["weights"]] = "dbreg_w"
  working_from = function(lp) glm_working_from(from_statement, fsql, lp, yvar, pw, offset)
  deviance_of = function(lp) {
    dev = paste0(pw, " * (", glm_fill(fsql[["dev"]], y = yvar, mu = "dbreg_mu"), ")")
    if (!isTRUE(fsql[["overflow"]])) {
      return(db_query(conn, paste0("SELECT SUM(", dev, ") AS dev ", working_from(lp)))[["dev"]])
    }
    # (rows past the bound are left out of the sum, which they could
    # overflow, and only flagged)
    over = sprintf("dbreg_eta > %.17g", fsql[["bounds"]][2])
    out = db_query(conn, paste0(
      "SELECT SUM(CASE WHEN ", over, " THEN 0 ELSE ", dev, " END) AS dev, MAX(CASE WHEN ", over, " THEN 1 ELSE 0 END) AS dbreg_over ",
      working_from(lp)
    ))
    if (as.numeric(out[["dbreg_over"]]) > 0) Inf else out[["dev"]]
  }
  # The state halfway between two states (step halving)
  halfway = function(old, new) {
    out = list(b = (old[["b"]] + new[["b"]]) / 2, c = (old[["c"]] + new[["c"]]) / 2)
    out[["tables"]] = vapply(seq_along(new[["tables"]]), function(k) state_table(if (length(old[["tables"]])) {
      paste0(
        "SELECT n.dbreg_key, (n.dbreg_a + COALESCE(o.dbreg_a, 0)) / 2 AS dbreg_a FROM ", new[["tables"]][k],
        " n LEFT JOIN ", old[["tables"]][k], " o ON n.dbreg_key = o.dbreg_key"
      )
    } else {
      paste0("SELECT dbreg_key, dbreg_a / 2 AS dbreg_a FROM ", new[["tables"]][k])
    }, fe_order[k]), character(1))
    drop_tables(new[["tables"]])
    out
  }

  # The first step starts from glm()'s starting values; as in feglm(), the
  # reference state of its step halving is eta = 1e-5 plus the offset, and
  # its reference deviance that of eta = 1e-5
  lp = list(eta = glm_fill(fsql[["start"]], y = yvar, w = pw), joins = character(0))
  old = list(b = 0, c = 1e-5, tables = character(0))
  dev_old = deviance_of(list(eta = "1e-05", joins = character(0)))
  fe_order = NULL
  dropped = character(0)
  x_center = NULL
  converged = FALSE
  halvings = 0L
  for (iter in seq_len(max_iter)) {
    step[["from_statement"]] = working_from(lp)
    prev = frame
    frame = if (length(fe)) fe_frame(step) else build_base_frame(step, x_sql, x_names)
    # (the previous state's tables are read by the new frame's base table only)
    if (!is.null(prev)) prev[["cleanup"]]()
    moments_sql = frame_moments_sql(frame, "dbreg_z", x_names, conn)
    moments_df = db_query(conn, moments_sql)
    S = cross_moments(moments_df, x_names, "dbreg_z", intercept = frame[["intercept"]])
    absorbed = character(0)
    if (iter == 1 && length(fe)) {
      # Regressors absorbed by the FE, demeaned to noise (judged on the working
      # weights, those of S)
      absorbed = absorbed_regressors(step, frame, x_sql, x_names, diag(S))
      if (length(absorbed) && length(absorbed) == length(x_names)) {
        stop("[dbreg] All regressors are absorbed by the fixed effects: ", paste(absorbed, collapse = ", "), ".", call. = FALSE)
      }
      if (verbose && length(absorbed)) {
        message(sprintf("[dbreg] %d variable(s) absorbed by the fixed effects: %s", length(absorbed), paste(absorbed, collapse = ", ")))
      }
    }
    if (iter == 1 && !length(fe) && isTRUE(frame[["intercept"]]) && length(x_names)) {
      # Regressors far from zero are shifted by their means once, for all
      # iterations (their raw moments cancel, #97): the intercept of the
      # shifted fit absorbs the shifts, so eta is unchanged, and
      # uncenter_fit() maps it back at the end
      ss_raw = diag(S)[x_names]
      # (named: S[1, x] drops the name of a single regressor)
      x_center = moment_centers(S[1, 1], setNames(S[1, x_names], x_names), ss_raw)
      if (length(x_center)) {
        if (verbose) {
          message(sprintf("[dbreg] Centering %d variable(s) far from zero: %s", length(x_center), paste(names(x_center), collapse = ", ")))
        }
        k = match(names(x_center), x_names)
        x_sql[k] = sql_shift(x_sql[k], x_center, conn)
        frame[["cleanup"]]()
        frame = build_base_frame(step, x_sql, x_names)
        moments_sql = frame_moments_sql(frame, "dbreg_z", x_names, conn)
        moments_df = db_query(conn, moments_sql)
        S = cross_moments(moments_df, x_names, "dbreg_z", intercept = frame[["intercept"]])
        # (constants, centered to noise, are dropped as collinear)
        xc = names(x_center)
        const = xc[is_centered_constant(diag(S)[xc], ss_raw[xc])]
        S[const, ] = 0
        S[, const] = 0
      }
    }
    fit = fit_ols(S, "dbreg_z", setdiff(vars, absorbed), drop_collinear = TRUE)
    b = setNames(numeric(length(vars)), vars)
    b[fit[["x"]]] = fit[["coef"]][, 1]
    new = list(b = b[x_names], c = if ("(Intercept)" %in% vars) b[["(Intercept)"]] else 0, tables = character(0))
    if (length(fe)) {
      # the FE of eta: those of z less those of X times b (Z was centered at
      # `mu` before the solve)
      fv = frame[["fe_values"]]
      fe_order = fv[["fe"]]
      new[["c"]] = fv[["mu"]][1] - sum(new[["b"]] * fv[["mu"]][-1])
      a_sql = sql_linear_predictor(sprintf("g%d", seq_along(fv[["mu"]]) - 1), c(1, -new[["b"]]))
      new[["tables"]] = vapply(seq_along(fv[["tables"]]), function(k) state_table(paste0("SELECT dbreg_key, ", a_sql, " AS dbreg_a FROM ", fv[["tables"]][k]), fe_order[k]), character(1))
    }
    if (iter == 1 && length(c(absorbed, fit[["dropped"]]))) {
      # Absorbed and collinear regressors are dropped once: with exact
      # collinearity, rounding could drop a different one of a set at each
      # iteration
      dropped = c(absorbed, fit[["dropped"]])
      keep = !x_names %in% dropped
      x_sql = x_sql[keep]
      x_names = x_names[keep]
      vars = setdiff(vars, dropped)
      new[["b"]] = new[["b"]][keep]
    }
    lp = glm_eta(new, x_sql, fe_order, offset)
    dev = deviance_of(lp)
    dev_evol = dev - dev_old
    # Step halving (feglm()): while the deviance is not finite or has grown,
    # unless the step has converged; at the first step, a finite deviance
    # after two halvings suffices
    h = 0L
    if (!(is.finite(dev) && (abs(dev_evol) < tol || abs(dev_evol) / (0.1 + abs(dev)) < tol))) {
      while (!is.finite(dev) || dev > dev_old) {
        if (h == max_iter && !is.finite(dev)) {
          stop(sprintf("[dbreg] IRLS diverged at iteration %d: step halving found no finite deviance.", iter), call. = FALSE)
        }
        if (h == max_iter || (iter == 1 && is.finite(dev) && h >= 2)) break
        h = h + 1L
        new = halfway(old, new)
        lp = glm_eta(new, x_sql, fe_order, offset)
        dev = deviance_of(lp)
      }
    }
    if (h) {
      halvings = halvings + h
      dev_evol = Inf
    }
    drop_tables(old[["tables"]])
    old = new
    dev_old = dev
    converged = abs(dev_evol) / (0.1 + abs(dev)) < tol
    if (verbose) {
      message(sprintf("[dbreg] IRLS iteration %d: deviance %.10g%s%s", iter, dev, if (h) sprintf(" after %d step halvings", h) else "", if (converged) " (converged)" else ""))
    }
    if (converged) break
  }
  # The coefficients of the accepted state: those of the last fit, unless its
  # step was halved (never at convergence), where the state lies between the
  # fit and the state before it. The deviance and the FE values (predict())
  # are those of the state, so the coefficients must be too; the standard
  # errors are still those of the last fit.
  coef_state = fit[["coef"]]
  if (h) {
    acc = setNames(c(old[["c"]], old[["b"]]), c("(Intercept)", x_names))
    coef_state[, 1] = acc[rownames(coef_state)]
  }
  if (!converged) {
    warning(sprintf(
      "[dbreg] IRLS did not converge in %d iterations (see `dbreg.glm_max_iter`).%s", max_iter,
      if (h) " The coefficients are those of the last, halved, step, and their standard errors are approximate." else ""
    ), call. = FALSE)
  }

  # The FE values of the fit, for predict(): eta = x'b + constant + values,
  # one data frame (level, value) per FE, in the order of `fe`
  fe_values = NULL
  if (length(fe)) {
    vals = lapply(old[["tables"]], function(tb) {
      v = dbGetQuery(conn, paste0("SELECT dbreg_key AS level, dbreg_a AS value FROM ", tb))
      # (and whether the levels are numbers, which keys newdata alike)
      attr(v, "numeric") = is.numeric(v[["level"]]) || inherits(v[["level"]], "integer64")
      v[["level"]] = fe_level_key(v[["level"]])
      v
    })
    fe_values = list(constant = old[["c"]], values = vals[match(fe, fe_order)])
  }

  n_total = as.numeric(moments_df[["n_total"]])
  n_fe_levels = vapply(seq_along(fe), function(k) as.integer(moments_df[[sprintf("n_fe%d", k)]]), integer(1))
  p = length(fit[["x"]])
  df_fe = if (length(fe)) sum(n_fe_levels) - (length(fe) - 1) else 0
  df_res = max(n_total - p - df_fe, 1)
  n_params = p + df_fe
  if (vcov_type_req == "cluster" && ssc == "nested") {
    n_params = n_params - nested_fe_df(inputs, from_statement)
  }
  fixed_dispersion = !startsWith(family[["family"]], "quasi")
  # iid, as fixest: the dispersion (1, or the Pearson statistic over df_res,
  # i.e. the last step's RSS over it) times (n - 1) / (n - K)
  dispersion = if (fixed_dispersion) 1 else fit[["rss"]] / df_res
  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = chosen_strategy,
    XtX_inv = fit[["bread"]],
    # (compute_vcov() divides rss by df_res)
    rss = (n_total - 1) * dispersion,
    df_res = df_res,
    nobs_orig = n_total,
    n_params = n_params,
    meat = fit_meat(fit, frame, "dbreg_z", step)
  )
  # (the intercept of regressors shifted by x_center, mapped back)
  est = uncenter_fit(coef_state, vcov_mat, x_center, "dbreg_z")
  vcov_mat = est[["vcov"]]

  list(
    coeftable = gen_coeftable(est[["coef"]], vcov_mat, if (fixed_dispersion) Inf else df_res),
    vcov = vcov_mat,
    fml = fml,
    yvar = yvar,
    xvars = standardize_coef_names(if (length(fe)) fit[["x"]] else xvars),
    collin.var = standardize_coef_names(unique(c(dropped, fit[["dropped"]]))),
    fe = fe,
    weights = weights,
    query_string = moments_sql,
    nobs = 1L,
    nobs_orig = n_total,
    strategy = chosen_strategy,
    df_residual = df_res,
    n_fe_levels = if (length(fe)) n_fe_levels,
    family = family,
    deviance = dev,
    iterations = iter,
    step_halvings = halvings,
    fe_values = fe_values
  )
}
