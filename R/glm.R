# Generalized linear models by iteratively reweighted least squares (IRLS)
#
# Each IRLS step is a weighted least squares fit of the working response z on
# the regressors, with working weights w, both SQL expressions of the linear
# predictor eta of the previous step:
#
#   mu = linkinv(eta),  w = w_prior * mu'^2 / V(mu),  z = eta + (y - mu) / mu'
#
# with mu' = dmu/deta. A step is thus a linear model with z as the outcome and
# w as the weights: the frames (frames.R), fit_ols() and the score pass are
# reused as they are.
#
# The state of the iterations, list(b, c, a), gives eta = x'b + c + offset +
# a[[k]][level of FE k]. With FE, `a` holds the FE values of eta, read into R
# at each step from those the direct solver (build_fe_solver_frame()) leaves
# for every column (those of z less those of X times b), one numeric vector
# per FE indexed by its levels; each eta uploads them. eta is linear in the
# state, so step halving averages two states. The iterations, convergence on
# the deviance and step halving follow fixest::feglm().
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

# Whether the dispersion is fixed at 1 (binomial and Poisson, not the quasi
# families): their statistics are z, not t, and use the normal distribution
glm_fixed_dispersion = function(family) {
  !is.null(family) && !startsWith(family[["family"]], "quasi")
}

# SQL of a family, as glue templates: mu (inverse link of {eta}), mu_eta
# (dmu/deta, of {eta} and {mu}), start (eta at glm()'s starting values, of {y}
# and the prior weights {w}), var (variance function of {mu}), dev (unit
# deviance of {y} and {mu}) and optionally weight (mu'^2 / V(mu), of {mu});
# `bounds` on eta, inside which mu stays in range (as glm()'s links do)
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
      # (SQL has no inverse normal: the logit start, rescaled)
      start = sprintf("%.17g * %s", stats::qnorm(0.75) / stats::qlogis(0.75), logit_start)
    ),
    cloglog = list(
      bounds = c(log(-log1p(-eps)), log(-log(eps))),
      # (1 - exp(-x) by its series for small x, where it would cancel)
      mu = "CASE WHEN EXP({eta}) < 1e-3 THEN EXP({eta}) * (1 - EXP({eta}) * (0.5 - EXP({eta}) * (1.0 / 6 - EXP({eta}) / 24))) ELSE 1 - EXP(-EXP({eta})) END",
      mu_eta = floor_eps("EXP({eta} - EXP({eta}))"),
      start = ln(paste0("-", ln("({w} * (1 - {y}) + 0.5) / ({w} + 1)")))
    ),
    # mu floored at epsilon, as by glm(). eta is bounded at exp(+-700), inside
    # the range of a double: Postgres and SQL Server raise an error on float
    # overflow. Past the upper bound the deviance is taken as infinite
    # (`overflow`), so that step halving goes on. The weight is mu itself,
    # not a square that would overflow first.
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
# predictor `lp` (list(eta, joins)), then one layer per derived column: eta
# bounded, mu, mu', and the working response dbreg_z (less the offset, which
# the regression doesn't fit) and weights dbreg_w (`pw`: prior weights)
glm_working_from = function(from_statement, fsql, lp, y, pw, offset = NULL) {
  b = fsql[["bounds"]]
  w = if (is.null(fsql[["weight"]])) {
    paste0("dbreg_mueta * dbreg_mueta / (", glm_fill(fsql[["var"]], mu = "dbreg_mu"), ")")
  } else {
    glm_fill(fsql[["weight"]], mu = "dbreg_mu")
  }
  layers = c(
    sprintf("CASE WHEN dbreg_eta < %1$.17g THEN %1$.17g WHEN dbreg_eta > %2$.17g THEN %2$.17g ELSE dbreg_eta END AS dbreg_etac", b[1], b[2]),
    paste(glm_fill(fsql[["mu"]], eta = "dbreg_etac"), "AS dbreg_mu"),
    paste(glm_fill(fsql[["mu_eta"]], eta = "dbreg_etac", mu = "dbreg_mu"), "AS dbreg_mueta"),
    paste0(
      "dbreg_eta", if (!is.null(offset)) paste0(" - ", offset), " + (", y, " - dbreg_mu) / dbreg_mueta AS dbreg_z, ",
      pw, " * ", w, " AS dbreg_w"
    )
  )
  from = paste0(
    "FROM (SELECT t.*, ", lp[["eta"]], " AS dbreg_eta FROM (SELECT * ", from_statement, ") t",
    paste0(" ", lp[["joins"]], collapse = ""), ") s0"
  )
  for (i in seq_along(layers)) {
    from = sprintf("FROM (SELECT *, %s\n  %s) s%d", layers[i], from, i)
  }
  from
}

# Temporary tables of a GLM fit: create() from SQL, write() from a data
# frame, drop() some, drop_all() at the end
glm_temp_tables = function(conn) {
  backend = detect_backend(conn)
  seed = paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sprintf("%06d", sample.int(1e6, 1)))
  state = new.env()
  state[["n"]] = 0L
  state[["live"]] = character(0)
  new_name = function() {
    state[["n"]] = state[["n"]] + 1L
    tb = dialect_temp_name(backend, sprintf("dbreg_glm_%s_%d", seed, state[["n"]]))
    state[["live"]] = c(state[["live"]], tb)
    tb
  }
  drop = function(tb) {
    for (x in tb) dialect_drop_table(backend, conn, x)
    state[["live"]] = setdiff(state[["live"]], tb)
  }
  list(
    create = function(sql) {
      tb = new_name()
      dialect_create_temp_table(backend, conn, tb, sql)
      tb
    },
    write = function(data) {
      tb = new_name()
      dialect_write_temp_table(backend, conn, tb, data)
      tb
    },
    drop = drop,
    drop_all = function() drop(rev(state[["live"]]))
  )
}

# Drops, until none is left, the FE levels whose outcome is all 0 (or, for
# binomial, all 1): their FE would be infinite (fixest's fixef.rm =
# "perfect_fit"). The dropped levels go to temporary tables (`create()`), so
# that each round filters the rows with a small join.
glm_drop_perfect_fit = function(conn, fe, yvar, from_statement, binomial, create) {
  backend = detect_backend(conn)
  perfect = paste0("MAX(", yvar, ") <= 0", if (binomial) paste0(" OR MIN(", yvar, ") >= 1"))
  repeat {
    before = from_statement
    for (f in fe) {
      levels_sql = glue("SELECT {f} FROM (SELECT * {from_statement}) t GROUP BY {f} HAVING {perfect}")
      if (nrow(dbGetQuery(conn, dialect_limit(backend, levels_sql, 1)))) {
        from_statement = glue("FROM (SELECT * {from_statement}) t WHERE {f} NOT IN (SELECT {f} FROM {create(levels_sql)})")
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
  binomial = fsql[["binomial"]]
  pw = if (is.null(weights)) "1.0" else weights
  max_iter = getOption("dbreg.glm_max_iter", 25L)
  tol = getOption("dbreg.glm_tol", 1e-8)

  range_y = db_query(conn, glue("SELECT MIN({yvar}) AS lo, MAX({yvar}) AS hi {from_statement}"))
  if (range_y[["lo"]] < 0 || (binomial && range_y[["hi"]] > 1)) {
    stop(
      if (binomial) "The outcome must be between 0 and 1 for binomial families." else "The outcome must be non-negative for Poisson families.",
      call. = FALSE
    )
  }

  table_ref = sub("^FROM\\s+", "", from_statement, ignore.case = TRUE)
  design = sql_model_matrix(fml, conn, table_ref, expand = "all", fe_vars = fe, intercept = intercept)
  register_factor_display(inputs, design[["factor_levels"]], design[["level_aliases"]], design[["i_columns"]])
  x_sql = design[["select_exprs"]]
  x_names = design[["aliases"]]
  vars = c(if (!length(fe) && intercept) "(Intercept)", x_names)

  tmp = glm_temp_tables(conn)
  frame = NULL
  on.exit({
    if (!is.null(frame)) frame[["cleanup"]]()
    tmp[["drop_all"]]()
  }, add = TRUE)

  # FE need the direct solver, which leaves the FE values the state carries:
  # GLMs have no alternating-projections fallback. With one FE, the solve is
  # exact (the FE means) and there is no crosstab: the options don't apply.
  level_tables = character(0)
  n_perfect_fit = 0
  if (length(fe)) {
    fe_opts = list(max_collect = Inf)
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
    sample_all = from_statement
    from_statement = glm_drop_perfect_fit(conn, fe, yvar, from_statement, binomial, tmp[["create"]])
    if (!identical(from_statement, sample_all)) {
      # The rows dropped (reported by print()): counted only when some were
      count_rows = function(from) as.numeric(db_query(conn, paste("SELECT", dialect_count(conn, alias = "n"), from))[["n"]])
      n_perfect_fit = count_rows(sample_all) - count_rows(from_statement)
      if (verbose) {
        message(sprintf("[dbreg] %s observation(s) removed because of perfect fit (FE levels whose outcome is all 0%s)",
                        format(n_perfect_fit, big.mark = ","), if (binomial) " or all 1" else ""))
      }
    }
    # The levels of each FE (dbreg_key, idx), which index the values in `a`
    level_tables = vapply(fe, function(f) tmp[["create"]](glue(
      "SELECT {f} AS dbreg_key, ROW_NUMBER() OVER (ORDER BY {f}) AS idx FROM (SELECT * {from_statement}) t GROUP BY {f}"
    )), character(1))
    n_levels = vapply(level_tables, function(tb) db_query(conn, paste0("SELECT COUNT(*) AS n FROM ", tb))[["n"]], numeric(1))
  }

  # Each step is a linear model on the working columns
  step = new.env()
  env2env(inputs, step)
  step[["yvar"]] = "dbreg_z"
  step[["weights"]] = "dbreg_w"
  working_from = function(lp) glm_working_from(from_statement, fsql, lp, yvar, pw, offset)
  build_frame = function() {
    if (!length(fe)) {
      return(build_base_frame(step, x_sql, x_names))
    }
    tryCatch(
      build_fe_solver_frame(step, x_sql, x_names, max_collect = fe_opts[["max_collect"]]),
      error = function(e) {
        backend = detect_backend(conn)
        msg = if (inherits(e, "dbreg_fe_unsolved") || backend %in% fe_solver_tested_backends) conditionMessage(e) else fe_solver_report(conn, backend, e)
        stop("[dbreg] The direct FE solver, which GLMs with FE need, failed: ", msg, call. = FALSE)
      }
    )
  }
  moments = function(frame) {
    sql = frame_moments_sql(frame, "dbreg_z", x_names, conn)
    df = db_query(conn, sql)
    list(S = cross_moments(df, x_names, "dbreg_z", intercept = frame[["intercept"]]), df = df, sql = sql)
  }

  # The linear predictor of a state: SQL and joins, with the FE values
  # uploaded to tables (dropped by tmp[["drop"]](lp[["tables"]]))
  state_eta = function(state) {
    k = seq_along(state[["a"]])
    tables = vapply(k, function(i) {
      tmp[["write"]](data.frame(idx = seq_along(state[["a"]][[i]]), dbreg_a = state[["a"]][[i]]))
    }, character(1))
    list(
      eta = sql_linear_predictor(
        c(x_sql, sprintf("COALESCE(a%d.dbreg_a, 0)", k), offset),
        c(state[["b"]], rep(1, length(k) + length(offset))), state[["c"]]
      ),
      joins = sprintf(
        "LEFT JOIN %1$s l%2$d ON t.%3$s = l%2$d.dbreg_key LEFT JOIN %4$s a%2$d ON l%2$d.idx = a%2$d.idx",
        level_tables[k], k, fe[k], tables
      ),
      tables = tables
    )
  }
  # The state after a step with FE: the FE values of eta are those of z less
  # those of X times b (Z was centered at `mu` before the solve), computed in
  # SQL so that only one value per level is read into R
  fe_state = function(frame, b) {
    fv = frame[["fe_values"]]
    a_sql = sql_linear_predictor(sprintf("v.g%d", seq_along(fv[["mu"]]) - 1L), c(1, -b))
    a = lapply(seq_along(fe), function(k) {
      v = db_query(conn, paste0(
        "SELECT l.idx, ", a_sql, " AS a FROM ", level_tables[k], " l JOIN ",
        fv[["tables"]][match(fe[k], fv[["fe"]])], " v ON l.dbreg_key = v.dbreg_key"
      ))
      out = numeric(n_levels[k])
      out[v[["idx"]]] = v[["a"]]
      out[is.na(out)] = 0
      out
    })
    list(b = b, c = fv[["mu"]][1] - sum(b * fv[["mu"]][-1]), a = a)
  }
  halfway = function(old, new) {
    a_old = if (length(old[["a"]])) old[["a"]] else lapply(new[["a"]], function(x) 0)
    list(
      b = (old[["b"]] + new[["b"]]) / 2,
      c = (old[["c"]] + new[["c"]]) / 2,
      a = Map(function(o, n) (o + n) / 2, a_old, new[["a"]])
    )
  }
  # Fitted values numerically at the bounds of mu, as glm() checks them
  # (within 10 epsilon of 0, or of 1 for binomial; eta at the link's bounds
  # gives glm()'s mu of epsilon): a sign of separation
  eps10 = 10 * .Machine[["double.eps"]]
  at_bound = if (binomial) {
    sprintf(
      "dbreg_mu < %1$.17g OR dbreg_mu > 1 - %1$.17g OR dbreg_eta <= %2$.17g OR dbreg_eta >= %3$.17g",
      eps10, fsql[["bounds"]][1], fsql[["bounds"]][2]
    )
  } else {
    sprintf("dbreg_mu < %.17g", eps10)
  }
  # The deviance of a linear predictor, with attribute `at_bound` (whether
  # any fitted value is at the bounds)
  deviance_of = function(lp) {
    # (with `overflow`, rows past the bound are flagged rather than summed)
    over = if (isTRUE(fsql[["overflow"]])) sprintf("dbreg_eta > %.17g", fsql[["bounds"]][2]) else "1 = 0"
    dev = glm_fill(fsql[["dev"]], y = yvar, mu = "dbreg_mu")
    out = db_query(conn, paste0(
      "SELECT SUM(CASE WHEN ", over, " THEN 0 ELSE ", pw, " * (", dev, ") END) AS dev, ",
      "MAX(CASE WHEN ", over, " THEN 1 ELSE 0 END) AS dbreg_over, ",
      "MAX(CASE WHEN ", at_bound, " THEN 1 ELSE 0 END) AS dbreg_at_bound ", working_from(lp)
    ))
    structure(
      if (out[["dbreg_over"]] > 0) Inf else as.numeric(out[["dev"]]),
      at_bound = isTRUE(out[["dbreg_at_bound"]] > 0)
    )
  }

  # The first step starts from glm()'s starting values; as in feglm(), the
  # reference state of its step halving is eta = 1e-5 plus the offset, and
  # its reference deviance that of eta = 1e-5
  lp = list(eta = glm_fill(fsql[["start"]], y = yvar, w = pw))
  old = list(b = 0, c = 1e-5, a = list())
  dev_old = deviance_of(list(eta = "1e-05"))
  frame_lp = NULL
  dropped = character(0)
  x_center = NULL
  converged = FALSE
  halvings = 0L
  for (iter in seq_len(max_iter)) {
    step[["from_statement"]] = working_from(lp)
    prev = frame
    frame = build_frame()
    # (an eta's tables are read only while the frame built from it is alive)
    if (!is.null(prev)) prev[["cleanup"]]()
    tmp[["drop"]](frame_lp[["tables"]])
    frame_lp = lp
    m = moments(frame)
    S = m[["S"]]

    absorbed = character(0)
    if (iter == 1 && length(fe)) {
      # Regressors absorbed by the FE (judged on the working weights, those of S)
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
      # iterations (#97): the intercept absorbs the shifts, and
      # uncenter_fit() maps it back at the end
      ss_raw = diag(S)[x_names]
      x_center = moment_centers(S[1, 1], setNames(S[1, x_names], x_names), ss_raw)
      if (length(x_center)) {
        if (verbose) {
          message(sprintf("[dbreg] Centering %d variable(s) far from zero: %s", length(x_center), paste(names(x_center), collapse = ", ")))
        }
        k = match(names(x_center), x_names)
        x_sql[k] = sql_shift(x_sql[k], x_center, conn)
        frame[["cleanup"]]()
        frame = build_frame()
        m = moments(frame)
        S = m[["S"]]
        # (constants, centered to noise, are dropped as collinear)
        xc = names(x_center)
        const = xc[is_centered_constant(diag(S)[xc], ss_raw[xc])]
        S[const, ] = 0
        S[, const] = 0
      }
    }

    fit = fit_ols(S, "dbreg_z", setdiff(vars, absorbed), drop_collinear = TRUE)
    coef = setNames(numeric(length(vars)), vars)
    coef[fit[["x"]]] = fit[["coef"]][, 1]
    b = coef[x_names]
    new = if (length(fe)) {
      fe_state(frame, b)
    } else {
      list(b = b, c = if (intercept) coef[["(Intercept)"]] else 0, a = list())
    }
    if (iter == 1 && length(c(absorbed, fit[["dropped"]]))) {
      # Absorbed and collinear regressors are dropped once: with exact
      # collinearity, rounding could drop a different one of a set each time
      dropped = c(absorbed, fit[["dropped"]])
      keep = !x_names %in% dropped
      x_sql = x_sql[keep]
      x_names = x_names[keep]
      vars = setdiff(vars, dropped)
      new[["b"]] = new[["b"]][keep]
    }

    # Step halving (feglm()): while the deviance is not finite or has grown,
    # unless the step has converged; at the first step, a finite deviance
    # after two halvings suffices
    lp = state_eta(new)
    dev = deviance_of(lp)
    dev_evol = dev - dev_old
    h = 0L
    step_converged = is.finite(dev) && (abs(dev_evol) < tol || abs(dev_evol) / (0.1 + abs(dev)) < tol)
    while (!step_converged && (!is.finite(dev) || dev > dev_old)) {
      if (h == max_iter && !is.finite(dev)) {
        stop(sprintf("[dbreg] IRLS diverged at iteration %d: step halving found no finite deviance.", iter), call. = FALSE)
      }
      if (h == max_iter || (iter == 1 && is.finite(dev) && h >= 2)) break
      h = h + 1L
      tmp[["drop"]](lp[["tables"]])
      new = halfway(old, new)
      lp = state_eta(new)
      dev = deviance_of(lp)
    }
    if (h) {
      halvings = halvings + h
      dev_evol = Inf
    }
    old = new
    dev_old = dev
    converged = abs(dev_evol) / (0.1 + abs(dev)) < tol
    if (verbose) {
      message(sprintf("[dbreg] IRLS iteration %d: deviance %.10g%s%s", iter, dev, if (h) sprintf(" after %d step halvings", h) else "", if (converged) " (converged)" else ""))
    }
    if (converged) break
  }
  if (!converged) {
    warning(sprintf(
      "[dbreg] IRLS did not converge in %d iterations (see `dbreg.glm_max_iter`).%s", max_iter,
      if (h) " The coefficients are those of the last, halved, step, and their standard errors are approximate." else ""
    ), call. = FALSE)
  }
  # (`dev` is the deviance of the accepted state, as glm() checks its mu)
  if (isTRUE(attr(dev, "at_bound"))) {
    warning(sprintf(
      "[dbreg] Fitted %s numerically %s occurred: the outcome may be separated by the regressors or fixed effects, which dbreg does not detect or remove.",
      if (binomial) "probabilities" else "rates", if (binomial) "0 or 1" else "0"
    ), call. = FALSE)
  }
  dev = as.numeric(dev)
  # The coefficients, deviance and FE values are those of the accepted state
  # (the last fit's, unless its step was halved); the standard errors are
  # those of the last fit
  coef_state = fit[["coef"]]
  coef_state[, 1] = c("(Intercept)" = old[["c"]], setNames(old[["b"]], x_names))[rownames(coef_state)]

  # The FE values, for predict(): eta = x'b + constant + values, one data
  # frame (level, value) per FE, in the order of `fe`
  fe_values = NULL
  if (length(fe)) {
    fe_values = list(constant = old[["c"]], values = lapply(seq_along(fe), function(k) {
      lev = dbGetQuery(conn, paste0("SELECT dbreg_key FROM ", level_tables[k], " ORDER BY idx"))[["dbreg_key"]]
      out = data.frame(level = fe_level_key(lev), value = old[["a"]][[k]])
      # (whether the levels are numbers, which keys newdata alike)
      attr(out, "numeric") = is.numeric(lev) || inherits(lev, "integer64")
      out
    }))
  }

  n_total = as.numeric(m[["df"]][["n_total"]])
  n_fe_levels = vapply(seq_along(fe), function(k) as.integer(m[["df"]][[sprintf("n_fe%d", k)]]), integer(1))
  p = length(fit[["x"]])
  df_fe = if (length(fe)) sum(n_fe_levels) - (length(fe) - 1) else 0
  df_res = max(n_total - p - df_fe, 1)
  n_params = p + df_fe
  if (vcov_type_req == "cluster" && ssc == "nested") {
    n_params = n_params - nested_fe_df(inputs, from_statement)
  }
  fixed_dispersion = glm_fixed_dispersion(family)
  # iid, as fixest: the dispersion (1, or the Pearson statistic over df_res,
  # i.e. the last step's RSS over it) times (n - 1) / (n - K)
  dispersion = if (fixed_dispersion) 1 else fit[["rss"]] / df_res
  vcov_mat = compute_vcov(
    vcov_type = vcov_type_req,
    strategy = chosen_strategy,
    XtX_inv = fit[["bread"]],
    rss = (n_total - 1) * dispersion, # (compute_vcov() divides rss by df_res)
    df_res = df_res,
    nobs_orig = n_total,
    n_params = n_params,
    meat = fit_meat(fit, frame, "dbreg_z", step)
  )
  est = uncenter_fit(coef_state, vcov_mat, x_center, "dbreg_z")

  list(
    coeftable = gen_coeftable(est[["coef"]], est[["vcov"]], if (fixed_dispersion) Inf else df_res),
    vcov = est[["vcov"]],
    fml = fml,
    yvar = yvar,
    xvars = standardize_coef_names(if (length(fe)) fit[["x"]] else xvars),
    collin.var = standardize_coef_names(unique(c(dropped, fit[["dropped"]]))),
    fe = fe,
    weights = weights,
    query_string = m[["sql"]],
    nobs = 1L,
    nobs_orig = n_total,
    strategy = chosen_strategy,
    df_residual = df_res,
    n_fe_levels = if (length(fe)) n_fe_levels,
    family = family,
    deviance = dev,
    iterations = iter,
    step_halvings = halvings,
    n_perfect_fit = n_perfect_fit,
    fe_values = fe_values
  )
}
