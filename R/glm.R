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
# The state of the iterations, list(b, c, terms), gives eta = x'b + c +
# offset + the FE values of the rows, which stay in the database: the terms
# read them from the tables the direct solver (build_fe_solver_frame()) leaves
# for every column (those of z less those of X times b), by the level numbers
# of the rows. eta is linear in the state, so step halving averages two
# states. Each candidate state's rows are written once, with their deviance,
# to the table the next direct solve starts from. The iterations, convergence
# on the deviance and step halving follow fixest::feglm().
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
# predictor `lp` (list(eta, joins, select): `select` are more columns of the
# joins, the level numbers of the FE), then one layer per derived column: eta
# bounded, mu, mu', and the working response dbreg_z (less the offset, which
# the regression doesn't fit) and weights dbreg_w (`pw`: prior weights), with
# the deviance of the row (dbreg_dev, and the flags dbreg_over and
# dbreg_at_bound, see glm_deviance())
glm_working_from = function(from_statement, fsql, lp, y, pw, offset = NULL) {
  b = fsql[["bounds"]]
  w = if (is.null(fsql[["weight"]])) {
    paste0("dbreg_mueta * dbreg_mueta / (", glm_fill(fsql[["var"]], mu = "dbreg_mu"), ")")
  } else {
    glm_fill(fsql[["weight"]], mu = "dbreg_mu")
  }
  # (with `overflow`, rows past the bound are flagged rather than summed)
  over = if (isTRUE(fsql[["overflow"]])) sprintf("dbreg_eta > %.17g", b[2]) else "1 = 0"
  # Fitted values numerically at the bounds of mu, as glm() checks them
  # (within 10 epsilon of 0, or of 1 for binomial; eta at the link's bounds
  # gives glm()'s mu of epsilon): a sign of separation
  eps10 = 10 * .Machine[["double.eps"]]
  at_bound = if (fsql[["binomial"]]) {
    sprintf(
      "dbreg_mu < %1$.17g OR dbreg_mu > 1 - %1$.17g OR dbreg_eta <= %2$.17g OR dbreg_eta >= %3$.17g",
      eps10, b[1], b[2]
    )
  } else {
    sprintf("dbreg_mu < %.17g", eps10)
  }
  layers = c(
    sprintf("CASE WHEN dbreg_eta < %1$.17g THEN %1$.17g WHEN dbreg_eta > %2$.17g THEN %2$.17g ELSE dbreg_eta END AS dbreg_etac", b[1], b[2]),
    paste(glm_fill(fsql[["mu"]], eta = "dbreg_etac"), "AS dbreg_mu"),
    paste(glm_fill(fsql[["mu_eta"]], eta = "dbreg_etac", mu = "dbreg_mu"), "AS dbreg_mueta"),
    paste0(
      # (a row past the bound makes the deviance infinite, so the step is
      # never taken: its working values are 0, not sums that would overflow
      # on the backends that error on it, before the step is halved)
      "CASE WHEN ", over, " THEN 0 ELSE dbreg_eta", if (!is.null(offset)) paste0(" - ", offset), " + (", y, " - dbreg_mu) / dbreg_mueta END AS dbreg_z, ",
      "CASE WHEN ", over, " THEN 0 ELSE ", pw, " * ", w, " END AS dbreg_w, ",
      "CASE WHEN ", over, " THEN 0 ELSE ", pw, " * (", glm_fill(fsql[["dev"]], y = y, mu = "dbreg_mu"), ") END AS dbreg_dev, ",
      "CASE WHEN ", over, " THEN 1 ELSE 0 END AS dbreg_over, ",
      "CASE WHEN ", at_bound, " THEN 1 ELSE 0 END AS dbreg_at_bound"
    )
  )
  from = paste0(
    "FROM (SELECT t.*, ", paste(c(lp[["select"]], ""), collapse = ", "), lp[["eta"]], " AS dbreg_eta FROM (SELECT * ", from_statement, ") t",
    paste0(" ", lp[["joins"]], collapse = ""), ") s0"
  )
  for (i in seq_along(layers)) {
    from = sprintf("FROM (SELECT *, %s\n  %s) s%d", layers[i], from, i)
  }
  from
}

# The deviance of the rows of a working source (glm_working_from()), as
# aggregates, and read from their result: infinite when a row overflowed, with
# attribute `at_bound` (whether any fitted value is at the bounds)
glm_deviance_terms = c("SUM(dbreg_dev) AS dbreg_dev", "MAX(dbreg_over) AS dbreg_over", "MAX(dbreg_at_bound) AS dbreg_at_bound")
glm_deviance = function(df) {
  structure(
    if (df[["dbreg_over"]] > 0) Inf else as.numeric(df[["dbreg_dev"]]),
    at_bound = isTRUE(df[["dbreg_at_bound"]] > 0)
  )
}

# Numeric SQL expression for a GLM outcome. DBI reports native BOOLEAN columns
# as logical vectors; cast those through INTEGER because PostgreSQL cannot cast
# BOOLEAN directly to DOUBLE PRECISION. Other outcomes are cast directly.
glm_outcome_sql = function(conn, y, from_statement) {
  schema = dbGetQuery(
    conn,
    dialect_limit(conn, paste("SELECT", y, from_statement), 0)
  )
  if (is.logical(schema[[1]])) {
    y = sprintf("CAST(%s AS INTEGER)", y)
  }
  dialect_cast_double(conn, y)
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
  valid_max_iter = length(max_iter) == 1L && is.numeric(max_iter) &&
    is.finite(max_iter) && max_iter >= 1 && max_iter <= .Machine[["integer.max"]] &&
    max_iter == floor(max_iter)
  if (!valid_max_iter) {
    stop("`dbreg.glm_max_iter` must be a positive integer.", call. = FALSE)
  }
  max_iter = as.integer(max_iter)
  valid_tol = length(tol) == 1L && is.numeric(tol) && is.finite(tol) && tol > 0
  if (!valid_tol) {
    stop("`dbreg.glm_tol` must be a positive finite number.", call. = FALSE)
  }

  y_sql = glm_outcome_sql(conn, yvar, from_statement)
  range_y = db_query(conn, glue("SELECT MIN({y_sql}) AS lo, MAX({y_sql}) AS hi {from_statement}"))
  if (is.na(range_y[["lo"]]) || is.na(range_y[["hi"]])) {
    stop("No observations remain in the estimation sample.", call. = FALSE)
  }
  if (!is.finite(range_y[["lo"]]) || !is.finite(range_y[["hi"]])) {
    stop("The outcome must contain only finite values.", call. = FALSE)
  }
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
  # FE values of earlier frames and of halved states, dropped once nothing
  # reads them (see release())
  live = new.env()
  live[["held"]] = character(0)
  on.exit({
    if (!is.null(frame)) frame[["cleanup"]]()
    tmp[["drop"]](live[["held"]])
    tmp[["drop_all"]]()
  }, add = TRUE)

  # FE need the direct solver, which leaves the FE values the state carries:
  # GLMs have no alternating-projections fallback. With one FE, the solve is
  # exact (the FE means) and there is no crosstab: the options don't apply.
  n_perfect_fit = 0
  fe_failed = function(e) {
    backend = detect_backend(conn)
    msg = if (inherits(e, "dbreg_fe_unsolved") || backend %in% fe_solver_tested_backends) conditionMessage(e) else fe_solver_report(conn, backend, e)
    stop("[dbreg] The direct FE solver, which GLMs with FE need, failed: ", msg, call. = FALSE)
  }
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
    from_statement = glm_drop_perfect_fit(conn, fe, y_sql, from_statement, binomial, tmp[["create"]])
    if (!identical(from_statement, sample_all)) {
      # The rows dropped (reported by print()): counted only when some were
      count_rows = function(from) as.numeric(db_query(conn, paste("SELECT", dialect_count(conn, alias = "n"), from))[["n"]])
      n_before = count_rows(sample_all)
      n_after = count_rows(from_statement)
      n_perfect_fit = n_before - n_after
      if (n_after == 0) {
        stop("No observations remain after removing fixed-effect levels with perfect fit.", call. = FALSE)
      }
      if (verbose) {
        message(sprintf("[dbreg] %s observation(s) removed because of perfect fit (FE levels whose outcome is all 0%s)",
                        format(n_perfect_fit, big.mark = ","), if (binomial) " or all 1" else ""))
      }
    }
  }

  # Each step is a linear model on the working columns
  step = new.env()
  env2env(inputs, step)
  step[["yvar"]] = "dbreg_z"
  step[["weights"]] = "dbreg_w"
  working_from = function(lp) glm_working_from(from_statement, fsql, lp, y_sql, pw, offset)
  moments = function(frame) {
    sql = frame_moments_sql(frame, "dbreg_z", x_names, conn)
    df = db_query(conn, sql)
    list(S = cross_moments(df, x_names, "dbreg_z", intercept = frame[["intercept"]]), df = df, sql = sql)
  }

  # The levels of each FE, numbered once (fe_key_sql()); every working source
  # joins them to carry the level numbers of its rows, by which the FE values
  # are read
  key_joins = idx_select = level_idx = character(0)
  if (length(fe)) {
    k = seq_along(fe)
    step[["fe_index"]] = tryCatch(
      fe_index(conn, vapply(fe, function(f) tmp[["create"]](fe_key_sql(f, from_statement)), character(1))),
      error = fe_failed
    )
    key = step[["fe_index"]][["tables"]]
    key_joins = sprintf("LEFT JOIN %1$s dbreg_l%2$d ON t.%3$s = dbreg_l%2$d.dbreg_key", key, k, fe)
    level_idx = sprintf("dbreg_l%d.dbreg_idx", k)
    idx_select = sprintf("%s AS dbreg_fes_i%d", level_idx, k)
  }

  # The state of the iterations: eta = x'b + c + offset + the FE values, the
  # sum of `terms`. A term is FE k's value in a table of FE values (`table`,
  # read at dbreg_idx = level number + `offset`): the linear combination `coef` of
  # its columns `cols`. A direct solve leaves the FE values of each column of
  # Z (those of z less those of X times b, as Z was centered at `mu`), so the
  # state after a step reads them where the solve left them, without
  # copies. eta is linear in the state, so step halving averages the terms of
  # two states; a halved state, once accepted, is written to a table per FE.
  frame_state = function(frame, b) {
    fv = frame[["fe_values"]]
    terms = lapply(seq_along(fe), function(k) {
      list(k = k, table = fv[["tables"]][k], offset = fv[["offsets"]][k], cols = sprintf("dbreg_g%d", seq_along(fv[["mu"]]) - 1L), coef = c(1, -b))
    })
    list(b = b, c = fv[["mu"]][1] - sum(b * fv[["mu"]][-1]), terms = terms)
  }
  # The SQL of the terms over the level numbers `idx` (one per FE): their
  # joins and values (0 for a level without one)
  terms_sql = function(terms, idx) {
    alias = sprintf("dbreg_a%d", seq_along(terms))
    list(
      joins = vapply(seq_along(terms), function(i) {
        tm = terms[[i]]
        sprintf("LEFT JOIN %s %s ON %s = %s.dbreg_idx", tm[["table"]], alias[i], fe_level_idx(idx[tm[["k"]]], tm[["offset"]]), alias[i])
      }, character(1)),
      values = vapply(seq_along(terms), function(i) {
        sprintf("COALESCE(%s, 0)", sql_linear_predictor(paste0(alias[i], ".", terms[[i]][["cols"]]), terms[[i]][["coef"]]))
      }, character(1))
    )
  }
  state_tables = function(state) unique(vapply(state[["terms"]], `[[`, character(1), "table"))
  # The linear predictor of a state
  state_eta = function(state) {
    ts = terms_sql(state[["terms"]], level_idx)
    list(
      eta = sql_linear_predictor(
        c(x_sql, ts[["values"]], offset),
        c(state[["b"]], rep(1, length(ts[["values"]]) + length(offset))), state[["c"]]
      ),
      joins = c(key_joins, ts[["joins"]]),
      select = idx_select,
      tables = state_tables(state)
    )
  }
  halfway = function(old, new) {
    terms = c(
      lapply(old[["terms"]], function(tm) utils::modifyList(tm, list(coef = tm[["coef"]] / 2))),
      lapply(new[["terms"]], function(tm) utils::modifyList(tm, list(coef = tm[["coef"]] / 2)))
    )
    # (terms of the same columns add up: repeated halvings join each table once)
    id = vapply(terms, function(tm) paste(tm[["k"]], tm[["table"]], tm[["offset"]], paste(tm[["cols"]], collapse = ",")), character(1))
    terms = lapply(split(terms, factor(id, unique(id))), function(same) {
      utils::modifyList(same[[1]], list(coef = Reduce(`+`, lapply(same, `[[`, "coef"))))
    })
    list(
      b = (old[["b"]] + new[["b"]]) / 2,
      c = (old[["c"]] + new[["c"]]) / 2,
      terms = unname(terms)
    )
  }
  # A state with one term per FE: an accepted halved state is written to a
  # table per FE (held), so that the terms don't pile up over the iterations.
  # Where temporary tables don't hold rows (dialect_temp_tables_hold_rows()),
  # every state is, from R, before its rows are evaluated, so that the tables
  # of one iteration aren't built on those of the last.
  hold_rows = dialect_temp_tables_hold_rows(conn)
  materialize = function(state) {
    ks = vapply(state[["terms"]], `[[`, numeric(1), "k")
    if (!length(ks) || (hold_rows && !anyDuplicated(ks))) {
      return(state)
    }
    state[["terms"]] = lapply(seq_along(fe), function(k) {
      ts = terms_sql(state[["terms"]][ks == k], rep("l.dbreg_idx", length(fe)))
      sql = paste0(
        "SELECT l.dbreg_idx, ", paste(c(ts[["values"]], "0"), collapse = " + "), " AS dbreg_a FROM ",
        key[k], " l ", paste(ts[["joins"]], collapse = " ")
      )
      tb = if (hold_rows) tmp[["create"]](sql) else tmp[["write"]](as.data.frame(lapply(dbGetQuery(conn, sql), as.numeric)))
      live[["held"]] = c(live[["held"]], tb)
      list(k = k, table = tb, offset = 0, cols = "dbreg_a", coef = 1)
    })
    state
  }

  # A pass over the rows at a linear predictor `lp`: their working columns
  # and their deviance (see glm_deviance()). With FE, the rows go to a table
  # with the columns of a direct solve (fe_solver_base_select()), from which
  # the next frame solves if the step is accepted; without, the moments of
  # the next step are summed with the deviance, in one query.
  evaluate = function(lp) {
    if (length(fe)) {
      tb = tmp[["create"]](paste0(
        "SELECT ", paste(c(fe_solver_base_select(step, x_sql, sprintf("dbreg_fes_i%d", seq_along(fe))), "dbreg_dev", "dbreg_over", "dbreg_at_bound"), collapse = ", "),
        " ", working_from(lp)
      ))
      dev = glm_deviance(db_query(conn, paste0("SELECT ", paste(glm_deviance_terms, collapse = ", "), " FROM ", tb)))
      return(list(lp = lp, base = tb, dev = dev))
    }
    frame = no_fe_frame(lp)
    m = moments(frame)
    list(lp = lp, frame = frame, m = m, dev = glm_deviance(m[["df"]]))
  }
  no_fe_frame = function(lp) {
    step[["from_statement"]] = working_from(lp)
    dev_cols = c("dbreg_dev", "dbreg_over", "dbreg_at_bound")
    frame = build_base_frame(step, c(x_sql, dev_cols), c(x_names, dev_cols))
    frame[["prefix_terms"]] = c(frame[["prefix_terms"]], glm_deviance_terms)
    frame
  }
  drop_pass = function(pass) if (!is.null(pass[["base"]])) tmp[["drop"]](pass[["base"]])
  # Drops the held FE values that neither `state` nor the linear predictor
  # of a live pass reads (a table built from a source is read while it lives:
  # Spark's cached views)
  release = function(state, ...) {
    used = c(state_tables(state), unlist(lapply(list(...), function(p) p[["lp"]][["tables"]])))
    tmp[["drop"]](setdiff(live[["held"]], used))
    live[["held"]] = intersect(live[["held"]], used)
  }

  # The first step starts from glm()'s starting values; as in feglm(), the
  # reference state of its step halving is eta = 1e-5 plus the offset, and
  # its reference deviance that of eta = 1e-5
  old = list(b = 0, c = 1e-5, terms = list())
  dev_old = glm_deviance(db_query(conn, paste0("SELECT ", paste(glm_deviance_terms, collapse = ", "), " ", working_from(list(eta = "1e-05")))))
  pass = evaluate(list(eta = glm_fill(fsql[["start"]], y = y_sql, w = pw), joins = key_joins, select = idx_select))
  frame_pass = NULL
  dropped = character(0)
  x_center = NULL
  converged = FALSE
  halvings = 0L
  for (iter in seq_len(max_iter)) {
    step[["from_statement"]] = working_from(pass[["lp"]])
    if (length(fe)) {
      # The previous frame (which didn't converge) goes before the next solve,
      # rows first; its FE values stay while the state reads them
      if (!is.null(frame)) {
        keep = frame[["fe_values"]][["value_tables"]]
        frame[["cleanup"]](keep)
        live[["held"]] = c(live[["held"]], keep)
        drop_pass(frame_pass)
        frame = NULL
      }
      frame = tryCatch(
        build_fe_solver_frame(step, x_sql, x_names, max_collect = fe_opts[["max_collect"]], base = pass[["base"]]),
        error = fe_failed
      )
      frame_pass = pass
      m = moments(frame)
    } else {
      frame = pass[["frame"]]
      m = pass[["m"]]
    }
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
        frame = no_fe_frame(pass[["lp"]])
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
      frame_state(frame, b)
    } else {
      list(b = b, c = if (intercept) coef[["(Intercept)"]] else 0, terms = list())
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
    new = materialize(new)
    cand = evaluate(state_eta(new))
    dev = cand[["dev"]]
    dev_evol = dev - dev_old
    h = 0L
    step_converged = is.finite(dev) && (abs(dev_evol) < tol || abs(dev_evol) / (0.1 + abs(dev)) < tol)
    while (!step_converged && (!is.finite(dev) || dev > dev_old)) {
      if (h == max_iter && !is.finite(dev)) {
        stop(sprintf("[dbreg] IRLS diverged at iteration %d: step halving found no finite deviance.", iter), call. = FALSE)
      }
      if (h == max_iter || (iter == 1 && is.finite(dev) && h >= 2)) break
      h = h + 1L
      drop_pass(cand)
      new = halfway(old, new)
      cand = evaluate(state_eta(new))
      dev = cand[["dev"]]
    }
    if (h) {
      halvings = halvings + h
      dev_evol = Inf
      new = materialize(new)
    }
    old = new
    dev_old = dev
    pass = cand
    release(old, pass, frame_pass)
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
  # frame (level, value) per FE, in the order of `fe`, read once
  fe_values = NULL
  if (length(fe)) {
    ks = vapply(old[["terms"]], `[[`, numeric(1), "k")
    fe_values = list(constant = old[["c"]], values = lapply(seq_along(fe), function(k) {
      ts = terms_sql(old[["terms"]][ks == k], rep("l.dbreg_idx", length(fe)))
      v = dbGetQuery(conn, paste0(
        "SELECT l.dbreg_key, ", if (length(ts[["values"]])) paste(ts[["values"]], collapse = " + ") else "0", " AS dbreg_a FROM ",
        key[k], " l ", paste(ts[["joins"]], collapse = " "), " ORDER BY l.dbreg_idx"
      ))
      lev = v[["dbreg_key"]]
      value = as.numeric(v[["dbreg_a"]])
      value[is.na(value)] = 0
      out = data.frame(level = fe_level_key(lev), value = value)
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
  # i.e. the last step's RSS over it) times (n - 1) / (n - K). Recompute
  # the RSS from row residuals when its moment formula cancels.
  dispersion = if (fixed_dispersion) {
    1
  } else {
    fit_rss(fit, frame, "dbreg_z", S, step) / df_res
  }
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
  est[["vcov"]] = fix_multiway_vcov(est[["vcov"]])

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
    fe_values = fe_values,
    factor_levels = design[["factor_levels"]]
  )
}
