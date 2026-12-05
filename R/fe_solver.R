# Fixed effects from sufficient statistics: a direct solver for the "demean"
# strategy when the fixed effects can't be swept out analytically (two FE
# that are unbalanced or weighted, or three or more FE). It replaces the
# alternating projections (AP) of dbreg_alternating_projections(), which need
# one pass over the rows per cycle and many cycles when the FE are poorly
# connected (e.g. workers who rarely change firms).
#
# Model: z = F a + e for every column z of Z = [y, X], weights w, with F the
# dummies of the FE. The FE values a solve the normal equations K a = F'Wz,
# K = F'WF. Order the FE so that FE 1 has the most levels and write
#
#   K = | D1   N1 |      D1 = diag(n_i)   weights per level of FE 1
#       | N1'  A  |      N1               crosstab of FE 1 with the others
#                        A  = diag(d) + crosstabs among the other FE
#
# FE 1 is eliminated exactly (its block is diagonal):
#
#   S a2 = r,  S = A - N1' D1^-1 N1,  r = B - N1' D1^-1 s
#   a1 = D1^-1 (s - N1 a2)
#
# with s and B the sums of w z within the levels of FE 1 and of the others.
# Only the reduced system, over the levels of the other FE, is solved in R.
# The sums of FE 1 (one row per level, often millions) stay in the database,
# and so does a1, computed there from a2.
#
# S is sparse, symmetric and positive semi-definite. It is singular: in each
# connected component, a constant can move between FE 1 and any other FE.
# One level of each other FE per component is set to 0 (a reference), which
# leaves S nonsingular unless the FE are nested or assigned round robin. Any
# solution gives the same demeaned values, so that remaining redundancy needs
# no treatment: conjugate gradients stay in the range of S on such a
# (consistent) system.
#
# S is applied without being formed: one product with N1 and one with its
# transpose per iteration. Forming it costs about sum_i k_i^2 operations (k_i
# the levels row i of N1 touches) and makes each later product cheaper when
# many rows of N1 meet the same pairs of levels (workers and firms), but far
# dearer when they meet many different ones (products sold in most stores:
# N1' D1^-1 N1 is then nearly dense). Which is cheaper depends on the number
# of iterations, unknown in advance, so the choice is that of the rent-or-buy
# problem: S is formed once the time spent without it reaches the cost of
# forming it, which costs at most twice the better choice in hindsight. Time
# is counted in operations, with those of forming S (a sparse product
# through Matrix, with its allocations) weighted 20 times those of a product
# without S: measured on several shapes of N1, an operation of forming S
# took 9 to 36 times as long.
# The iterations go on unchanged after the switch (the operator is the
# same). The preconditioner is the diagonal of S (Jacobi); a sparse Cholesky
# factor of S plus a small ridge is the last resort before falling back to
# AP, since it needs S formed and can fill in.
#
# The demeaned values E = Z - F a are then computed row by row in SQL, by
# joining the FE values to the rows. The moments E'WE are exact up to second
# order in the error of a (E'WE = Z'MZ + d'Kd, d the error of a, because
# F'WE* = 0 at the exact solution), so the accuracy of the solve barely
# matters for the coefficients, and the rows carry the demeaned values for
# the score pass of robust and clustered standard errors.

#' Demeaned estimation frame from a direct FE solve
#'
#' Same contract as the alternating projections branch of
#' [build_demean_frame()]: a `demeaned` CTE with the FE and cluster
#' identifiers, `dbreg_fes_w` and `<var>_tilde` columns, read from temporary tables
#' that `cleanup()` drops.
#'
#' @inheritParams build_demean_frame
#' @param max_collect Largest number of crosstab rows to read into R (the
#'   `dbreg.fe_max_crosstab` option, on backends other than DuckDB); above
#'   it the solve is not attempted (`dbreg_fe_unsolved`, so `"auto"` falls
#'   back to alternating projections).
#' @keywords internal
build_fe_solver_frame = function(inputs, x_sql, x_names, tag = "dbreg", max_collect = Inf) {
  env2env(
    inputs,
    environment(),
    c("conn", "fe", "yvar", "weights", "cluster_var", "verbose", "from_statement")
  )
  backend = detect_backend(conn)
  vars = c(yvar, x_names)
  nv = length(vars)
  j = seq_len(nv) - 1L # columns of Z: 0 is y
  weights_expr = sql_weight_expr(weights)
  if (is.null(weights_expr)) weights_expr = "1.0"
  dbl = function(x) dialect_cast_double(conn, x)

  seed = paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sprintf("%06d", sample.int(1e6, 1)))
  created = new.env() # temp tables, shared by tmp() and cleanup()
  created[["tables"]] = character(0)
  tmp = function(stem) {
    nm = dialect_temp_name(backend, paste0("dbreg_fes_", stem, "_", seed))
    created[["tables"]] = c(nm, created[["tables"]]) # dropped in reverse order of creation
    nm
  }
  cleanup = function() {
    for (tb in created[["tables"]]) dialect_drop_table(backend, conn, tb)
  }
  ok = FALSE
  on.exit(if (!ok) cleanup(), add = TRUE)
  q = function(sql) dbGetQuery(conn, sql)

  # The rows: identifiers, Z (as double) and the weights, once
  id_cols = unique(c(fe, cluster_var))
  id_cols = id_cols[!is.na(id_cols) & id_cols != ""]
  base = tmp("base")
  zc = sprintf("dbreg_fes_z%d", j)
  base_select = c(
    setdiff(id_cols, c(yvar, x_names)),
    sprintf("%s AS %s", yvar, yvar),
    sprintf("%s AS %s", x_sql, x_names),
    sprintf("%s AS %s", dbl(c(yvar, x_sql)), zc),
    sprintf("%s AS dbreg_fes_w", dbl(weights_expr))
  )
  # (an FE or cluster identifier that is also a regressor is selected once,
  # under the regressor's alias, which carries the same values)
  dialect_create_temp_table(backend, conn, base, paste0("SELECT ", paste(base_select, collapse = ", "), " ", from_statement))

  # Center Z at its weighted means, so that large constant offsets don't swamp
  # the residual scale of the solve (FE absorb constants: E is unchanged)
  mu = as.numeric(q(paste0(
    "SELECT ", paste(sprintf("SUM(dbreg_fes_w * %s) / SUM(dbreg_fes_w) AS m%d", zc, j), collapse = ", "),
    " FROM ", base, " WHERE dbreg_fes_w > 0"
  ))[1, ])
  zcm = sprintf("(%s - %.17g)", zc, mu)

  # Weights and sums of Z per level of each FE (levels with positive weight)
  sums = paste(sprintf("SUM(dbreg_fes_w * %s) AS s%d", zcm, j), collapse = ", ")
  lev = vapply(seq_along(fe), function(k) {
    tb = tmp(sprintf("lev%d", k))
    dialect_create_temp_table(backend, conn, tb, paste0(
      "SELECT ", fe[k], " AS dbreg_key, ROW_NUMBER() OVER (ORDER BY ", fe[k], ") AS idx, SUM(dbreg_fes_w) AS n, COUNT(*) AS cnt, ",
      sums, " FROM ", base, " WHERE dbreg_fes_w > 0 GROUP BY ", fe[k]
    ))
    tb
  }, character(1))
  sizes = lapply(lev, function(tb) q(paste0("SELECT COUNT(*) AS g, COUNT(*) - COUNT(dbreg_key) AS nulls FROM ", tb)))
  # (missing FE values, kept with drop_missings = FALSE: not a level here)
  if (any(vapply(sizes, function(x) as.numeric(x[["nulls"]]) > 0, logical(1)))) {
    fe_unsolved("missing fixed effect values")
  }
  G = vapply(sizes, function(x) as.numeric(x[["g"]]), numeric(1))
  # FE 1, the largest, stays in the database; the levels of the others are
  # indexed 1..m over all of them
  big = which.max(G)
  others = setdiff(seq_along(fe), big)
  lv = lev[big]
  lk = lev[others]
  offset = c(0, cumsum(G[others]))[seq_along(others)]
  gidx = function(o, alias) sprintf("(%s.idx + %.0f)", alias, offset[o])
  num = function(df) as.data.frame(lapply(df, as.numeric)) # (BIGINT may come back as integer64)
  # The crosstabs read into R, capped at max_collect rows. Each level of FE 1
  # meets at least one level of each other FE: a bound before any crosstab.
  collect_cap = function(n) {
    if (n > max_collect) {
      fe_unsolved(sprintf(
        "the FE crosstabs have at least %s rows to read into R, above dbreg.fe_max_crosstab = %s; raise it with options(dbreg.fe_max_crosstab = ...)%s",
        format(n, big.mark = ",", scientific = FALSE), format(max_collect, big.mark = ",", scientific = FALSE),
        # (GLMs have no Mundlak strategy)
        if (is.null(inputs[["family"]])) ", or consider strategy = \"mundlak\"" else ""
      ))
    }
  }
  collect_cap(G[big] * length(others))
  n1 = as.numeric(q(paste0("SELECT n FROM ", lv, " ORDER BY idx"))[["n"]])
  oth = lapply(lk, function(tb) num(q(paste0("SELECT n, cnt, ", paste0("s", j, collapse = ", "), " FROM ", tb, " ORDER BY idx"))))
  # (with one FE there are no others: m = 0, and only a1 = D1^-1 s is left)
  d = as.numeric(unlist(lapply(oth, `[[`, "n")))
  cnt = as.numeric(unlist(lapply(oth, `[[`, "cnt")))
  B = do.call(rbind, c(list(matrix(0, 0, nv)), lapply(oth, function(x) as.matrix(x[sprintf("s%d", j)]))))
  m = length(d)

  # Crosstab of FE 1 with the others (kept, for a1), read as a sparse N1
  # (one SELECT per other FE, each reading base once: MySQL can't read a temp
  # table twice in one query, see dialect_create_temp_union())
  ct = tmp("ct")
  ct_sql = if (length(others)) {
    vapply(seq_along(others), function(o) paste0(
      "SELECT l.idx AS bi, t.idx, t.n FROM (",
      "SELECT b.", fe[big], " AS dbreg_key, ", gidx(o, "k"), " AS idx, SUM(b.dbreg_fes_w) AS n FROM ", base, " b JOIN ", lk[o],
      " k ON b.", fe[others[o]], " = k.dbreg_key WHERE b.dbreg_fes_w > 0 GROUP BY b.", fe[big], ", k.idx",
      ") t JOIN ", lv, " l ON t.dbreg_key = l.dbreg_key"
    ), character(1))
  } else {
    # One FE (GLMs): no crosstab rows, but the table's columns
    paste0("SELECT l.idx AS bi, 0 AS idx, l.n FROM ", lv, " l WHERE 1 = 0")
  }
  dialect_create_temp_union(backend, conn, ct, ct_sql)
  n_collect = 0
  if (is.finite(max_collect)) {
    n_collect = as.numeric(q(paste0("SELECT COUNT(*) AS n FROM ", ct))[["n"]])
    collect_cap(n_collect)
  }
  nt = num(q(paste0("SELECT bi, idx, n FROM ", ct)))
  N1 = Matrix::sparseMatrix(i = nt[["bi"]], j = nt[["idx"]], x = nt[["n"]], dims = c(length(n1), m))
  nt = NULL

  # Crosstabs among the other FE
  O = Matrix::sparseMatrix(i = integer(0), j = integer(0), x = numeric(0), dims = c(m, m))
  pairs = if (length(others) > 1) utils::combn(length(others), 2, simplify = FALSE) else list()
  for (pr in pairs) {
    a = pr[1]
    b = pr[2]
    pair_sql = paste0(
      "SELECT ", gidx(a, "ka"), " AS i, ", gidx(b, "kb"), " AS j, SUM(r.dbreg_fes_w) AS n FROM ", base, " r ",
      "JOIN ", lk[a], " ka ON r.", fe[others[a]], " = ka.dbreg_key JOIN ", lk[b], " kb ON r.", fe[others[b]], " = kb.dbreg_key ",
      "WHERE r.dbreg_fes_w > 0 GROUP BY ka.idx, kb.idx"
    )
    # (counted first only when the product of the level counts, a bound on its
    # rows, could exceed the cap; the rows read are what count against it)
    if (is.finite(max_collect) && n_collect + G[others[a]] * G[others[b]] > max_collect) {
      collect_cap(n_collect + as.numeric(q(paste0("SELECT COUNT(*) AS n FROM (", pair_sql, ") t"))[["n"]]))
    }
    x = num(q(pair_sql))
    n_collect = n_collect + nrow(x)
    O = O + Matrix::sparseMatrix(i = x[["i"]], j = x[["j"]], x = x[["n"]], dims = c(m, m))
  }

  # N1' D1^-1 s, in the database (every level of the others is in ct)
  P = as.matrix(num(q(paste0(
    "SELECT ", paste(sprintf("SUM(c.n * l.s%d / l.n) AS p%d", j, j), collapse = ", "),
    " FROM ", ct, " c JOIN ", lv, " l ON c.bi = l.idx GROUP BY c.idx ORDER BY c.idx"
  ))))

  # The reduced system S = diag(d) + O + O' - N1' D1^-1 N1 and its solve.
  #
  # References: in each connected component of the FE graph, one level of
  # each other FE is set to 0, which removes the null space a constant
  # moving between FE gives (it would grow without bound in the iterations).
  # The components depend only on which levels meet, so repeated solves on
  # the same rows (the iterations of a GLM, R/glm.R) reuse them while the
  # sparsity pattern is the same.
  pattern = list(dim(N1), N1@p, N1@i, O@p, O@i)
  cache = inputs[["fe_components_cache"]]
  comp = if (identical(cache[["pattern"]], pattern)) cache[["comp"]] else fe_components(N1, O, m)
  inputs[["fe_components_cache"]] = list(pattern = pattern, comp = comp)
  ref = !duplicated(paste(comp, rep(seq_along(others), G[others])))
  # Levels that FE 1 absorbs entirely (a FE nested in it): S_ll = d_l -
  # sum_i N_il^2 / n_i is zero up to rounding, and so is their row of S (S is
  # positive semi-definite); their value is arbitrary: 0, like a reference.
  # The bound is that of the rounding of the sums: d_l and N_il are sums of
  # cnt_l weights (SQL), and sum_i N_il^2 / n_i has k_l terms each at most
  # N_il, so the computed S_ll is within about (cnt_l + k_l) eps d_l of the
  # exact one. Below that, a level can't be told apart from an absorbed one
  # in double precision.
  diagS = d - Matrix::colSums(N1^2 / n1)
  absorbed = diagS <= (cnt + Matrix::colSums(N1 != 0)) * .Machine[["double.eps"]] * d
  r = B - P
  # Residuals are measured against the size of B and P, before they cancel:
  # for a column constant within FE 1 (absorbed by it), r is rounding noise,
  # and solved as soon as the residual is at that rounding
  scale = pmax(sqrt(colSums(B^2)) + sqrt(colSums(P^2)), .Machine[["double.xmin"]])
  sol = fe_solve_reduced(N1, n1, O, d, diagS, which(!ref & !absorbed), r, scale)
  # The residual of the full system (references and absorbed levels
  # included): a check of the references and of the absorbed levels too
  sol[["residual"]] = max(sqrt(colSums((fe_apply_s(N1, n1, O, d, sol[["x"]]) - r)^2)) / scale)
  N1 = O = NULL
  if (verbose) {
    message(sprintf(
      "[%s] Direct FE solver: %s (%s levels) eliminated, %s levels solved by %s, %d iterations, relative residual %.1e",
      tag, fe[big], prettyNum(G[big], big.mark = ","), prettyNum(m, big.mark = ","), sol[["method"]],
      sol[["iterations"]], sol[["residual"]]
    ))
  }
  if (!(sol[["residual"]] <= getOption("dbreg.fe_max_residual", 1e-6))) {
    fe_unsolved(sprintf("the reduced FE system was not solved (relative residual %.1e)", sol[["residual"]]))
  }

  # FE values: a2 uploaded, a1 = D1^-1 (s - N1 a2) in the database
  gt = tmp("g")
  gn = sprintf("g%d", j)
  dialect_write_temp_table(backend, conn, gt, stats::setNames(data.frame(seq_len(m), sol[["x"]]), c("idx", gn)))
  if (!fe_values_stored(conn, gt, m)) {
    fe_unsolved("the database did not store the solved FE values as sent (a driver that miswrites rows)")
  }
  vals = tmp(sprintf("v%d", big))
  dialect_create_temp_table(backend, conn, vals, paste0(
    "SELECT l.dbreg_key, ",
    paste(sprintf("(l.s%d - COALESCE(t.c%d, 0)) / l.n AS g%d", j, j, j), collapse = ", "),
    " FROM ", lv, " l LEFT JOIN (SELECT c.bi, ", paste(sprintf("SUM(c.n * g.g%d) AS c%d", j, j), collapse = ", "),
    " FROM ", ct, " c JOIN ", gt, " g ON c.idx = g.idx GROUP BY c.bi) t ON l.idx = t.bi"
  ))
  for (o in seq_along(others)) {
    vals[o + 1] = tmp(sprintf("v%d", others[o]))
    dialect_create_temp_table(backend, conn, vals[o + 1], paste0(
      "SELECT k.dbreg_key, ", paste(sprintf("g.%s", gn), collapse = ", "),
      " FROM ", lk[o], " k JOIN ", gt, " g ON ", gidx(o, "k"), " = g.idx"
    ))
  }

  # The demeaned rows: Z less the FE values of each row (levels without
  # weight have no value: 0, as in fixest)
  alias = sprintf("f%d", seq_along(vals))
  tilde = sprintf(
    "(b.%s - %.17g - %s) AS %s_tilde",
    zc, mu, vapply(j, function(jj) paste(sprintf("COALESCE(%s.g%d, 0)", alias, jj), collapse = " - "), character(1)), vars
  )
  joins = sprintf("LEFT JOIN %s %s ON b.%s = %s.dbreg_key", vals, alias, fe[c(big, others)], alias)
  ok = TRUE
  list(
    cte_sql = paste0(
      "WITH demeaned AS (\n  SELECT ", paste(c(sprintf("b.%s", id_cols), "b.dbreg_fes_w", tilde), collapse = ",\n    "),
      "\n  FROM ", base, " b\n  ", paste(joins, collapse = "\n  "), "\n)"
    ),
    cte_name = "demeaned",
    cols = stats::setNames(paste0(vars, "_tilde"), vars),
    weights_expr = "dbreg_fes_w",
    intercept = FALSE,
    cast = TRUE,
    prefix_terms = c(
      dialect_count(conn, alias = "n_total"),
      vapply(seq_along(fe), function(k) dialect_count(conn, fe[k], distinct = TRUE, alias = sprintf("n_fe%d", k)), character(1))
    ),
    ap_tol = 0, # (no AP: only rounding noise left, see absorbed_regressors())
    cleanup = cleanup,
    # the FE values of each column of Z, centered at `mu` (j = 0 is y), in a
    # table per FE (for GLMs: R/glm.R)
    fe_values = list(tables = vals, fe = fe[c(big, others)], mu = mu)
  )
}

# Whether the uploaded FE values hold idx = 1, ..., m once each. Every later
# join is on idx, so a driver that stores other rows than the ones sent (the
# Databricks ODBC driver has, in batched inserts, without an error) would
# drop and duplicate observations silently.
fe_values_stored = function(conn, table, m) {
  stored = dbGetQuery(conn, paste0(
    "SELECT ", dialect_count(conn, alias = "n"), ", ", dialect_count(conn, "idx", distinct = TRUE, alias = "n_distinct"),
    ", MIN(idx) AS lo, MAX(idx) AS hi FROM ", table
  ))
  stored = vapply(stored, as.numeric, numeric(1))
  # (one FE, as in GLMs: no levels solved, an empty table whose MIN() is NULL)
  if (m == 0) {
    return(isTRUE(stored[[1]] == 0))
  }
  isTRUE(all(stored == c(m, m, 1, m)))
}

# The direct solve can't be used here: build_demean_frame() falls back to AP
fe_unsolved = function(message) {
  stop(structure(class = c("dbreg_fe_unsolved", "error", "condition"), list(message = message, call = NULL)))
}

# Backends the direct solver is tested on (by the test suite or by hand: Spark
# on RISE, 2026-12). An error elsewhere is reported by fe_solver_report().
fe_solver_tested_backends = c("duckdb", "spark")

# Report of a direct solver error on an untested backend, with what an issue
# needs: backend, connection class, versions and the error itself
fe_solver_report = function(conn, backend, e) {
  pkg_version = function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
  conn_pkg = attr(class(conn), "package")
  if (is.null(conn_pkg)) conn_pkg = NA_character_
  sprintf(paste0(
    "The direct FE solver failed on the \"%s\" backend, which it is not yet tested on.\n",
    "Please report this at https://github.com/grantmcdermott/dbreg/issues with these details:\n",
    "  backend: %s (connection class %s%s)\n",
    "  dbreg %s, R %s\n",
    "  error: %s"
  ),
    backend, backend, class(conn)[1], if (is.na(conn_pkg)) "" else sprintf(", package %s %s", conn_pkg, pkg_version(conn_pkg)),
    pkg_version("dbreg"), getRversion(), conditionMessage(e)
  )
}

# S x = S applied to x, without forming S (O: the crosstabs among the other
# FE, one triangle)
fe_apply_s = function(N1, n1, O, d, x) {
  as.matrix(d * x + O %*% x + Matrix::crossprod(O, x) - Matrix::crossprod(N1, (N1 %*% x) / n1))
}

#' Solve the reduced FE system
#'
#' Solves `S x = r`, `S = diag(d) + O + O' - N1' D1^-1 N1`, on the levels
#' `keep` (the others are 0), by preconditioned conjugate gradients; see the
#' header of `R/fe_solver.R`.
#'
#' @param N1 Sparse crosstab of the largest FE with the others (G1 x m).
#' @param n1 Weights per level of the largest FE.
#' @param O Sparse crosstabs among the other FE (m x m, one triangle).
#' @param d Weights per level of the other FE.
#' @param diagS Diagonal of `S`.
#' @param keep Levels solved for.
#' @param r Right-hand sides (m x k).
#' @param scale Size of each column of `r` before cancellation: residuals
#'   are relative to it.
#' @param tol Relative residual at which a column is solved.
#' @param maxit Maximum iterations.
#' @return list(x (all levels, 0 outside `keep`), method, iterations)
#' @keywords internal
fe_solve_reduced = function(N1, n1, O, d, diagS, keep, r, scale = sqrt(colSums(r^2)), tol = getOption("dbreg.fe_tol", 1e-12),
                            maxit = getOption("dbreg.fe_max_iter", 5000L)) {
  x = matrix(0, nrow(r), ncol(r))
  if (!length(keep)) {
    return(list(x = x, method = "none", iterations = 0L))
  }
  rk = r[keep, , drop = FALSE]
  N1 = N1[, keep, drop = FALSE]
  O = O[keep, keep, drop = FALSE]
  dk = d[keep]
  # costs of a product without S and of forming S, in operations of the
  # former (an operation of forming S is ~20 times slower; see the header)
  cost_apply = (2 * Matrix::nnzero(N1) + 2 * Matrix::nnzero(O) + length(keep)) * ncol(r)
  cost_form = 20 * sum(as.numeric(Matrix::rowSums(N1 != 0))^2)
  # state shared by form() and apply_s(): S, whether its products are used,
  # whether forming it was tried, and the work spent without it
  st = new.env()
  st[["S"]] = NULL
  st[["use_s"]] = FALSE
  st[["tried"]] = FALSE
  st[["spent"]] = 0
  # keep: S is kept even when its products are dearer (for Cholesky)
  form = function(keep = FALSE) {
    st[["tried"]] = TRUE
    S = tryCatch(
      Matrix::forceSymmetric(Matrix::Diagonal(x = dk) + O + Matrix::t(O) - Matrix::crossprod(N1, N1 / n1), uplo = "U"),
      error = function(e) NULL # (e.g. memory: stay without it)
    )
    # (S denser than its parts, products with S dearer: not used for them)
    st[["use_s"]] = !is.null(S) && Matrix::nnzero(S) * ncol(r) <= cost_apply
    st[["S"]] = if (st[["use_s"]] || keep) S
    !is.null(st[["S"]])
  }
  apply_s = function(v) {
    if (st[["use_s"]]) {
      return(as.matrix(st[["S"]] %*% v))
    }
    st[["spent"]] = st[["spent"]] + cost_apply
    out = fe_apply_s(N1, n1, O, dk, v)
    if (!st[["tried"]] && st[["spent"]] >= cost_form) form()
    out
  }
  dinv = 1 / diagS[keep]
  sol = fe_pcg(apply_s, rk, function(v) v * dinv, tol, maxit, scale)
  sol[["method"]] = "Jacobi CG"
  if (sol[["residual"]] > tol && (!is.null(st[["S"]]) || form(keep = TRUE))) {
    S = st[["S"]]
    ds = as.numeric(Matrix::diag(S))
    ridge = pmax(1e-8 * ds + 1e-14 * max(ds), .Machine[["double.xmin"]])
    fac = tryCatch(Matrix::Cholesky(S + Matrix::Diagonal(x = ridge), perm = TRUE, LDL = FALSE), error = function(e) NULL)
    if (!is.null(fac)) {
      chol_sol = fe_pcg(apply_s, rk, function(v) as.matrix(Matrix::solve(fac, v, system = "A")), tol, maxit, scale, x0 = sol[["x"]])
      if (chol_sol[["residual"]] < sol[["residual"]]) {
        chol_sol[["iterations"]] = sol[["iterations"]] + chol_sol[["iterations"]]
        sol = chol_sol
        sol[["method"]] = "Jacobi, then Cholesky-preconditioned CG"
      }
    }
  }
  if (st[["use_s"]]) sol[["method"]] = paste(sol[["method"]], "(S formed)")
  x[keep, ] = sol[["x"]]
  sol[["x"]] = x
  sol
}

# Preconditioned conjugate gradients on the columns of r (operator `apply_s`,
# preconditioner `prec`, start `x0`; residuals relative to `scale`), keeping the best iterate of each
# column; stops at `tol`, at `maxit`, when no column improves for 20
# iterations (the rounding of a singular system), or when no positive
# curvature is left.
fe_pcg = function(apply_s, r, prec, tol, maxit, scale, x0 = NULL) {
  m = nrow(r)
  bnorm = pmax(scale, .Machine[["double.xmin"]])
  if (is.null(x0)) {
    x = matrix(0, m, ncol(r))
    res = r
  } else {
    x = x0
    res = r - apply_s(x0)
  }
  z = prec(res)
  p = z
  rz = colSums(res * z)
  it = 0L
  rel = sqrt(colSums(res^2)) / bnorm
  best = rel
  xbest = x
  stall = 0L
  while (any(rel > tol) && it < maxit) {
    it = it + 1L
    Sp = apply_s(p)
    den = colSums(p * Sp)
    # (no positive curvature left: rounding of a singular system)
    if (!any(den > 0 & rel > tol)) break
    alpha = ifelse(den > 0, rz / den, 0)
    x = x + sweep(p, 2L, alpha, `*`)
    res = res - sweep(Sp, 2L, alpha, `*`)
    rel = sqrt(colSums(res^2)) / bnorm
    better = rel < best
    xbest[, better] = x[, better]
    if (all(rel >= (1 - 1e-3) * best)) stall = stall + 1L else stall = 0L
    best = pmin(best, rel)
    if (stall >= 20L) break
    z = prec(res)
    rz_new = colSums(res * z)
    beta = ifelse(rz > 0, rz_new / rz, 0)
    p = z + sweep(p, 2L, beta, `*`)
    rz = rz_new
  }
  list(x = xbest, iterations = it, residual = max(best))
}

#' Connected components of the FE graph
#'
#' Labels the levels of the other FE by connected component of the graph of
#' all FE levels linked by the crosstabs `N1` and `O`.
#'
#' @param N1 Sparse crosstab of the largest FE with the others (G1 x m).
#' @param O Sparse crosstabs among the other FE (m x m).
#' @param m Number of levels of the other FE.
#' @return Integer component labels of the m levels.
#' @keywords internal
fe_components = function(N1, O, m) {
  # The levels a row of N1 touches are all connected: each is linked to the
  # first of them (a star), so the levels of the largest FE drop out of the
  # graph. Duplicate edges are removed, then union-find (hooking of roots,
  # pointer jumping) over the m levels.
  # (the transpose, column-compressed, lists the levels each row of N1
  # touches contiguously: no sort)
  Nt = Matrix::t(Matrix::drop0(N1))
  per_row = diff(Nt@p)
  aj = Nt@i + 1L
  starts = Nt@p[-length(Nt@p)]
  first = rep(aj[starts[per_row > 0] + 1L], per_row[per_row > 0])
  Ot = Matrix::summary(Matrix::drop0(O))
  u = c(aj, Ot[["i"]])
  v = c(first, Ot[["j"]])
  keep = u != v
  u = u[keep]
  v = v[keep]
  lo = pmin(u, v)
  hi = pmax(u, v)
  dup = duplicated(lo * (m + 1) + hi)
  lo = lo[!dup]
  hi = hi[!dup]
  i = c(lo, hi)
  j = c(hi, lo)
  # Hooking of roots: each root points to the smallest root it is linked
  # to, then labels are compressed to their roots; edges inside a
  # component are dropped as they appear
  lab = seq_len(m)
  repeat {
    ri = lab[i]
    rj = lab[j]
    inside = ri == rj
    i = i[!inside]
    j = j[!inside]
    ri = ri[!inside]
    rj = rj[!inside]
    down = ri > rj
    if (!any(down)) break
    o = order(ri[down], rj[down])
    head = !duplicated(ri[down][o])
    roots = ri[down][o][head]
    lab[roots] = pmin(lab[roots], rj[down][o][head])
    repeat {
      nxt = lab[lab]
      if (identical(nxt, lab)) break
      lab = nxt
    }
  }
  lab
}
