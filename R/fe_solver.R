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
#' The levels of each FE are numbered once, in a table (`dbreg_key`,
#' `dbreg_idx`) per FE (see [fe_key_sql()]), and each row carries its level
#' numbers (`dbreg_fes_i1`, ...), so the sums and crosstabs below group by
#' integers without joins.
#'
#' @inheritParams build_demean_frame
#' @param max_collect Largest number of crosstab rows to read into R (the
#'   `dbreg.fe_max_crosstab` option, on backends other than DuckDB); above
#'   it the solve is not attempted (`dbreg_fe_unsolved`, so `"auto"` falls
#'   back to alternating projections).
#' @param base Optional table of the rows, with the columns of
#'   [fe_solver_base_select()], that the caller owns (GLMs build it from each
#'   step's linear predictor). It then needs `inputs[["fe_index"]]`, the
#'   [fe_index()] of the level tables its level numbers refer to. By default
#'   both are built here from `from_statement`.
#' @return The frame (see `R/frames.R`), whose `cleanup(keep)` drops the
#'   temporary tables it created but `keep`, and `fe_values`: `mu` (the means
#'   Z was centered at) and, for each FE in the order of `fe`, the `tables`
#'   holding its values (`dbreg_idx`, then `dbreg_g0`, `dbreg_g1`, ... for the
#'   columns of Z, `dbreg_g0` that of y; names that can't clash with the
#'   columns of the data they are joined to) and the `offsets` added to its
#'   level number to give `dbreg_idx`;
#'   `value_tables` lists these tables once each.
#' @keywords internal
build_fe_solver_frame = function(inputs, x_sql, x_names, tag = "dbreg", max_collect = Inf, base = NULL) {
  env2env(
    inputs,
    environment(),
    c("conn", "fe", "yvar", "weights", "cluster_var", "verbose", "from_statement")
  )
  backend = detect_backend(conn)
  vars = c(yvar, x_names)
  nv = length(vars)
  j = seq_len(nv) - 1L # columns of Z: 0 is y
  ic = sprintf("dbreg_fes_i%d", seq_along(fe)) # level numbers of the rows

  seed = paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sprintf("%06d", sample.int(1e6, 1)))
  created = new.env() # temp tables, shared by tmp() and cleanup()
  created[["tables"]] = character(0)
  tmp = function(stem) {
    nm = dialect_temp_name(backend, paste0("dbreg_fes_", stem, "_", seed))
    created[["tables"]] = c(nm, created[["tables"]]) # dropped in reverse order of creation
    nm
  }
  cleanup = function(keep = character(0)) {
    for (tb in setdiff(created[["tables"]], keep)) dialect_drop_table(backend, conn, tb)
    created[["tables"]] = intersect(created[["tables"]], keep)
  }
  ok = FALSE
  on.exit(if (!ok) cleanup(), add = TRUE)
  q = function(sql) dbGetQuery(conn, sql)

  # The levels of each FE and the rows (identifiers, Z as double, weights and
  # level numbers), once
  index = inputs[["fe_index"]]
  if (!is.null(base) && is.null(index)) {
    stop("build_fe_solver_frame(): `base` needs inputs[[\"fe_index\"]].", call. = FALSE)
  }
  if (is.null(base)) {
    index = fe_index(conn, vapply(seq_along(fe), function(k) {
      tb = tmp(sprintf("key%d", k))
      dialect_create_temp_table(backend, conn, tb, fe_key_sql(fe[k], from_statement))
      tb
    }, character(1)))
    base = tmp("base")
    key = sprintf("dbreg_k%d", seq_along(fe))
    dialect_create_temp_table(backend, conn, base, paste0(
      "SELECT ", paste(fe_solver_base_select(inputs, x_sql, sprintf("%s.dbreg_idx", key)), collapse = ", "),
      " FROM (SELECT * ", from_statement, ") t ",
      paste(sprintf("LEFT JOIN %s %s ON t.%s = %s.dbreg_key", index[["tables"]], key, fe, key), collapse = " ")
    ))
  }
  G = index[["G"]]
  zc = sprintf("dbreg_fes_z%d", j)

  # Center Z at its weighted means, so that large constant offsets don't swamp
  # the residual scale of the solve (FE absorb constants: E is unchanged)
  mu = as.numeric(q(paste0(
    "SELECT ", paste(sprintf("SUM(dbreg_fes_w * %s) / SUM(dbreg_fes_w) AS m%d", zc, j), collapse = ", "),
    " FROM ", base, " WHERE dbreg_fes_w > 0"
  ))[1, ])
  zcm = sprintf("(%s - %.17g)", zc, mu)

  # One FE (GLMs): its values are the weighted means of Z by level, a1 = D1^-1 s
  if (length(fe) == 1L) {
    tables = tmp("v1")
    offsets = 0
    dialect_create_temp_table(backend, conn, tables, paste0(
      "SELECT ", ic[1], " AS dbreg_idx, ", paste(sprintf("SUM(dbreg_fes_w * %s) / SUM(dbreg_fes_w) AS dbreg_g%d", zcm, j), collapse = ", "),
      " FROM ", base, " WHERE dbreg_fes_w > 0 GROUP BY ", ic[1]
    ))
    if (verbose) {
      message(sprintf("[%s] Direct FE solver: %s (%s levels), by its means", tag, fe[1], prettyNum(G[1], big.mark = ",")))
    }
  } else {
    # Weights and sums of Z per level of each FE (levels with positive weight)
    sums = paste(sprintf("SUM(dbreg_fes_w * %s) AS s%d", zcm, j), collapse = ", ")
    level_sql = function(k) {
      paste0(
        "SELECT ", ic[k], " AS idx, SUM(dbreg_fes_w) AS n, COUNT(*) AS cnt, ", sums,
        " FROM ", base, " WHERE dbreg_fes_w > 0 GROUP BY ", ic[k]
      )
    }
    # Keep the largest FE's summaries for the SQL backsolve; R reads the
    # other FEs' summaries once.
    big = which.max(G)
    others = setdiff(seq_along(fe), big)
    lv = tmp(sprintf("lev%d", big))
    dialect_create_temp_table(backend, conn, lv, level_sql(big))
    offset = c(0, cumsum(G[others]))[seq_along(others)]
    gidx = function(o, alias) sprintf("(%s.%s + %.0f)", alias, ic[others[o]], offset[o])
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
    # Columns `cols` of the level summaries of FE k, one row per level (0 for
    # levels without weight, which have no row). The largest FE's are read
    # from its temp table, and only its weights (often millions of levels);
    # the others' are aggregated directly
    per_level = function(k, cols) {
      sql = if (k == big) {
        paste0("SELECT idx, ", paste(cols, collapse = ", "), " FROM ", lv)
      } else {
        level_sql(k)
      }
      x = num(q(sql))
      out = matrix(0, G[k], length(cols), dimnames = list(NULL, cols))
      out[x[["idx"]], ] = as.matrix(x[cols])
      out
    }
    oth = lapply(others, per_level, cols = c("n", "cnt", paste0("s", j)))
    d = as.numeric(unlist(lapply(oth, function(x) x[, "n"])))
    m = length(d)
    vals = tmp(sprintf("v%d", big))
    # (levels without weight have empty rows in N1, which the 1 leaves empty)
    n1 = per_level(big, "n")[, 1]
    n1[n1 == 0] = 1
    cnt = as.numeric(unlist(lapply(oth, function(x) x[, "cnt"])))
    B = do.call(rbind, lapply(oth, function(x) x[, paste0("s", j), drop = FALSE]))

    # Crosstab of FE 1 with the others (kept, for a1), read as a sparse N1
    # (one SELECT per other FE, each reading base once: MySQL
    # can't read a temp table twice in one query, see dialect_create_temp_union())
    ct = tmp("ct")
    dialect_create_temp_union(backend, conn, ct, vapply(seq_along(others), function(o) paste0(
      "SELECT b.", ic[big], " AS bi, ", gidx(o, "b"), " AS idx, SUM(b.dbreg_fes_w) AS n FROM ", base, " b ",
      "WHERE b.dbreg_fes_w > 0 GROUP BY b.", ic[big], ", b.", ic[others[o]]
    ), character(1)))
    n_collect = 0
    if (is.finite(max_collect)) {
      n_collect = as.numeric(q(paste0("SELECT COUNT(*) AS n FROM ", ct))[["n"]])
      collect_cap(n_collect)
    }
    # (sorted by column, then row, in R: column pointers, no validity check)
    nt = q(paste0("SELECT bi, idx, n FROM ", ct))
    bi = as.integer(nt[["bi"]])
    ci = as.integer(nt[["idx"]])
    o = order(ci, bi, method = "radix")
    N1 = Matrix::sparseMatrix(
      i = bi[o], p = c(0L, cumsum(tabulate(ci, m))), x = as.numeric(nt[["n"]])[o],
      dims = c(G[big], m), check = FALSE
    )
    nt = bi = ci = o = NULL

    # Crosstabs among the other FE
    O = Matrix::sparseMatrix(i = integer(0), j = integer(0), x = numeric(0), dims = c(m, m))
    pairs = if (length(others) > 1) utils::combn(length(others), 2, simplify = FALSE) else list()
    for (pr in pairs) {
      a = pr[1]
      b = pr[2]
      pair_sql = paste0(
        "SELECT ", gidx(a, "r"), " AS i, ", gidx(b, "r"), " AS j, SUM(r.dbreg_fes_w) AS n FROM ", base, " r ",
        "WHERE r.dbreg_fes_w > 0 GROUP BY r.", ic[others[a]], ", r.", ic[others[b]]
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

    # N1' D1^-1 s, in the database (0 for levels not in ct, without weight)
    pq = num(q(paste0(
      "SELECT c.idx, ", paste(sprintf("SUM(c.n * l.s%d / l.n) AS p%d", j, j), collapse = ", "),
      " FROM ", ct, " c JOIN ", lv, " l ON c.bi = l.idx GROUP BY c.idx"
    )))
    P = matrix(0, m, nv)
    P[pq[["idx"]], ] = as.matrix(pq[paste0("p", j)])
    pq = NULL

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
    # in double precision. (Levels without weight: d_l = 0, also 0.)
    diagS = d - as.numeric(Matrix::crossprod(N1^2, 1 / n1))
    absorbed = diagS <= (cnt + diff(N1@p)) * .Machine[["double.eps"]] * d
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
    dialect_write_temp_table(backend, conn, gt, stats::setNames(data.frame(seq_len(m), sol[["x"]]), c("dbreg_idx", sprintf("dbreg_g%d", j))))
    if (!fe_values_stored(conn, gt, m)) {
      fe_unsolved("the database did not store the solved FE values as sent (a driver that miswrites rows)")
    }
    dialect_create_temp_table(backend, conn, vals, paste0(
      "SELECT l.idx AS dbreg_idx, ",
      paste(sprintf("(l.s%d - COALESCE(t.c%d, 0)) / l.n AS dbreg_g%d", j, j, j), collapse = ", "),
      " FROM ", lv, " l LEFT JOIN (SELECT c.bi, ", paste(sprintf("SUM(c.n * g.dbreg_g%d) AS c%d", j, j), collapse = ", "),
      " FROM ", ct, " c JOIN ", gt, " g ON c.idx = g.dbreg_idx GROUP BY c.bi) t ON l.idx = t.bi"
    ))

    # (the level sums and the crosstab are read no more: dropped now rather
    # than with the frame, as the crosstab has about as many rows as the data)
    for (tb in c(ct, lv)) dialect_drop_table(backend, conn, tb)
    created[["tables"]] = setdiff(created[["tables"]], c(ct, lv))

    # The tables of the FE values, in the order of `fe`, read at dbreg_idx = level
    # number + offset. The other FE are read from gt, indexed over all of them;
    # where a query can't read a temp table twice, a table per FE when there are
    # several.
    offsets = numeric(length(fe))
    tables = character(length(fe))
    tables[big] = vals
    for (o in seq_along(others)) {
      if (length(others) == 1L || dialect_reopens_temp_table(backend)) {
        tables[others[o]] = gt
        offsets[others[o]] = offset[o]
      } else {
        tables[others[o]] = tmp(sprintf("v%d", others[o]))
        dialect_create_temp_table(backend, conn, tables[others[o]], paste0(
          "SELECT dbreg_idx - ", sprintf("%.0f", offset[o]), " AS dbreg_idx, ", paste(sprintf("dbreg_g%d", j), collapse = ", "), " FROM ", gt,
          " WHERE dbreg_idx > ", sprintf("%.0f", offset[o]), " AND dbreg_idx <= ", sprintf("%.0f", offset[o] + G[others[o]])
        ))
      }
    }
  }

  # The demeaned rows: Z less the FE values of each row (levels without
  # weight have no value: 0, as in fixest)
  alias = sprintf("f%d", seq_along(fe))
  tilde = sprintf(
    "(b.%s - %.17g - %s) AS %s_tilde",
    zc, mu, vapply(j, function(jj) paste(sprintf("COALESCE(%s.dbreg_g%d, 0)", alias, jj), collapse = " - "), character(1)), vars
  )
  joins = sprintf("LEFT JOIN %s %s ON %s = %s.dbreg_idx", tables, alias, fe_level_idx(paste0("b.", ic), offsets), alias)
  id_cols = unique(c(fe, cluster_var))
  id_cols = id_cols[!is.na(id_cols) & id_cols != ""]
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
    # (the levels of each FE: those of its level table, without missing values)
    prefix_terms = c(
      dialect_count(conn, alias = "n_total"),
      sprintf("%.0f AS n_fe%d", G, seq_along(fe))
    ),
    inline_demean = TRUE,
    ap_tol = 0, # (no AP: only rounding noise left, see absorbed_regressors())
    cleanup = cleanup,
    fe_values = list(mu = mu, tables = tables, offsets = offsets, value_tables = unique(tables))
  )
}

# SQL of the level number plus an offset (0: none)
fe_level_idx = function(idx_sql, offsets) {
  ifelse(offsets == 0, idx_sql, sprintf("(%s + %.0f)", idx_sql, offsets))
}

#' Levels of a fixed effect
#'
#' `fe_key_sql()` numbers the levels of `fe` among the rows of
#' `from_statement`, in the order of their values: one row per level,
#' `dbreg_key` (the value) and `dbreg_idx` (1, 2, ...). `fe_index()` reads the
#' number of levels of such tables, and stops with `dbreg_fe_unsolved` if a
#' level is missing (`drop_missings = FALSE`).
#'
#' @param fe FE column.
#' @param from_statement FROM clause of the rows.
#' @keywords internal
fe_key_sql = function(fe, from_statement) {
  paste0(
    "SELECT ", fe, " AS dbreg_key, ROW_NUMBER() OVER (ORDER BY ", fe, ") AS dbreg_idx FROM (SELECT ", fe, " ",
    from_statement, ") t GROUP BY ", fe
  )
}

#' @rdname fe_key_sql
#' @param conn Database connection.
#' @param tables Tables of `fe_key_sql()`, one per FE.
#' @return `fe_index()`: list(tables, G), G the numbers of levels.
fe_index = function(conn, tables) {
  # (one query, each table read once)
  sizes = dbGetQuery(conn, paste(sprintf(
    "SELECT %d AS k, COUNT(*) AS g, COUNT(*) - COUNT(dbreg_key) AS n_null FROM %s", seq_along(tables), tables
  ), collapse = " UNION ALL "))
  sizes = sizes[order(sizes[["k"]]), ]
  if (any(as.numeric(sizes[["n_null"]]) > 0)) {
    fe_unsolved("missing fixed effect values")
  }
  list(tables = tables, G = as.numeric(sizes[["g"]]))
}

#' Columns of the rows of a direct FE solve
#'
#' The FE and cluster identifiers, Z (the outcome and regressors) as double
#' (`dbreg_fes_z0` for y, then one per regressor), the weights (`dbreg_fes_w`)
#' and the level numbers of the FE (`dbreg_fes_i1`, ...).
#'
#' @param inputs Inputs environment.
#' @param x_sql SQL expressions of the regressors.
#' @param idx_sql SQL of the level number of each FE.
#' @return SELECT list.
#' @keywords internal
fe_solver_base_select = function(inputs, x_sql, idx_sql) {
  env2env(inputs, environment(), c("conn", "fe", "yvar", "weights", "cluster_var"))
  id_cols = unique(c(fe, cluster_var))
  id_cols = id_cols[!is.na(id_cols) & id_cols != ""]
  weights_expr = sql_weight_expr(weights)
  if (is.null(weights_expr)) weights_expr = "1.0"
  # (the outcome and regressors only as doubles: the solve and the demeaned
  # rows read nothing else)
  c(
    id_cols,
    sprintf("%s AS dbreg_fes_z%d", dialect_cast_double(conn, c(yvar, x_sql)), seq_along(c(yvar, x_sql)) - 1L),
    sprintf("%s AS dbreg_fes_w", dialect_cast_double(conn, weights_expr)),
    sprintf("%s AS dbreg_fes_i%d", idx_sql, seq_along(fe))
  )
}

# Whether the uploaded FE values hold dbreg_idx = 1, ..., m once each. Every
# later join is on it, so a driver that stores other rows than the ones sent (the
# Databricks ODBC driver has, in batched inserts, without an error) would
# drop and duplicate observations silently.
fe_values_stored = function(conn, table, m) {
  stored = dbGetQuery(conn, paste0(
    "SELECT ", dialect_count(conn, alias = "n"), ", ", dialect_count(conn, "dbreg_idx", distinct = TRUE, alias = "n_distinct"),
    ", MIN(dbreg_idx) AS lo, MAX(dbreg_idx) AS hi FROM ", table
  ))
  stored = vapply(stored, as.numeric, numeric(1))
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
