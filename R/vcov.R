# Variance-covariance and meat matrix computation
# These functions are shared across all dbreg strategies.

#' Compute variance-covariance matrix
#' @keywords internal
compute_vcov = function(
  vcov_type = "iid",
  strategy = "compress",
  XtX_inv,
  rss,
  df_res,
  nobs_orig, # N
  n_params = NULL, # K (for CR1 correction)
  X = NULL,
  rss_g = NULL,
  meat = NULL
) {
  if (vcov_type == "hc1") {
    if (strategy == "compress" && is.null(meat)) {
      # Compress strategy: HC1 with grouped residuals
      meat = crossprod(X, Diagonal(x = as.numeric(rss_g)) %*% X)
    }
    # meat should be provided for demean/mundlak/moments strategies
    if (is.null(meat)) {
      stop("HC1 requires meat matrix for non-compress strategies")
    }
    scale_hc1 = nobs_orig / df_res
    vcov_mat = scale_hc1 * (XtX_inv %*% meat %*% XtX_inv)
    attr(vcov_mat, "type") = "hc1"
  } else if (vcov_type == "cluster") {
    # Cluster-robust (CR1) standard errors
    if (is.null(meat)) {
      stop("Clustered SEs require a meat matrix from compute_score_meat()")
    }
    n_clusters = attr(meat, "n_clusters") # G, one per cluster dimension
    if (is.null(n_clusters)) {
      stop("Meat matrix missing n_clusters attribute")
    }
    if (is.null(n_params)) n_params = ncol(XtX_inv)
    # CR1 small-sample correction: (G/(G-1)) * ((N-1)/(N-K)), as in fixest,
    # with the smallest G of multiway clusters (fixest's G.df = "min")
    G = min(n_clusters)
    scale_cr1 = (G / (G - 1)) * ((nobs_orig - 1) / (nobs_orig - n_params))
    vcov_mat = scale_cr1 * (XtX_inv %*% meat %*% XtX_inv)
    attr(vcov_mat, "type") = "cluster"
    attr(vcov_mat, "n_clusters") = n_clusters
  } else {
    # IID case (same for all strategies)
    sigma2 = rss / df_res
    vcov_mat = sigma2 * XtX_inv
    attr(vcov_mat, "type") = "iid"
  }
  dimnames(vcov_mat) = dimnames(XtX_inv)
  vcov_mat
}

#' Make a multiway clustered vcov positive semi-definite
#'
#' A multiway clustered vcov (a signed sum of meats) need not be positive
#' semi-definite. As fixest, raise the eigenvalues of the reported block
#' (`keep`: rows, as names or a logical) to at least 1e-16, warning when that
#' changes it noticeably. Apply it to the final vcov, before the coefficient
#' table: after uncentering, and without FE dummies (fixest reports none).
#' Other vcovs are returned as they are.
#' @keywords internal
fix_multiway_vcov = function(V, keep = TRUE) {
  if (length(attr(V, "n_clusters")) < 2) return(V)
  B = as.matrix(V[keep, keep, drop = FALSE])
  e = eigen(B, symmetric = TRUE)
  if (all(e[["values"]] > 0)) return(V)
  fixed = tcrossprod(e[["vectors"]] %*% diag(pmax(e[["values"]], 1e-16), nrow(B)), e[["vectors"]])
  if (max(abs(B - fixed)) > 1e-8) {
    warning("[dbreg] The multiway clustered VCOV matrix is not positive semi-definite: ",
      "its negative eigenvalues were set to zero, as in fixest.", call. = FALSE)
  }
  V[keep, keep] = fixed
  V
}

#' Linear predictor as a SQL expression
#'
#' Pushes fitted coefficients back into the database as `b0 + b1*x1 + ...`.
#' This is the shared prediction scaffolding behind the score pass (residuals
#' for robust/clustered meat matrices), and can equally power out-of-sample
#' predictions or residualization steps in other estimators.
#'
#' @param x_sql Character vector of SQL column expressions.
#' @param beta Numeric coefficients aligned with `x_sql`.
#' @param intercept Optional numeric intercept.
#' @keywords internal
sql_linear_predictor = function(x_sql, beta, intercept = NULL) {
  # Coefficients as literals with an exponent, which SQL reads as doubles: a
  # plain decimal literal is a DECIMAL on DuckDB, and DECIMAL(18) times an
  # integer column overflows once the product reaches 10^3 (e.g. 3 * year)
  terms = c(
    if (!is.null(intercept)) sprintf("%.16e", intercept),
    if (length(x_sql)) sprintf("%.16e * %s", beta, x_sql)
  )
  if (!length(terms)) {
    return("0")
  }
  paste0("(", paste(terms, collapse = " + "), ")")
}

#' Compute HC1 or cluster-robust meat matrices via a SQL score pass
#'
#' Aggregates the score vectors `w * e * s` for one or more residuals `e`
#' (SQL expressions, typically `y - x'b` built with [sql_linear_predictor()])
#' that share the same score columns `s`:
#' - `vcov_type = "hc1"`: `sum_i w_i^2 e_i^2 s_i s_i'`
#' - `vcov_type = "cluster"`: sum over clusters g of `s_g s_g'`, where `s_g`
#'   is the sum of `w_i e_i s_i` over observations i in cluster g
#'
#' All residuals are scored in a single query. For OLS the score columns are
#' the regressors; for IV they are the instruments (shared by the 2SLS fit and
#' its first stages), while each residual is formed from its own regressors.
#'
#' @param inputs Inputs environment (for `conn`, `vcov_type_req` and
#'   `cluster_var`). Returns `NULL` when `vcov_type_req` is `"iid"`, since no
#'   meat matrix is needed.
#' @param frame Estimation frame (for `cte_sql`, `cte_name` and
#'   `weights_expr`); see [build_base_frame()].
#' @param resid_sql Named character vector of SQL residual expressions.
#' @param score_sql,score_names SQL expressions and names for the score columns.
#' @param score_intercept Logical. Include a constant score column (first).
#' @return Named list of meat matrices (one per residual) with dimnames
#'   `c("(Intercept)"?, score_names)`. Clustered meats carry `n_clusters`.
#' @keywords internal
compute_score_meat = function(
  inputs,
  frame,
  resid_sql,
  score_sql,
  score_names = score_sql,
  score_intercept = FALSE
) {
  env2env(inputs, environment(), c("conn", "cluster_var"))
  cte_sql = frame[["cte_sql"]]
  cte_name = frame[["cte_name"]]
  weights_expr = frame[["weights_expr"]]
  vcov_type = inputs[["vcov_type_req"]]
  if (!vcov_type %in% c("hc1", "cluster")) {
    return(NULL)
  }
  as_double = function(x) dialect_cast_double(conn, x)
  resid = as_double(resid_sql)
  s_sql = c(if (score_intercept) "1", score_sql)
  s_names = c(if (score_intercept) "(Intercept)", score_names)
  s_term = ifelse(s_sql == "1", NA_character_, as_double(s_sql))
  idx = seq_along(s_sql)
  sql_prod = function(...) {
    x = c(...)
    paste(x[!is.na(x)], collapse = " * ")
  }

  if (vcov_type == "hc1") {
    w_sq = if (is.null(weights_expr)) NULL else as_double(sprintf("(%s) * (%s)", weights_expr, weights_expr))
    # Project each expression once: a wide residual otherwise repeats twice
    # in every upper-triangle entry. Keep the original multiplication order.
    resid_alias = paste0("__dbreg_hc1_r", seq_along(resid))
    score_alias = rep(NA_character_, length(s_term))
    present = !is.na(s_term)
    score_alias[present] = paste0("__dbreg_hc1_s", idx[present])
    weight_alias = if (is.null(w_sq)) NULL else "__dbreg_hc1_w_sq"
    row_terms = c(
      paste(resid, "AS", resid_alias),
      if (any(present)) paste(s_term[present], "AS", score_alias[present]),
      if (!is.null(w_sq)) paste(w_sq, "AS", weight_alias)
    )
    rows_sql = paste0("(SELECT ", paste(row_terms, collapse = ", "), " FROM ", cte_name, ") dbreg_hc1_rows")
    if (isTRUE(frame[["inline_demean"]]) && dialect_inlines_projections(conn)) {
      # Keep the demeaning expressions out of every HC1 product (see
      # dialect_inlines_projections()). For plain columns OFFSET 0 can limit
      # parallelism.
      rows_sql = paste0("(SELECT * FROM ", rows_sql, " OFFSET 0) dbreg_projected")
    }
    pairs = which(upper.tri(diag(length(idx)), diag = TRUE), arr.ind = TRUE)
    terms = unlist(lapply(seq_along(resid), function(r) {
      sprintf(
        "SUM(%s) AS meat_%d_%d_%d",
        vapply(seq_len(nrow(pairs)), function(k) {
          sql_prod(resid_alias[r], resid_alias[r], score_alias[pairs[k, 1]], score_alias[pairs[k, 2]], weight_alias)
        }, character(1)),
        r, pairs[, 1], pairs[, 2]
      )
    }))
    sql = paste0(cte_sql, ",\nmeat AS (SELECT ", paste(terms, collapse = ", "), " FROM ", rows_sql, ")\nSELECT * FROM meat")
  } else {
    w = if (is.null(weights_expr)) NULL else as_double(weights_expr)
    u = outer(idx, seq_along(resid), function(i, r) sprintf("score_%d_%d", r, i))
    terms = sprintf(
      "SUM(%s) AS %s",
      outer(idx, seq_along(resid), Vectorize(function(i, r) sql_prod(resid[r], s_term[i], w))),
      u
    )
    cl = paste(cluster_var, collapse = ", ")
    sql = paste0(
      cte_sql,
      ",\ndbreg_cl_fine AS (\n  SELECT ", cl, ", ", paste(terms, collapse = ", "),
      "\n  FROM ", cte_name, "\n  GROUP BY ", cl, "\n)\n",
      sql_cluster_meats("dbreg_cl_fine", cluster_var, c(u), cluster_meat_products(u), inputs)
    )
  }
  res = db_query(conn, sql)

  meats = lapply(seq_along(resid), function(r) {
    if (vcov_type == "hc1") {
      meat = matrix(0, length(idx), length(idx), dimnames = list(s_names, s_names))
      for (k in seq_len(nrow(pairs))) {
        i = pairs[k, 1]
        j = pairs[k, 2]
        meat[i, j] = meat[j, i] = res[[sprintf("meat_%d_%d_%d", r, i, j)]]
      }
      meat
    } else {
      read_cluster_meat(res, u[, r], s_names, inputs)
    }
  })
  names(meats) = names(resid_sql)
  meats
}

#' Cluster meats in SQL, from score sums by the finest cluster cells
#'
#' Clustering by several dimensions (`~a + b`) sums signed one-way meats, each
#' clustered by an intersection of the dimensions (see [cluster_sets()]); an
#' interacted dimension (`~a^b`) is one set of columns. All the meats come
#' from one scan: the caller's CTE `fine` holds the score sums `u` by the
#' combinations of all cluster columns, and each set sums them by its own
#' columns. Usually each set's cluster rows (`dbreg_set` and `u`) are read
#' and the meats formed in R. With multiway clustering and few score products
#' (`cluster_products_in_sql()`), only the meats' entries are returned
#' instead: one row per set, with its number of clusters `dbreg_g` and the
#' sums of the products in `prods` (see [cluster_meat_products()]), since an
#' intersection of dimensions (e.g. firm-year) can have nearly a cluster per
#' row.
#' @param fine Name of the CTE with the cluster columns and `u`.
#' @param cluster_var All cluster columns (those `fine` is grouped by).
#' @param u Names of the score sum columns of `fine`.
#' @param prods Named character vector of products of `u`, by alias.
#' @keywords internal
sql_cluster_meats = function(fine, cluster_var, u, prods, inputs) {
  sets = cluster_sets(inputs[["cluster_dims"]])
  sums = paste(sprintf("SUM(%s) AS %s", u, u), collapse = ", ")
  select = if (cluster_products_in_sql(prods, inputs)) {
    paste("COUNT(*) AS dbreg_g,", paste(sprintf("SUM(%s) AS %s", prods, names(prods)), collapse = ", "))
  } else {
    paste(u, collapse = ", ")
  }
  parts = vapply(seq_along(sets[["cols"]]), function(s) {
    cols = sets[["cols"]][[s]]
    from = if (setequal(cols, cluster_var)) {
      fine
    } else {
      sprintf("(SELECT %s FROM %s GROUP BY %s) dbreg_cl%d", sums, fine, paste(cols, collapse = ", "), s)
    }
    sprintf("SELECT %d AS dbreg_set, %s FROM %s", s, select, from)
  }, character(1))
  paste(parts, collapse = "\nUNION ALL\n")
}

#' @rdname sql_cluster_meats
#' @details `cluster_products_in_sql()`: multiway clustering with up to 100
#'   products (about 13 score columns), where summing them in SQL costs about
#'   as much as reading the cluster rows on DuckDB. Not for one-way
#'   clustering, whose meats R forms deterministically from the rows: DuckDB
#'   adds the partial sums of a multithreaded aggregate in no fixed order, so
#'   the products' sums can differ in the last bits from run to run.
cluster_products_in_sql = function(prods, inputs) {
  length(inputs[["cluster_dims"]]) > 1 && length(prods) <= 100
}

#' @rdname sql_cluster_meats
#' @details `cluster_meat_products()`: the upper triangle of `u u'` for each
#'   column of the matrix `u` (one column of score names per fit), aliased
#'   `<u_i>__<u_j>`.
cluster_meat_products = function(u) {
  u = as.matrix(u)
  ij = which(upper.tri(diag(nrow(u)), diag = TRUE), arr.ind = TRUE)
  a = c(u[ij[, 1], , drop = FALSE])
  b = c(u[ij[, 2], , drop = FALSE])
  setNames(paste(a, "*", b), paste0(a, "__", b))
}

#' @rdname sql_cluster_meats
#' @details `read_cluster_meat()` fills one fit's meat from the result of
#'   `sql_cluster_meats()`, given its score sum columns `u` and the matrix's
#'   `names`.
read_cluster_meat = function(res, u, names, inputs) {
  if (is.null(res[["dbreg_g"]])) {
    # Cluster rows by set
    rows = split(seq_len(nrow(res)), factor(res[["dbreg_set"]], seq_along(cluster_sets(inputs[["cluster_dims"]])[["cols"]])))
    meats = lapply(rows, function(i) {
      m = crossprod(as.matrix(res[i, u, drop = FALSE]))
      dimnames(m) = list(names, names)
      m
    })
    return(combine_cluster_meats(meats, lengths(rows), inputs))
  }
  res = res[order(res[["dbreg_set"]]), , drop = FALSE]
  ij = which(upper.tri(diag(length(u)), diag = TRUE), arr.ind = TRUE)
  meats = lapply(seq_len(nrow(res)), function(s) {
    m = matrix(0, length(u), length(u), dimnames = list(names, names))
    m[ij] = as.numeric(unlist(res[s, paste0(u[ij[, 1]], "__", u[ij[, 2]])], use.names = FALSE))
    m[ij[, 2:1, drop = FALSE]] = m[ij]
    m
  })
  combine_cluster_meats(meats, res[["dbreg_g"]], inputs)
}

#' @rdname sql_cluster_meats
#' @details `combine_cluster_meats()` sums the one-way meats of the sets of
#'   [cluster_sets()] with their signs. `n_clusters` holds the number of
#'   clusters of each dimension: [compute_vcov()] uses the smallest, as
#'   fixest does by default.
combine_cluster_meats = function(meats, n_clusters, inputs) {
  sets = cluster_sets(inputs[["cluster_dims"]])
  meat = Reduce(`+`, Map(`*`, sets[["sign"]], meats))
  attr(meat, "n_clusters") = as.numeric(n_clusters[seq_len(sets[["n_dims"]])])
  meat
}

#' Compute cluster-robust meat matrix for compress strategy
#'
#' For compress strategy, we need to query cluster-by-cell stats from the
#' original data, then compute cluster scores using the cell-level fitted values.
#'
#' @param y_shift Shift of the outcome that `yhat` fits (see
#'   [center_compressed_y()]).
#' @keywords internal
compute_meat_cluster_compress = function(inputs, from_statement, group_cols, compressed_dat, X, yhat, y_shift = 0) {
  cells = query_cluster_cells(inputs, from_statement, group_cols, y_shift)
  cluster_meat_from_cells(cells, compressed_dat, group_cols, inputs, X, yhat)
}

# Use compute_meat_cluster_compress_sql()? It pushes one literal per cell and
# column into the query, which pays off for small designs with many clusters
# but not for large designs, where fetching (cluster, cell) rows is cheaper.
# Missing cell keys can't be matched by the join.
use_cluster_sql = function(n_cells, n_cols, inputs) {
  n_cols <= 100 && n_cells * n_cols <= 20000 && isTRUE(inputs[["drop_missings"]])
}

#' Compressed cluster meats via a score pass in the database
#'
#' Pushes each cell's score columns and fitted values to the database, forms
#' each row's scores `z * w * e` (one set per fit), sums them by cluster and
#' returns their cross-products, i.e. the cluster meats. Only one group per
#' cluster is formed and only the meats' entries are returned, which beats
#' fetching one row per (cluster, cell) when there are many clusters but few
#' cells.
#' @param cells_from FROM clause exposing the cell columns (`group_cols`).
#' @param cell Cell ids of the rows of `Z` (`ROW_NUMBER()` over the cells,
#'   ordered by `group_cols`, as in the compress query).
#' @param Z Cell-level score columns, shared by all fits (the regressors for
#'   OLS; the instruments for IV and its first stages).
#' @param yhat List of cell-level fitted values, one per fit.
#' @param y_cell List of cell-level outcomes, one per fit: `NULL` for the
#'   model outcome (residuals are formed row by row), or a cell column (e.g. a
#'   first-stage outcome in compressed IV), whose residuals are constant
#'   within cells.
#' @param y_shift Shift of the model outcome that its `yhat` fits (see
#'   [center_compressed_y()]).
#' @return List of meat matrices, one per fit.
#' @keywords internal
compute_meat_cluster_compress_sql = function(inputs, cells_from, group_cols, cell, Z, yhat, y_cell = vector("list", length(yhat)), y_shift = 0) {
  env2env(inputs, environment(), c("conn", "yvar", "cluster_var", "weights"))
  # Explicitly double: some backends read decimal literals as exact DECIMALs,
  # whose products can overflow
  num = function(x) dialect_cast_double(conn, sprintf("%.17g", x))
  Z = as.matrix(Z)
  k = seq_len(ncol(Z))
  fits = seq_along(yhat)
  # Per cell: score columns and, per fit, the fitted value (row-level
  # residuals) or the cell residual itself
  offsets = Map(function(yh, yc) if (is.null(yc)) yh else yc - yh, yhat, y_cell)
  cols = c(
    lapply(k, function(j) sprintf("%s AS dbreg_z%d", num(Z[, j]), j)),
    lapply(fits, function(f) sprintf("%s AS dbreg_a%d", num(offsets[[f]]), f))
  )
  fitted_sql = paste(
    sprintf("SELECT %d AS dbreg_cell, %s", cell, do.call(paste, c(cols, sep = ", "))),
    collapse = " UNION ALL\n"
  )
  w = if (is.null(weights)) NULL else gsub(weights, paste0("s.", weights), sql_weight_expr(weights), fixed = TRUE)
  y_sql = if (y_shift == 0) paste0("s.", yvar) else sql_shift(paste0("s.", yvar), y_shift, conn)
  e = vapply(fits, function(f) {
    r = if (is.null(y_cell[[f]])) sprintf("(%s - f.dbreg_a%d)", y_sql, f) else sprintf("f.dbreg_a%d", f)
    if (is.null(w)) r else sprintf("(%s) * %s", w, r)
  }, character(1))
  fk = expand.grid(k = k, f = fits)
  u = matrix(sprintf("u%d_%d", fk[["f"]], fk[["k"]]), length(k))
  gc = paste(group_cols, collapse = ", ")
  cl = paste0("s.", cluster_var)
  sql = paste0(
    "WITH fitted AS (\n", fitted_sql, "\n),\n",
    "cells AS (\n  SELECT ", gc, ", ROW_NUMBER() OVER (ORDER BY ", gc, ") AS dbreg_cell\n",
    "  FROM (SELECT ", gc, " ", cells_from, " GROUP BY ", gc, ") dbreg_d\n),\n",
    "scores AS (\n  SELECT ", paste(cl, "AS", cluster_var, collapse = ", "), ", ",
    paste(sprintf("SUM(f.dbreg_z%d * %s) AS %s", fk[["k"]], e[fk[["f"]]], u), collapse = ", "), "\n",
    "  FROM (SELECT * ", cells_from, ") s\n",
    "  JOIN cells c ON ", paste(sprintf("s.%s = c.%s", group_cols, group_cols), collapse = " AND "), "\n",
    "  JOIN fitted f ON c.dbreg_cell = f.dbreg_cell\n",
    "  GROUP BY ", paste(cl, collapse = ", "), "\n)\n",
    sql_cluster_meats("scores", cluster_var, c(u), cluster_meat_products(u), inputs)
  )
  res = db_query(conn, sql)
  lapply(fits, function(f) read_cluster_meat(res, u[, f], colnames(Z), inputs))
}

#' Cluster-by-cell sufficient statistics for compressed cluster meats
#'
#' Returns one row per (cluster, cell) with the summed weights `dbreg_sum_w_gc` (the
#' count if unweighted) and the weighted outcome sum `dbreg_sum_wy_gc`.
#' @param y_shift Shift of the outcome (see [center_compressed_y()]).
#' @keywords internal
query_cluster_cells = function(inputs, from_statement, group_cols, y_shift = 0) {
  env2env(inputs, environment(), c("conn", "yvar", "cluster_var", "weights"))
  # (outcome cast to double: SUM() of an integer column overflows 32 bits on
  # SQL Server)
  y_sql = if (y_shift == 0) dialect_cast_double(conn, yvar) else sql_shift(yvar, y_shift, conn)
  # (a cluster that is also a regressor or FE listed once: BigQuery rejects
  # a repeated column as ambiguous)
  keys = unique(c(cluster_var, group_cols))
  keys_sql = paste(keys, collapse = ", ")
  weights_expr = sql_weight_expr(weights)
  sql = paste0(
    "SELECT ", keys_sql, ",\n",
    if (is.null(weights_expr)) paste0("  ", dialect_count(conn), " AS dbreg_sum_w_gc,\n") else paste0("  SUM(", weights_expr, ") AS dbreg_sum_w_gc,\n"),
    "  ", sql_weighted_sum(y_sql, weights_expr, "dbreg_sum_wy_gc"), "\n",
    from_statement, "\n",
    "GROUP BY ", keys_sql
  )
  db_query(conn, sql, keys = keys)
}

#' Cluster meat from cluster-by-cell statistics
#'
#' @param cells Result of [query_cluster_cells()].
#' @param X Cell-level score matrix (rows aligned with `compressed_dat`).
#' @param yhat Cell-level fitted values.
#' @param y_cell Optional cell-level outcome column. Use when the outcome is
#'   itself constant within cells (e.g. a first-stage outcome in compressed
#'   IV), in which case `cells$dbreg_sum_wy_gc` is not needed.
#' @keywords internal
cluster_meat_from_cells = function(cells, compressed_dat, group_cols, inputs, X, yhat, y_cell = NULL) {
  # Cell keys for matching (pasted rather than interaction(), which
  # enumerates every level combination)
  cell_key = function(df) do.call(paste, c(unname(as.list(df[, group_cols, drop = FALSE])), sep = "\r"))
  cell_to_row = setNames(seq_len(nrow(compressed_dat)), cell_key(compressed_dat))
  row = cell_to_row[cell_key(cells)]

  # Summed residuals per (cluster, cell): dbreg_sum_wy_gc - dbreg_sum_w_gc * yhat
  sum_wy_gc = if (is.null(y_cell)) cells[["dbreg_sum_wy_gc"]] else cells[["dbreg_sum_w_gc"]] * y_cell[row]
  u_sum_gc = sum_wy_gc - cells[["dbreg_sum_w_gc"]] * yhat[row]

  # Cluster scores s_g = sum over the cluster's cells of X_cell * u_sum_gc,
  # for all clusters at once via a sparse cluster-indicator matrix (works for
  # dense and sparse X), then meat = sum_g s_g s_g'. One meat per set of
  # cluster columns (see cluster_sets()).
  u_X = Diagonal(x = u_sum_gc) %*% X[row, , drop = FALSE]
  ids = lapply(cluster_sets(inputs[["cluster_dims"]])[["cols"]], function(cols) {
    key = do.call(paste, c(unname(as.list(cells[cols])), sep = "\r"))
    match(key, unique(key))
  })
  meats = lapply(ids, function(id) {
    indicator = Matrix::sparseMatrix(i = seq_along(id), j = id, x = 1)
    meat = as.matrix(crossprod(crossprod(indicator, u_X)))
    dimnames(meat) = list(colnames(X), colnames(X))
    meat
  })
  combine_cluster_meats(meats, vapply(ids, max, numeric(1)), inputs)
}
