# Internal utility functions for dbreg
# These are general-purpose helpers used across multiple strategies

#' Copy named values between environments
#'
#' @param source Source environment to read from
#' @param target Target environment to write to
#' @param keys Character vector of names to copy. If NULL, copies all.
#' @keywords internal
env2env = function(source, target, keys = NULL) {
  if (is.null(keys)) {
    keys = ls(source, all.names = TRUE)
  }
  for (nm in keys) {
    assign(nm, source[[nm]], envir = target)
  }
}

#' Convert internal interaction notation to standard R notation
#' @keywords internal
standardize_coef_names = function(x) gsub("_x_", ":", x, fixed = TRUE)

#' Format variance-covariance type labels for printing
#' @keywords internal
format_vcov_label = function(vcov_type, n_clusters = NULL) {
  switch(
    vcov_type,
    "iid" = "IID",
    "hc1" = "Heteroskedasticity-robust",
    "cluster" = if (is.null(n_clusters)) {
      "Clustered"
    } else if (length(n_clusters) == 1) {
      sprintf("Clustered (%d clusters)", n_clusters)
    } else {
      sprintf(
        "%s-way clustered (%s clusters)",
        c("Two", "Three", "Four")[length(n_clusters) - 1],
        paste(n_clusters, collapse = ", ")
      )
    },
    vcov_type
  )
}

#' Degrees of freedom of coefficient tests
#'
#' As fixest's default `t.df = "min"`: G - 1 for clustered vcovs (the smallest
#' G of multiway clusters), the residual df otherwise, and `Inf` (z tests) for
#' fixed-dispersion GLMs.
#' @param vcov_mat Vcov, with an `n_clusters` attribute if clustered.
#' @param df_residual Residual degrees of freedom.
#' @param family GLM family, or `NULL`.
#' @keywords internal
test_df = function(vcov_mat, df_residual, family = NULL) {
  if (glm_fixed_dispersion(family)) return(Inf)
  G = attr(vcov_mat, "n_clusters")
  if (is.null(G)) df_residual else max(min(G) - 1, 1)
}

#' Generate coefficient table from estimates and vcov matrix
#' @keywords internal
gen_coeftable = function(betahat, vcov_mat, df_residual, family = NULL) {
  coefs = as.numeric(betahat)
  names(coefs) = standardize_coef_names(rownames(betahat))
  # (NA for a negative variance: an FE dummy outside the block that
  # fix_multiway_vcov() made positive semi-definite)
  v = Matrix::diag(vcov_mat)
  ses = sqrt(replace(v, v < 0, NA))
  tstats = coefs / ses
  pvals = 2 * pt(-abs(tstats), test_df(vcov_mat, df_residual, family))
  cbind(estimate = coefs, std.error = ses, statistic = tstats, p.value = pvals)
}

#' Linearly independent columns of a cross-product matrix
#'
#' A Cholesky factorization of `A` that drops, in order, each column whose sum
#' of squares left after regressing it on the columns kept before it is at
#' most `tol` times its own (1 - R^2 <= `tol`). Of collinear columns, the later
#' ones are dropped, as in [lm()]. Columns are factored in blocks, with matrix
#' products (fast with an optimized BLAS); a block in which a column is
#' dropped is factored column by column.
#'
#' @param A Symmetric positive semi-definite matrix, e.g. X'X.
#' @param tol Tolerance.
#' @param block Columns per block.
#' @return List: `keep`, the indices of the kept columns, and `chol`, the
#'   upper triangular Cholesky factor of `A[keep, keep]`.
#' @keywords internal
independent_columns = function(A, tol = 1e-10, block = 256L) {
  A = as.matrix(A)
  d = diag(A)
  keep = integer(0)
  R = matrix(0, ncol(A), ncol(A)) # Cholesky factor of A[keep, keep], in its leading block
  for (b0 in seq.int(1L, by = block, length.out = ceiling(ncol(A) / block))) {
    j = b0:min(b0 + block - 1L, ncol(A))
    m = length(keep)
    L = if (m) backsolve(R, A[keep, j, drop = FALSE], k = m, transpose = TRUE) else matrix(0, 0L, length(j))
    B = A[j, j, drop = FALSE] - crossprod(L) # block of the Schur complement
    Rb = tryCatch(chol(B), error = function(e) NULL)
    ok = !is.null(Rb) && all(diag(Rb)^2 > tol * d[j])
    if (ok) {
      ok = rep(TRUE, length(j))
    } else {
      # Column by column: each pivot is the sum of squares left in that column
      Bk = B
      ok = logical(length(j))
      for (k in seq_along(j)) {
        ok[k] = Bk[k, k] > tol * d[j[k]]
        if (ok[k] && k < length(j)) {
          r = (k + 1L):length(j)
          v = Bk[r, k] / sqrt(Bk[k, k]) # (scaled first: no overflow of the square)
          Bk[r, r] = Bk[r, r] - tcrossprod(v)
        }
      }
      if (!any(ok)) next
      Rb = chol(B[ok, ok, drop = FALSE])
    }
    n = m + seq_len(sum(ok))
    R[seq_len(m), n] = L[, ok, drop = FALSE]
    R[n, n] = Rb
    keep = c(keep, j[ok])
  }
  m = length(keep)
  list(keep = keep, chol = if (m == ncol(A)) R else R[seq_len(m), seq_len(m), drop = FALSE])
}

#' Detect and handle collinearity in design matrix
#'
#' Drops the regressors that are (nearly) collinear with the ones before them
#' (see [independent_columns()]). Returns reduced XtX/Xty matrices, lists of
#' kept/dropped variables and the Cholesky factor of the reduced XtX (`chol`,
#' for [solve_with_fallback()]).
#'
#' @keywords internal
detect_collinearity = function(XtX, Xty, tol = 1e-10, verbose = FALSE) {
  p = ncol(XtX)
  var_names = colnames(XtX)
  ind = independent_columns(XtX, tol)
  keep_idx = ind[["keep"]]
  R = ind[["chol"]]
  dimnames(R) = list(var_names[keep_idx], var_names[keep_idx])

  if (length(keep_idx) < p) {
    drop_idx = setdiff(seq_len(p), keep_idx)
    drop_names = var_names[drop_idx]
    keep_names = var_names[keep_idx]
    
    if (verbose) {
      message(sprintf(
        "[dbreg] %d variable(s) removed due to collinearity: %s",
        length(drop_names),
        paste(drop_names, collapse = ", ")
      ))
    }
    
    list(
      XtX = XtX[keep_idx, keep_idx, drop = FALSE],
      Xty = Xty[keep_idx, , drop = FALSE],
      keep_names = keep_names,
      drop_names = drop_names,
      collinear = TRUE,
      chol = R
    )
  } else {
    list(
      XtX = XtX,
      Xty = Xty,
      keep_names = var_names,
      drop_names = character(0),
      collinear = FALSE,
      chol = R
    )
  }
}

#' Solve linear system using Cholesky with QR fallback
#'
#' @param Rch Cholesky factor of `XtX`, if already known (e.g. from
#'   [detect_collinearity()]); `XtX` is then not used.
#' @keywords internal
solve_with_fallback = function(XtX, Xty, Rch = NULL) {
  dn = if (is.null(Rch)) dimnames(XtX) else dimnames(Rch)
  if (is.null(Rch)) {
    Rch = tryCatch(chol(XtX), error = function(e) NULL)
  }
  if (is.null(Rch)) {
    # Cholesky failed, use QR fallback
    qr_decomp = qr(XtX)
    betahat = qr.solve(qr_decomp, Xty)
    XtX_inv = qr.solve(qr_decomp, diag(ncol(XtX)))
  } else {
    # Cholesky succeeded
    betahat = backsolve(Rch, forwardsolve(Matrix::t(Rch), Xty))
    XtX_inv = chol2inv(Rch)
  }
  dimnames(XtX_inv) = dn
  list(betahat = betahat, XtX_inv = XtX_inv)
}

#' Set up database connection and data source
#'
#' Handles the precedence logic for data sources (table > data > path),
#' connection inference from tbl_lazy objects, and DuckDB registration.
#'
#' @param conn Database connection, or NULL to create a DuckDB connection

#' @param table Character table name or tbl_lazy object
#' @param data R data.frame to register with DuckDB
#' @param path Character path to file(s) on disk
#' @param caller Character string identifying the calling function for error messages
#'   and temp table naming (e.g., "dbreg" or "dbbinsreg")
#'
#' @return A list containing:
#'   \item{conn}{The database connection (created or provided)}
#'   \item{table_name}{The table name to query from}
#'   \item{from_statement}{SQL FROM clause (for dbreg-style queries)}
#'   \item{own_conn}{Logical, TRUE if we created the connection}
#'   \item{registered_table}{Name of registered table if data.frame was provided, else NULL}
#'   \item{is_duckdb}{Logical, TRUE if the connection is DuckDB}
#'
#' @keywords internal
setup_db_connection = function(conn, table, data, path, caller = "dbreg") {
  own_conn = FALSE
  registered_table = NULL
  is_duckdb = FALSE
  table_name = NULL
  from_statement = NULL

  # If table is tbl_lazy and conn is NULL, try to infer conn from the table
  if (is.null(conn) && inherits(table, "tbl_lazy")) {
    inferred_con = tryCatch(dbplyr::remote_con(table), error = function(e) NULL)
    if (!is.null(inferred_con) && dbIsValid(inferred_con)) {
      conn = inferred_con
    } else {
      stop(
        "Could not extract a valid database connection from the provided tbl_lazy. ",
        "The connection may be closed or invalid. ",
        "Either provide `conn` explicitly or ensure the tbl_lazy has an active connection."
      )
    }
  }

  # Create default connection if still NULL (for data.frame or path inputs)
  if (is.null(conn)) {
    # (two threads under `R CMD check --as-cran`, which limits the cores)
    limit = !tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_")) %in% c("", "false")
    conn = dbConnect(duckdb(config = if (limit) list(threads = "2") else list()), shutdown = TRUE)
    own_conn = TRUE
    is_duckdb = TRUE
  } else {
    # Check if user-provided connection is DuckDB
    is_duckdb = detect_backend(conn) == "duckdb"
  }

  # Process data source with precedence: table > data > path
  if (!is.null(table)) {
    if (is.character(table)) {
      # Table name as string
      table_name = table
      from_statement = glue("FROM {table}")
    } else if (inherits(table, "tbl_lazy")) {
      # Lazy table: render SQL as subquery
      rendered_sql = tryCatch(dbplyr::sql_render(table), error = function(e) NULL)
      if (is.null(rendered_sql)) {
        stop("Failed to render SQL for provided tbl_lazy.")
      }
      from_statement = paste0("FROM (", rendered_sql, ") AS lazy_subquery")
      table_name = paste0("(", rendered_sql, ") AS lazy_subquery")
      # Verify connection is valid
      if (!dbIsValid(conn)) {
        stop(
          "Could not obtain a valid database connection. ",
          "Either provide `conn` explicitly or ensure the tbl_lazy has an active connection."
        )
      }
    } else {
      stop("`table` must be character or tbl_lazy object.")
    }
  } else if (!is.null(data)) {
    if (!inherits(data, "data.frame")) {
      stop("`data` must be data.frame.")
    }
    # Coerce to base data.frame without copying columns (as.data.frame() deep
    # copies data.tables, and duckdb_register() calls it on anything else)
    data = structure(as.list(data), row.names = .set_row_names(nrow(data)), class = "data.frame")
    # Register with DuckDB (requires DuckDB connection)
    if (!is_duckdb) {
      stop("In-memory data frames are only supported with DuckDB connections. ",
           "Use `table` or `path` for other backends.")
    }
    temp_name = sprintf("__%s_%s",
                        caller,
                        gsub("[^0-9]", "", format(Sys.time(), "%Y%m%d_%H%M%S_%OS3")))
    duckdb_register(conn, temp_name, data)
    registered_table = temp_name
    table_name = temp_name
    from_statement = paste("FROM", temp_name)
  } else if (!is.null(path)) {
    if (!is.character(path)) {
      stop("`path` must be character.")
    }
    # Handle path: check if it's already a read_* function call or raw path
    if (!(grepl("^read|^scan", path) && grepl("'", path))) {
      path = gsub('"', "'", path)
      from_statement = glue("FROM '{path}'")
      table_name = glue("'{path}'")
    } else {
      from_statement = glue("FROM {path}")
      table_name = path
    }
  } else {
    stop("Provide one of `table`, `data`, or `path`.")
  }

  list(
    conn = conn,
    table_name = table_name,
    from_statement = from_statement,
    own_conn = own_conn,
    registered_table = registered_table,
    is_duckdb = is_duckdb
  )
}

#' Variables used by a formula
#'
#' Like [all.vars()], but only the variable arguments of `i()` terms count
#' (not, e.g., a `ref` value held in a variable).
#' @keywords internal
model_vars = function(x) {
  if (inherits(x, "Formula")) x = formula(x)
  walk = function(e) {
    if (is.name(e)) return(as.character(e))
    if (!is.call(e)) return(character())
    args = if (identical(e[[1]], as.name("i"))) {
      as.list(match.call(i_template, e))[c("factor_var", "var")]
    } else {
      as.list(e)[-1]
    }
    unlist(lapply(args, walk))
  }
  unique(walk(x))
}

#' Parse regression formula
#'
#' Parses a formula using the Formula package and extracts components needed
#' for regression: outcome variable, RHS variables, term labels, and fixed effects.
#'
#' @param fml A formula object (will be converted to Formula)
#'
#' @return A list containing:
#'   \item{fml}{The Formula object}
#'   \item{yvar}{Character, the outcome variable name}
#'   \item{xvars}{Character vector of unique variable names on RHS part 1}
#'   \item{term_labels}{Character vector of term labels (preserves interactions like "a:b")}
#'   \item{has_interactions}{Logical, TRUE if any interaction terms present}
#'   \item{fe}{Character vector of fixed effect variable names, or NULL if none}
#'
#' @keywords internal
parse_regression_formula = function(fml) {
  fml = Formula(fml)
  # Extract outcome variable (LHS)
  lhs = formula(fml, lhs = 1, rhs = 0)
  yvar = all.vars(lhs)
  if (length(yvar) != 1) {
    stop("Exactly one outcome variable required.")
  }
  check_simple_terms(paste(deparse(lhs[[2]]), collapse = " "), "outcome", allow_interactions = FALSE)
  
  # Extract RHS part 1: variables and term structure
  rhs1 = formula(fml, lhs = 0, rhs = 1)
  tt = terms(rhs1)
  term_labels = attr(tt, "term.labels")
  check_simple_terms(term_labels, "regressors")
  has_intercept = attr(tt, "intercept") == 1L
  xvars = model_vars(rhs1)  # unique variable names
  # i() terms need SQL expansion, like interactions
  has_i = vapply(term_labels, function(t) !is.null(parse_i_term(t)), logical(1))
  has_interactions = any(grepl(":", term_labels)) || any(has_i)
  
  if (!length(xvars)) {
    stop("No regressors on RHS.")
  }
  
  # Extract fixed effects (RHS part 2, after |)
  fe = if (length(fml)[2] > 1) {
    fe_rhs = formula(fml, lhs = 0, rhs = 2)
    check_simple_terms(attr(terms(fe_rhs), "term.labels"), "fixed effects", allow_interactions = FALSE)
    all.vars(fe_rhs)
  } else {
    NULL
  }
  
  list(
    fml = fml,
    yvar = yvar,
    xvars = xvars,
    term_labels = term_labels,
    has_interactions = has_interactions,
    has_intercept = has_intercept,
    fe = fe
  )
}

#' Release a connection set up by setup_db_connection()
#'
#' Unregisters any registered in-memory table and disconnects connections
#' that we created.
#' @keywords internal
release_db_setup = function(conn, own_conn, registered_table) {
  # Nothing of ours to release (e.g. a user connection, or setup never got
  # that far). Never throw: this runs in on.exit() and must not mask errors.
  if (!isTRUE(own_conn) && is.null(registered_table)) {
    return(invisible(NULL))
  }
  if (is.null(conn) || !isTRUE(tryCatch(dbIsValid(conn), error = function(e) FALSE))) {
    return(invisible(NULL))
  }
  if (!is.null(registered_table)) {
    try(duckdb_unregister(conn, registered_table), silent = TRUE)
  }
  if (isTRUE(own_conn)) {
    dbDisconnect(conn, shutdown = TRUE)
  }
  invisible(NULL)
}

# ---- SQL-safe identifiers ---------------------------------------------------
# Internally, all generated SQL uses identifiers that are valid unquoted on any
# backend. Model variables with other names (e.g. `Sepal.Length`, names with
# spaces, or reserved words) are renamed once at the source (see
# safe_source()) and mapped back to their display names in the final result
# (see restore_result_names()). Names starting with `dbreg_` are reserved for
# internal columns and aliases, so model variables with such names are renamed
# too.

# Common reserved words across backends (lower case)
sql_reserved = c(
  "all", "and", "as", "asc", "between", "by", "case", "cast", "check",
  "column", "create", "cross", "default", "delete", "desc", "distinct",
  "drop", "else", "end", "except", "exists", "false", "for", "foreign", "from",
  "full", "group", "having", "in", "inner", "insert", "intersect", "into", "is",
  "join", "left", "like", "limit", "natural", "not", "null", "offset", "on",
  "or", "order", "outer", "primary", "references", "right", "select", "table",
  "then", "to", "true", "union", "unique", "update", "user", "using", "values",
  "when", "where", "window", "with"
)

#' Is `x` usable as an unquoted SQL identifier?
#' @param fold_case Logical. Require lower case (see [dialect_folds_case()]).
#' @keywords internal
is_safe_identifier = function(x, fold_case = FALSE) {
  pattern = if (fold_case) "^[a-z_][a-z0-9_]*$" else "^[A-Za-z_][A-Za-z0-9_]*$"
  grepl(pattern, x) & !(tolower(x) %in% sql_reserved) & !startsWith(tolower(x), "dbreg_")
}

#' Make SQL-safe identifiers
#'
#' Leaves safe names unchanged; otherwise replaces invalid characters with `_`
#' (lower-casing on case-folding backends), prefixes names that would start
#' with a digit, are reserved words or start with the internal `dbreg_` prefix,
#' and de-duplicates against each other and
#' against `taken`. De-duplication ignores case, since most backends match
#' identifiers case-insensitively.
#' @inheritParams is_safe_identifier
#' @keywords internal
safe_identifiers = function(x, taken = character(), fold_case = FALSE) {
  keep = is_safe_identifier(x, fold_case)
  out = gsub("[^A-Za-z0-9_]", "_", x)
  if (fold_case) out = tolower(out)
  bad_start = !grepl("^[A-Za-z_]", out) | tolower(out) %in% sql_reserved | startsWith(tolower(out), "dbreg_")
  out[bad_start] = paste0("v_", out[bad_start])
  out[keep] = x[keep]
  gen = which(!keep)
  if (length(gen)) {
    # De-duplicate generated names (case-insensitively) against `taken`, the
    # kept names and each other in one pass; make.unique() leaves the earlier
    # (fixed) entries alone and suffixes later duplicates with _1, _2, ...
    fixed = tolower(c(taken, out[keep]))
    lc = tolower(out[gen])
    uniq = make.unique(c(fixed, lc), sep = "_")[-seq_along(fixed)]
    out[gen] = paste0(out[gen], substring(uniq, nchar(lc) + 1L))
  }
  out
}

# Rename variable symbols in an expression or formula (`map`: display -> safe).
# Function names (the head of a call) are left alone.
rename_expr_vars = function(e, map) {
  if (is.name(e)) {
    nm = as.character(e)
    return(if (nm %in% names(map)) as.name(map[[nm]]) else e)
  }
  if (is.call(e) && length(e) > 1L) {
    for (i in seq_along(e)[-1L]) {
      if (!is.null(e[[i]])) e[[i]] = rename_expr_vars(e[[i]], map)
    }
  }
  e
}

#' Give model variables SQL-safe names at the source
#'
#' Wraps `from_statement` in a subquery that selects `vars`, quoting (via
#' [glue::glue_sql()]) and aliasing any that are not safe identifiers.
#' If every variable is already safe, the source is returned unchanged,
#' unless `project`.
#'
#' @param project Logical. Select only `vars` even when none is renamed, so
#'   that other columns of the source (e.g. one named like an internal
#'   `dbreg_` column) can't reach queries that select all columns.
#' @return List with:
#'   - `from_statement`: the (possibly wrapped) FROM clause, and `table`, the
#'     same without the leading `FROM`;
#'   - `map`: display names indexed by their safe names (empty if nothing was
#'     renamed);
#'   - `to_safe()`, `to_display()`: map names (character vectors, `NULL`, or
#'     formulas for `to_safe()`) between the two. Identity if nothing was
#'     renamed.
#' @keywords internal
safe_source = function(conn, from_statement, vars, project = FALSE) {
  vars = unique(vars[!is.na(vars) & nzchar(vars)])
  safe = safe_identifiers(vars, fold_case = dialect_folds_case(conn))
  renamed = safe != vars
  map = setNames(vars[renamed], safe[renamed])
  if (any(renamed) || project) {
    sel = vars
    # Quote the original names for this backend; keep the safe aliases unquoted
    # (quoting would make them case-sensitive on e.g. Postgres)
    sel[renamed] = glue_sql("{`vars[renamed]`} AS {DBI::SQL(safe[renamed])}", .con = conn)
    from_statement = paste0("FROM (SELECT ", paste(sel, collapse = ", "), " ", from_statement, ") AS dbreg_src")
  }
  lookup = function(x, from, to) {
    if (is.null(x) || !length(from)) return(x)
    i = match(x, from)
    ifelse(is.na(i), x, to[i])
  }
  list(
    from_statement = from_statement,
    table = sub("^FROM\\s+", "", from_statement),
    map = map,
    to_safe = function(x) {
      if (inherits(x, "formula")) {
        if (!length(map)) return(x)
        return(rename_expr_vars(formula(x), setNames(names(map), map)))
      }
      lookup(x, unname(map), names(map))
    },
    to_display = function(x) lookup(x, names(map), unname(map))
  )
}

#' Register display names for expanded factor columns
#'
#' Adds entries to `inputs$name_map` so that factor dummies named after their
#' (safe) variable and level map back to the display variable name plus the
#' original level text (e.g. `grptreated group`). Covers both R-side model
#' matrix names (`paste0(var, level)`) and the SQL-safe aliases generated by
#' [sql_model_matrix()].
#' @param factor_levels Named list of levels by (safe) variable name.
#' @param level_aliases Optional data frame of SQL aliases with their `var`
#'   and `level` (the `level_aliases` element of [sql_model_matrix()]).
#' @param i_columns Optional data frame of `i()` column aliases (the
#'   `i_columns` element of [sql_model_matrix()]). Their display names, e.g.
#'   `period::5:treat`, are also recorded in `inputs$i_columns` for
#'   `predict()`.
#' @keywords internal
register_factor_display = function(inputs, factor_levels = list(), level_aliases = NULL, i_columns = NULL) {
  map = inputs[["name_map"]]
  if (is.null(map)) map = setNames(character(), character())
  disp = function(v) coef_var_name(ifelse(v %in% names(map), map[v], v))
  vars = rep(names(factor_levels), lengths(factor_levels))
  lvls = unlist(lapply(factor_levels, as.character), use.names = FALSE)
  internal = c(paste0(vars, lvls), level_aliases[["alias"]])
  display = c(paste0(disp(vars), lvls), paste0(disp(level_aliases[["var"]]), level_aliases[["level"]]))
  new = setNames(display, internal)[internal != display]
  new = new[!duplicated(names(new)) & !names(new) %in% names(map)]
  if (NROW(i_columns)) {
    raw = function(v) ifelse(is.na(v), NA_character_, ifelse(v %in% names(map), map[v], v))
    i_display = data.frame(
      name = paste0(raw(i_columns[["var"]]), "::", i_columns[["level"]], ifelse(is.na(i_columns[["by"]]), "", paste0(":", raw(i_columns[["by"]])))),
      var = raw(i_columns[["var"]]),
      level = i_columns[["level"]],
      by = raw(i_columns[["by"]])
    )
    new = c(new, setNames(i_display[["name"]], i_columns[["alias"]]))
    i_display = rbind(inputs[["i_columns"]], i_display)
    inputs[["i_columns"]] = i_display[!duplicated(i_display[["name"]]), , drop = FALSE]
  }
  inputs[["name_map"]] = c(map, new)
  invisible(inputs)
}

#' Map internal (safe) names back to display names
#'
#' Maps each name via `map` (display names indexed by safe names), or else
#' splits it on the interaction separators (`:` and `_x_`) and maps each token.
#' @keywords internal
restore_names = function(x, map) {
  if (!length(map) || is.null(x) || !length(x)) {
    return(x)
  }
  out = vapply(x, function(s) {
    if (is.na(s)) return(s)
    if (s %in% names(map)) return(map[[s]])
    m = gregexpr(":|_x_", s)
    tokens = regmatches(s, m, invert = TRUE)[[1]]
    seps = regmatches(s, m)[[1]]
    tokens = ifelse(tokens %in% names(map), map[tokens], tokens)
    paste0(c(rbind(tokens, c(seps, ""))), collapse = "")
  }, character(1), USE.NAMES = FALSE)
  if (!is.null(names(x))) names(out) = names(x)
  out
}

# Variable names as they appear inside coefficient names: like model.matrix(),
# backtick names that aren't syntactic in R (e.g. `my grp`)
coef_var_name = function(v) ifelse(make.names(v) == v, v, paste0("`", v, "`"))

#' Map a result's internal names back to display names
#'
#' Applies `inputs$name_map` (see [safe_source()] and
#' [register_factor_display()]) to coefficient, variable and data names, and
#' restores the user's formula.
#' @keywords internal
restore_result_names = function(result, inputs) {
  map = inputs[["name_map"]]
  if (!length(map)) {
    return(result)
  }
  # Coefficient names backtick non-syntactic variable names (as in lm())
  coef_map = map
  is_var = names(coef_map) %in% names(inputs[["source_map"]])
  coef_map[is_var] = coef_var_name(coef_map[is_var])
  if (is.data.frame(result)) {
    names(result) = restore_names(names(result), map)
    return(result)
  }
  if (!is.null(result[["coeftable"]])) {
    rownames(result[["coeftable"]]) = restore_names(rownames(result[["coeftable"]]), coef_map)
  }
  if (!is.null(result[["vcov"]])) {
    dimnames(result[["vcov"]]) = lapply(dimnames(result[["vcov"]]), restore_names, map = coef_map)
  }
  for (f in c("xvars", "collin.var", "coef_names", "endogenous", "instruments")) {
    if (!is.null(result[[f]])) result[[f]] = restore_names(result[[f]], coef_map)
  }
  for (f in c("yvar", "fe", "weights")) {
    if (!is.null(result[[f]])) result[[f]] = restore_names(result[[f]], map)
  }
  if (!is.null(result[["n_fe_levels"]]) && !is.null(names(result[["n_fe_levels"]]))) {
    names(result[["n_fe_levels"]]) = restore_names(names(result[["n_fe_levels"]]), map)
  }
  if (is.data.frame(result[["data"]])) {
    names(result[["data"]]) = restore_names(names(result[["data"]]), map)
  }
  if (length(result[["factor_levels"]])) {
    names(result[["factor_levels"]]) = restore_names(names(result[["factor_levels"]]), map)
  }
  for (d in c("first_stage_f", "first_stage_wald")) {
    if (!is.null(names(result[["diagnostics"]][[d]]))) {
      names(result[["diagnostics"]][[d]]) = restore_names(names(result[["diagnostics"]][[d]]), coef_map)
    }
  }
  # The user's own formula (IV results store the structural formula)
  if (!is.null(result[["fml"]])) {
    fml = if (inherits(result[["fml"]], "Formula")) formula(result[["fml"]]) else result[["fml"]]
    result[["fml"]] = Formula(rename_expr_vars(fml, map))
  }
  result
}

#' Reject formula terms that cannot be expressed in SQL (yet)
#'
#' Terms must be plain variables, interactions of them (`a:b`) or (where
#' interactions are allowed) `i()` terms. Anything else, e.g. `log(x)`, `I(x^2)` or `factor(x)`, would otherwise be silently
#' reduced to its underlying variable by `all.vars()`.
#'
#' @param term_labels Term labels, e.g. from `attr(terms(f), "term.labels")`.
#' @param what Label for the error message.
#' @param allow_interactions Logical. Allow `a:b` terms.
#' @keywords internal
check_simple_terms = function(term_labels, what = "regressors", allow_interactions = TRUE) {
  is_simple = function(term) {
    # fixest-style i() terms are expanded by sql_model_matrix()
    if (allow_interactions && !is.null(parse_i_term(term))) return(TRUE)
    parts = if (allow_interactions) strsplit(term, ":", fixed = TRUE)[[1]] else term
    all(vapply(parts, function(x) {
      isTRUE(tryCatch(is.name(str2lang(x)), error = function(e) FALSE))
    }, logical(1)))
  }
  bad = term_labels[!vapply(term_labels, is_simple, logical(1))]
  if (allow_interactions && any(grepl("(^|:)i\\(", bad))) {
    stop(
      "i() terms can't be interacted with other variables yet: ",
      paste(bad[grepl("(^|:)i\\(", bad)], collapse = ", "),
      call. = FALSE
    )
  }
  if (length(bad)) {
    stop(
      "Transformed or function terms are not supported in the ", what, ": ",
      paste(bad, collapse = ", "), ". ",
      "Please create these variables in the data (or a database view) first.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Parse variance-covariance and clustering arguments
#'
#' Parses the vcov and cluster arguments to determine the variance-covariance
#' type and extract any clustering variables.
#'
#' @param vcov Character string ("iid", "hc1") or formula for clustering (e.g.,
#'   `~firm`, `~firm + year`, `~firm^year`)
#' @param cluster Optional separate cluster argument (formula or character)
#' @param valid_types Character vector of valid vcov type strings. Default is
#'   c("iid", "hc1"). Case-insensitive matching is used.
#'
#' @return A list containing:
#'   \item{vcov_type}{Character string: "iid", "hc1", or "cluster"}
#'   \item{cluster_dims}{List of cluster dimensions, each the character vector
#'     of variables whose combinations form its clusters (`~a^b + c` gives
#'     `list(c("a", "b"), "c")`), or NULL if not clustered}
#'   \item{cluster_var}{The distinct variables of `cluster_dims`, or NULL}
#'
#' @keywords internal
parse_vcov_args = function(vcov, cluster = NULL, valid_types = c("iid", "hc1")) {
  vcov_type = NULL
  cluster_dims = NULL

  # Handle vcov: can be string or formula (for clustering)
  if (inherits(vcov, "formula")) {
    cluster_dims = parse_cluster_dims(vcov)
    vcov_type = "cluster"
  } else if (is.character(vcov)) {
    vcov_type = tolower(vcov[1])
    vcov_type = match.arg(vcov_type, valid_types)
  } else if (!is.null(vcov)) {
    stop("vcov must be a character string or a formula for clustering")
  }

  # Handle separate cluster argument (overrides vcov if provided)
  if (!is.null(cluster)) {
    if (!inherits(cluster, "formula") && !is.character(cluster)) {
      stop("cluster must be a formula (e.g., ~firm) or character string")
    }
    cluster_dims = parse_cluster_dims(cluster)
    vcov_type = "cluster"
  }

  list(
    vcov_type = vcov_type,
    cluster_dims = cluster_dims,
    cluster_var = unique(unlist(cluster_dims))
  )
}

#' Cluster dimensions from a formula or character vector
#'
#' Terms are separated by `+` and each term's variables by `^` (fixest's
#' syntax): `~a^b + c` (or `c("a^b", "c")`) clusters two ways, by the (a, b)
#' combinations and by c.
#' @keywords internal
parse_cluster_dims = function(x) {
  bad = function() stop(
    "Cluster variables must be given as e.g. ~firm, ~firm + year (multiway) ",
    "or ~firm^year (interacted)", call. = FALSE
  )
  split_on = function(e, op) {
    if (is.call(e) && identical(e[[1]], as.name(op)) && length(e) == 3) {
      c(split_on(e[[2]], op), split_on(e[[3]], op))
    } else {
      list(e)
    }
  }
  dims = if (inherits(x, "formula")) {
    if (length(x) != 2) bad()
    lapply(split_on(x[[2]], "+"), function(term) {
      vars = split_on(term, "^")
      if (!all(vapply(vars, is.name, logical(1)))) bad()
      vapply(vars, as.character, character(1))
    })
  } else {
    lapply(strsplit(x, "^", fixed = TRUE), trimws)
  }
  if (!length(dims) || any(vapply(dims, function(d) !length(d) || anyNA(d) || !all(nzchar(d)), logical(1)))) bad()
  dims = unique(lapply(dims, unique))
  if (length(dims) > 4) {
    stop("At most four-way clustering is supported", call. = FALSE)
  }
  dims
}

#' Column sets of a multiway cluster meat
#'
#' Cameron, Gelbach and Miller (2011): the multiway meat is the sum over the
#' nonempty subsets of the cluster dimensions of `(-1)^(|S| + 1)` times the
#' one-way meat clustered by the intersection of the dimensions in S, i.e. by
#' the union of their variables. One dimension gives one set.
#' @return List of `cols` (one character vector per set, the `n_dims`
#'   dimensions first), `sign` and `n_dims`.
#' @keywords internal
cluster_sets = function(cluster_dims) {
  k = length(cluster_dims)
  subsets = unlist(lapply(seq_len(k), function(m) utils::combn(k, m, simplify = FALSE)), recursive = FALSE)
  list(
    cols = lapply(subsets, function(s) unique(unlist(cluster_dims[s]))),
    sign = vapply(subsets, function(s) (-1)^(length(s) + 1), numeric(1)),
    n_dims = k
  )
}

#' Run a query, with 64-bit integer columns as doubles
#'
#' Drivers return BIGINT (e.g. counts) as bit64 `integer64`: RPostgres, odbc
#' (SQL Server, Spark/Databricks) and DuckDB with `bigint = "integer64"`.
#' Arithmetic that mixes a double with an integer64 truncates the double
#' (`2502.9 / n` is `2502 / n`) and `pt()`/`qt()` return nonsense for an
#' integer64 df, so results are converted on the way in. Doubles hold
#' integers exactly up to 2^53.
#' @param conn Database connection
#' @param sql Query
#' @param keys Columns to preserve for grouping and matching.
#' @keywords internal
db_query = function(conn, sql, keys = character()) {
  res = dbGetQuery(conn, sql)
  integer64_to_double(res, setdiff(names(res), keys))
}

#' Run the parts of a UNION ALL query
#'
#' As one query, or one query per part where the backend can't read a
#' temporary table twice in one query (see [dialect_reopens_temp_table()]),
#' as the parts of a query on a temporary table may each read it.
#' @param prefix SQL before each part, e.g. a `WITH` clause.
#' @param parts `SELECT` statements with the same columns.
#' @keywords internal
db_query_union = function(conn, prefix, parts) {
  if (dialect_reopens_temp_table(detect_backend(conn))) parts = paste(parts, collapse = "\nUNION ALL\n")
  do.call(rbind, lapply(parts, function(part) db_query(conn, paste0(prefix, part))))
}

#' Keys of FE levels, for matching them in R
#'
#' The same level must give the same key whether it comes from the database
#' (whose driver may return BIGINT as integer64 or as a double) or from
#' `newdata`: `as.character()` gives `"1e+05"` for the double 100000 but
#' `"100000"` for the integer64 one. Numbers are written losslessly, element
#' by element: integers (below 2^53) in full, other doubles to 17 significant
#' digits. With `numeric = TRUE` (levels stored from a numeric column),
#' strings and factors are read as numbers first, so that a factor with
#' labels such as `"1e+05"` matches too.
#'
#' @param x FE column: numbers (double, integer or integer64), strings,
#'   factors, ...
#' @param numeric Whether to key `x` as numbers (default: if it is numeric).
#' @return Character vector.
#' @keywords internal
fe_level_key = function(x, numeric = is.numeric(x) || inherits(x, "integer64")) {
  if (inherits(x, "integer64")) {
    return(as.character(x))
  }
  if (!numeric) {
    return(as.character(x))
  }
  if (!is.numeric(x)) {
    x = suppressWarnings(as.numeric(as.character(x)))
  }
  whole = !is.na(x) & is.finite(x) & x == round(x) & abs(x) < 2^53
  out = sprintf("%.17g", x)
  out[whole] = sprintf("%.0f", x[whole])
  out[is.na(x)] = NA_character_
  out
}

# Build the R data used by model matrices and numeric calculations. Cell and
# cluster matching can still use the exact columns in the query result.
prepare_model_data = function(data, numeric_vars, fe = character()) {
  for (f in fe) {
    x = data[[f]]
    # Explicit numeric ordering also keeps negative BIGINT levels in order.
    data[[f]] = if (inherits(x, "integer64")) factor(x, levels = sort(unique(x))) else factor(x)
  }
  integer64_to_double(data, setdiff(numeric_vars, fe))
}

integer64_to_double = function(data, cols) {
  convert = names(data) %in% cols & vapply(data, inherits, logical(1), "integer64")
  for (i in which(convert)) data[[i]] = as.numeric(data[[i]])
  data
}

