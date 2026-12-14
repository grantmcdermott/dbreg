# SQL dialects
#
# Everything that differs between database backends lives here, so the rest
# of the package writes portable SQL and asks this file for the parts that
# vary. Conventions:
#
# - Functions are named dialect_*() and take `backend` first: a backend name
#   from detect_backend(), or a connection to detect it from.
# - dialect_*() functions that return SQL don't run it; the ones that run it
#   (temp tables) take the connection second.
# - Backend capabilities are dialect_*() predicates (e.g.
#   dialect_reopens_temp_table()), so other files never test backend names.
#
# Portable SQL builders (sql_weighted_mean(), sql_linear_predictor(), ...)
# keep the sql_ prefix and live with the code that uses them.

# Backends ----

#' Detect the SQL backend of a connection
#'
#' @param conn A DBI database connection object.
#' @return Backend name: one of `"duckdb"`, `"postgres"`, `"mysql"` (also
#'   MariaDB), `"sqlite"`, `"sqlserver"`, `"spark"` (also Databricks),
#'   `"athena"` (also Presto/Trino), `"bigquery"`, `"other"` or `"unknown"`.
#' @keywords internal
detect_backend = function(conn) {
  name = backend_from_class(conn)
  if (!is.null(name)) {
    return(name)
  }
  # odbc connections (SQL Server, Spark/Databricks, ...) report the DBMS
  info = try(dbGetInfo(conn), silent = TRUE)
  if (inherits(info, "try-error")) {
    return("unknown")
  }
  dbms = tolower(paste(info[["dbms.name"]], collapse = " "))
  if (grepl("duckdb", dbms)) {
    "duckdb"
  } else if (grepl("sql server|azure sql|microsoft sql server", dbms)) {
    "sqlserver"
  } else if (grepl("postgres|redshift", dbms)) {
    "postgres"
  } else if (grepl("sqlite", dbms)) {
    "sqlite"
  } else if (grepl("mysql|mariadb", dbms)) {
    "mysql"
  } else if (grepl("spark|databricks", dbms)) {
    "spark"
  } else if (grepl("athena|presto|trino", dbms)) {
    "athena"
  } else {
    "other"
  }
}

#' Backend from the connection class
#'
#' Native DBI drivers (RPostgres, RMariaDB, RSQLite, ...) don't report
#' `dbms.name` in [DBI::dbGetInfo()], so they are recognised by class. Class
#' names are matched as strings, so no driver package is needed.
#' @param conn A DBI database connection object.
#' @return Backend name, or `NULL` when the class isn't known.
#' @keywords internal
backend_from_class = function(conn) {
  classes = list(
    duckdb = "duckdb_connection",
    bigquery = "BigQueryConnection",
    postgres = c("PqConnection", "PostgreSQLConnection"), # RPostgres (incl. Redshift), RPostgreSQL
    mysql = c("MariaDBConnection", "MySQLConnection"), # RMariaDB, RMySQL
    sqlite = "SQLiteConnection",
    athena = c("AthenaConnection", "PrestoConnection"), # noctua/RAthena, RPresto
    spark = "spark_connection" # sparklyr
  )
  for (name in names(classes)) {
    if (inherits(conn, classes[[name]])) return(name)
  }
  NULL
}

# A backend name, from a name or a connection
dialect_backend = function(backend) {
  if (is.character(backend)) backend else detect_backend(backend)
}

# Capabilities ----

#' Backend capabilities
#'
#' - `dialect_folds_case()`: Postgres folds unquoted identifiers to lower case,
#'   and Athena/Trino stores and returns them in lower case. On these backends,
#'   safe identifiers must be lower case (both to reference columns and to read
#'   results back by name).
#' - `dialect_reopens_temp_table()`: whether one query can read a temporary
#'   table more than once. MySQL can't ("Can't reopen table"). Where it
#'   can't, run one query per read and combine the results in R when only
#'   aggregates are needed (as the alternating projections' convergence check
#'   does), or build a table with [dialect_create_temp_union()].
#' - `dialect_inlines_projections()`: whether the optimizer substitutes a
#'   subquery's computed columns into every expression of the query that reads
#'   it. DuckDB does, so an aggregate of many products of demeaned columns
#'   recomputes the demeaning in each; `OFFSET 0` on the subquery keeps them
#'   apart (at some cost in parallelism for plain columns).
#' - `dialect_ap_method()`: default implementation of alternating projections
#'   (see `dbreg.ap_method` in [dbreg-options]): `"window"` on Spark, where
#'   each table write is costly, `"join"` elsewhere.
#' - `dialect_spark_temp_tables()`: whether a Spark connection has session
#'   temporary tables. Databricks SQL warehouses do, and reject `CACHE TABLE`;
#'   open-source Spark and Databricks clusters are the reverse (see
#'   [dialect-temp-tables]). The connection metadata is the same for all of
#'   them, so this asks the server (`current_version()`, which only Databricks
#'   has, with a `dbsql_version` only on warehouses) and keeps the answer for
#'   the connection.
#' - `dialect_regular_temp_tables()`: whether temporary tables are regular
#'   tables, dropped when done: Athena/Presto/Trino, which have no temporary
#'   tables, and BigQuery, which has them only in scripts and sessions
#'   (bigrquery opens neither). See [dialect-temp-tables].
#' - `dialect_temp_tables_hold_rows()`: whether a temporary table holds its
#'   rows, rather than a plan over the tables it was built from. Spark's cached
#'   temporary views (open-source Spark, Databricks clusters) keep the
#'   analyzed plan of their query, so a table built from one built from
#'   another carries the plans of all of them: tables chained over iterations
#'   (as GLMs could) grow until the driver runs out of memory. Where they
#'   don't hold rows, cut such chains by writing values from R.
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param conn Database connection.
#' @name dialect-capabilities
#' @keywords internal
NULL

#' @rdname dialect-capabilities
dialect_folds_case = function(backend) {
  dialect_backend(backend) %in% c("postgres", "athena")
}

#' @rdname dialect-capabilities
dialect_reopens_temp_table = function(backend) {
  dialect_backend(backend) != "mysql"
}

#' @rdname dialect-capabilities
dialect_regular_temp_tables = function(backend) {
  dialect_backend(backend) %in% c("athena", "bigquery")
}

#' @rdname dialect-capabilities
dialect_temp_tables_hold_rows = function(conn) {
  dialect_backend(conn) != "spark" || dialect_spark_temp_tables(conn)
}

#' @rdname dialect-capabilities
dialect_inlines_projections = function(backend) {
  dialect_backend(backend) == "duckdb"
}

#' @rdname dialect-capabilities
dialect_ap_method = function(backend) {
  if (dialect_backend(backend) == "spark") "window" else "join"
}

#' @rdname dialect-capabilities
dialect_spark_temp_tables = function(conn) {
  # (sparklyr connects to clusters, never to a SQL warehouse)
  if (inherits(conn, "spark_connection")) {
    return(FALSE)
  }
  key = connection_key(conn)
  if (!is.null(key) && !is.null(dialect_cache[[key]])) {
    return(dialect_cache[[key]])
  }
  version = tryCatch(
    dbGetQuery(conn, "SELECT current_version().dbsql_version AS v")[["v"]],
    error = function(e) NULL
  )
  out = length(version) == 1L && !is.na(version) && nzchar(as.character(version))
  if (!is.null(key)) dialect_cache[[key]] = out
  out
}

# Answers to capability questions that cost a query, per connection
dialect_cache = new.env(parent = emptyenv())

# Key of a connection in `dialect_cache`: the address of its external pointer
# (DBI connections are S4 objects around one) and its endpoint, so that an
# address reused by a later connection to another server doesn't match. NULL
# without a pointer: the answer is then asked again each time.
connection_key = function(conn) {
  slots = attributes(conn)
  ptr = Filter(function(x) typeof(x) == "externalptr", slots)
  if (!length(ptr)) {
    return(NULL)
  }
  endpoint = slots[["connectionString"]] # (odbc)
  if (!is.list(endpoint)) endpoint = list()
  endpoint = endpoint[tolower(names(endpoint)) %in% c("dsn", "host", "server", "port", "httppath")]
  paste(c(class(conn)[1L], utils::capture.output(print(ptr[[1L]]))[1L], unlist(endpoint, use.names = FALSE)), collapse = "|")
}

# Expressions ----

#' Cast to double precision
#'
#' `FLOAT` is single precision on DuckDB, MySQL, Spark and Athena (`REAL`),
#' which limits moment accuracy to ~1e-7. Use each backend's 8-byte type.
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param x SQL expression(s).
#' @keywords internal
dialect_cast_double = function(backend, x) {
  type = switch(
    dialect_backend(backend),
    postgres = "DOUBLE PRECISION",
    sqlserver = "FLOAT",
    bigquery = "FLOAT64",
    "DOUBLE"
  )
  sprintf("CAST(%s AS %s)", x, type)
}

#' Cast an expression to an integer type
#'
#' Bin ids from `FLOOR()` are doubles on some backends; casting before
#' [dialect_cast_string()] keeps the labels as "1", "2", ... rather than "1.0".
#' @inheritParams dialect_cast_double
#' @keywords internal
dialect_cast_int = function(backend, x) {
  type = switch(dialect_backend(backend),
    "mysql" = "SIGNED",
    "bigquery" = "INT64",
    "sqlserver" = "INT",
    "spark" = "INT",
    "INTEGER"
  )
  sprintf("CAST(%s AS %s)", x, type)
}

#' Cast an expression to a string type
#'
#' Used to make integer codes (e.g. bin ids) categorical, since dbreg treats
#' character columns as factors.
#' @inheritParams dialect_cast_double
#' @keywords internal
dialect_cast_string = function(backend, x) {
  type = switch(dialect_backend(backend),
    "spark" = "STRING",
    "bigquery" = "STRING",
    "mysql" = "CHAR",
    "VARCHAR(20)"
  )
  sprintf("CAST(%s AS %s)", x, type)
}

#' String literal
#'
#' Standard SQL doubles a quote inside a literal and reads every other
#' character as is. Spark and MySQL also read backslash escapes (`'b\\c'` is
#' `bc`), and Spark reads `''` as the end of one literal and the start of
#' another (`'O''Brien'` is `OBrien`), so a comparison with such a literal
#' matched no row. Server settings change both rules, so strings with these
#' characters are written without them: on Spark as the concatenation of the
#' other pieces and of `CHAR()` codes, on MySQL as a hexadecimal literal
#' (which, unlike `CHAR()`, compares under the column's collation there).
#' BigQuery reads only backslash escapes (no doubled quote): there a
#' backslash, quote, newline or carriage return is escaped with a backslash.
#'
#' SQL Server reads a plain literal in the database's code page, so a
#' character outside it became `?` or a near match (an accented letter as its
#' base letter) and the comparison missed the row, or matched another level.
#' Non-ASCII strings there are written for the column they are compared with
#' (`column`): with the `N` prefix for a Unicode column (`NVARCHAR`, `NCHAR`),
#' or when the column is unknown. For a `VARCHAR` column, `N'...'` would bring
#' in Unicode rules, which under legacy `SQL_*` collations equate strings the
#' column's own rules (and so `SELECT DISTINCT`) keep apart, such as `strasse`
#' and the same word with a sharp s: there the `N` literal is converted to
#' `VARCHAR` in the column's collation, whose code page (unlike the database's)
#' holds every character the column can store.
#' @inheritParams dialect_cast_double
#' @param x Character vector (or values to convert to one).
#' @param column The column `x` is compared with, as described by
#'   [dialect_string_columns()]: a list with `unicode` (logical) and
#'   `collation` (character), or `NULL` if unknown. Only SQL Server reads it.
#' @return SQL expressions, one per element of `x`.
#' @keywords internal
dialect_string_literal = function(backend, x, column = NULL) {
  backend = dialect_backend(backend)
  x = as.character(x)
  quoted = function(s) paste0("'", gsub("'", "''", s, fixed = TRUE), "'")
  out = quoted(x)
  if (backend == "sqlserver") {
    wide = grepl("[^\\x01-\\x7f]", enc2utf8(x), perl = TRUE)
    out[wide] = paste0("N", out[wide])
    collation = column[["collation"]]
    if (isFALSE(column[["unicode"]]) && isTRUE(grepl("^[A-Za-z0-9_]+$", collation))) {
      out[wide] = sprintf("CAST(%s COLLATE %s AS VARCHAR(MAX))", out[wide], collation)
    }
    return(out)
  }
  if (backend == "bigquery") {
    # Backslash escapes, no doubled quote and no raw newline in a literal
    x = gsub("\\", "\\\\", x, fixed = TRUE)
    x = gsub("'", "\\'", x, fixed = TRUE)
    x = gsub("\n", "\\n", x, fixed = TRUE)
    x = gsub("\r", "\\r", x, fixed = TRUE)
    return(paste0("'", x, "'"))
  }
  special = switch(backend, spark = "[\\\\']", mysql = "\\\\", NULL)
  if (is.null(special)) {
    return(out)
  }
  hit = grepl(special, x)
  out[hit] = vapply(x[hit], function(s) {
    if (backend == "mysql") {
      return(sprintf("_utf8mb4 X'%s'", paste(toupper(as.character(charToRaw(enc2utf8(s)))), collapse = "")))
    }
    at = gregexpr(special, s)
    codes = vapply(regmatches(s, at)[[1L]], utf8ToInt, integer(1))
    pieces = quoted(regmatches(s, at, invert = TRUE)[[1L]])
    # pieces and codes in turn (one more piece than codes), less empty pieces
    parts = c(rbind(pieces, c(sprintf("CHAR(%d)", codes), "''")))
    parts = parts[parts != "''"]
    if (length(parts) == 1L) parts else sprintf("CONCAT(%s)", paste(parts, collapse = ", "))
  }, character(1), USE.NAMES = FALSE)
  out
}

#' String columns of a query
#'
#' On SQL Server, the type and collation of each column of `query`, from
#' `sp_describe_first_result_set`, which reads the query's metadata without
#' running it. Used to write the literals a column is compared with
#' ([dialect_string_literal()]).
#' @param conn A DBI connection.
#' @param query A `SELECT` statement.
#' @param vars The names of its columns, in order: the metadata is matched to
#'   them by position (two names can differ only in case, on a case-sensitive
#'   database).
#' @return A list named by `vars`, each a list with `unicode` (whether the
#'   column is `NVARCHAR`, `NCHAR` or `NTEXT`) and `collation` (`NA` for a
#'   column that isn't a string); `NULL` on other backends or when the
#'   metadata can't be read.
#' @keywords internal
dialect_string_columns = function(conn, query, vars) {
  if (detect_backend(conn) != "sqlserver") {
    return(NULL)
  }
  desc = tryCatch(
    DBI::dbGetQuery(conn, paste0("EXEC sp_describe_first_result_set @tsql = N'", gsub("'", "''", query, fixed = TRUE), "'")),
    error = function(e) NULL
  )
  if (is.null(desc) || nrow(desc) != length(vars) || !all(c("system_type_name", "collation_name") %in% names(desc))) {
    return(NULL)
  }
  if ("column_ordinal" %in% names(desc)) {
    desc = desc[order(desc[["column_ordinal"]]), , drop = FALSE]
  }
  out = lapply(seq_along(vars), function(i) list(
    unicode = grepl("^n(var)?char|^ntext", tolower(desc[["system_type_name"]][i])),
    collation = as.character(desc[["collation_name"]][i])
  ))
  stats::setNames(out, vars)
}

#' NaN test
#'
#' On DuckDB, Spark, Postgres and BigQuery a floating-point NaN is a value, not a
#' `NULL`: it passes `IS NOT NULL`, sorts above every number (so a NaN weight
#' passes `> 0`) and turns every sum it enters into NaN. Postgres has no
#' `isnan()`, but there NaN equals NaN (also for `NUMERIC`). SQL Server, MySQL
#' and SQLite store no NaN. `NULL` is returned for those and for the backends
#' where NaN is not handled yet (e.g. Athena).
#' @inheritParams dialect_cast_double
#' @return SQL predicate(s), or `NULL`.
#' @keywords internal
dialect_is_nan = function(backend, x) {
  backend = dialect_backend(backend)
  switch(backend,
    duckdb = ,
    spark = sprintf("isnan(%s)", dialect_cast_double(backend, x)),
    postgres = sprintf("(%s = %s)", dialect_cast_double(backend, x), dialect_cast_double(backend, "'NaN'")),
    bigquery = sprintf("IS_NAN(%s)", dialect_cast_double(backend, x)),
    NULL
  )
}

#' Count rows or values
#'
#' `COUNT_BIG` on SQL Server, where `COUNT` is a 32-bit `INT` that overflows
#' on large tables, and `COUNT` elsewhere, which already returns a 64-bit
#' integer (and `CAST(... AS BIGINT)` is invalid on MySQL). [db_query()] reads
#' 64-bit results as doubles.
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param expr Expression to count (default `"*"`).
#' @param distinct Logical; if `TRUE`, count distinct values.
#' @param alias Optional column alias.
#' @return SQL expression, e.g. `"COUNT(*)"` or `"COUNT(*) AS n"`.
#' @keywords internal
dialect_count = function(backend, expr = "*", distinct = FALSE, alias = NULL) {
  fn = if (dialect_backend(backend) == "sqlserver") "COUNT_BIG" else "COUNT"
  out = paste0(fn, "(", if (distinct) "DISTINCT ", expr, ")")
  if (is.null(alias)) out else paste(out, "AS", alias)
}

#' Approximate count of distinct tuples
#'
#' HyperLogLog over the columns, in one scan and without the hash table (and,
#' on distributed engines, the shuffle) of an exact count. A standard error of
#' about 1%, set explicitly where the default is looser (Trino 2.3%, Spark
#' 5%). `NULL` on backends without one (count exactly instead).
#' - DuckDB: `approx_count_distinct()` over `hash()` of the columns.
#' - Athena/Presto/Trino: `approx_distinct()` over a `ROW` of the columns,
#'   which it hashes by type (a string key could merge distinct tuples).
#' - Spark: `approx_count_distinct()` over `xxhash64()` of the columns.
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param cols Column names.
#' @return SQL expression, or `NULL`.
#' @keywords internal
dialect_approx_count_distinct = function(backend, cols) {
  key = paste(cols, collapse = ", ")
  switch(dialect_backend(backend),
    duckdb = sprintf("approx_count_distinct(hash(%s))", key),
    athena = if (length(cols) == 1L) {
      sprintf("approx_distinct(%s, 0.01)", key)
    } else {
      sprintf("approx_distinct(ROW(%s), 0.01)", key)
    },
    spark = sprintf("approx_count_distinct(xxhash64(%s), 0.01)", key),
    NULL
  )
}

#' Natural logarithm
#'
#' `LN()` on most backends. SQL Server calls it `LOG()`. RSQLite's SQLite has
#' no `LN()`, and its `LOG()` is natural while SQLite's built-in `log()` is
#' base 10, so SQLite divides by `LOG(e)`: right in either case.
#' @inheritParams dialect_cast_double
#' @keywords internal
dialect_ln = function(backend, x) {
  switch(dialect_backend(backend),
    sqlserver = sprintf("LOG(%s)", x),
    sqlite = sprintf("(LOG(%s) / LOG(2.718281828459045))", x),
    sprintf("LN(%s)", x)
  )
}

#' Random number expression
#' @param backend Backend name from [detect_backend()], or a connection.
#' @return SQL expression for a random value (e.g. `"RANDOM()"`, `"NEWID()"`).
#' @keywords internal
dialect_random = function(backend) {
  switch(dialect_backend(backend),
    "sqlserver" = "NEWID()",
    "mysql" = ,
    "bigquery" = "RAND()",
    "RANDOM()"
  )
}

# Queries ----

#' Random sample of rows
#'
#' Returns about `n` rows drawn at random from the rows matching `where_clause`.
#' The filter is applied *before* sampling, so the sample isn't thinned by
#' missing values. Uses native sampling where it is a real random sample and
#' otherwise `ORDER BY RANDOM() LIMIT n`.
#'
#' Spark's `TABLESAMPLE (n ROWS)` is a `LIMIT n` (the first rows the scan
#' returns, not a random sample), so Spark uses a Bernoulli filter on `rand()`
#' with a small oversampling factor, then a random shuffle of that subset down
#' to `n` rows.
#'
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param select_clause The SELECT clause (e.g., "*" or "col1, col2")
#' @param table_name Table to sample from
#' @param where_clause WHERE clause without "WHERE" keyword (or NULL)
#' @param n Number of rows to sample
#' @param n_rows Number of rows matching `where_clause`. Needed for Spark to
#'   choose the sampling probability.
#' @return Complete SQL query for sampling
#' @keywords internal
dialect_sample = function(backend, select_clause, table_name, where_clause, n, n_rows = NULL) {
  backend = dialect_backend(backend)
  where_sql = if (!is.null(where_clause)) paste("WHERE", where_clause) else ""

  if (backend == "duckdb") {
    # DuckDB: efficient reservoir sampling. USING SAMPLE runs before WHERE in
    # the same SELECT, so filter in a subquery first.
    glue("SELECT {select_clause} FROM (SELECT * FROM {table_name} {where_sql}) __dbbinsreg_filtered USING SAMPLE {n} ROWS")
  } else if (backend == "spark") {
    # Spark: TABLESAMPLE (n ROWS) is a LIMIT, not random. Filter randomly with
    # ~20% headroom (the exact size is trimmed by LIMIT after a shuffle).
    p = if (is.null(n_rows) || n_rows <= 0) 1 else min(1, 1.2 * n / n_rows)
    rand_where = if (p < 1) {
      paste(c(if (!is.null(where_clause)) where_clause, sprintf("rand() < %.10g", p)), collapse = " AND ")
    } else {
      where_clause
    }
    rand_where_sql = if (!is.null(rand_where)) paste("WHERE", rand_where) else ""
    glue("SELECT {select_clause} FROM {table_name} {rand_where_sql} ORDER BY rand() LIMIT {n}")
  } else if (backend == "sqlserver") {
    # SQL Server: TABLESAMPLE is block-level, not row-level; use TOP with NEWID()
    glue("SELECT TOP {n} {select_clause} FROM {table_name} {where_sql} ORDER BY NEWID()")
  } else {
    # Postgres and Athena/Presto/Trino (whose TABLESAMPLE BERNOULLI only takes
    # a percentage), SQLite, MySQL and others: ORDER BY RANDOM() LIMIT n
    glue("SELECT {select_clause} FROM {table_name} {where_sql} ORDER BY {dialect_random(backend)} LIMIT {n}")
  }
}

#' Limit the rows of a query
#'
#' SQL Server uses `TOP` after `SELECT`, others `LIMIT` at the end.
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param query The SQL query string
#' @param n Number of rows to limit to
#' @keywords internal
dialect_limit = function(backend, query, n) {
  if (dialect_backend(backend) == "sqlserver") {
    sub("^SELECT", paste("SELECT TOP", n), query, ignore.case = TRUE)
  } else {
    paste(query, "LIMIT", n)
  }
}

# Temporary tables ----

#' Temporary tables
#'
#' - `dialect_temp_name()`: name for a temporary table (`#` prefix for SQL
#'   Server's local temp tables; on BigQuery, qualified by
#'   `getOption("dbreg.bigquery_tmp_dataset")` when set).
#' - `dialect_create_temp_table()`: creates one from a `SELECT` (`SELECT ...
#'   INTO` on SQL Server, `CREATE TEMPORARY TABLE ... AS` elsewhere). On Spark
#'   it is a session temporary table where there are some
#'   ([dialect_spark_temp_tables()]) and a cached temporary view otherwise.
#'   Athena/Presto/Trino and BigQuery have no temporary tables dbreg can use
#'   ([dialect_regular_temp_tables()]): it is a regular table, which
#'   `dialect_drop_table()` removes. Athena writes it as Parquet under
#'   `getOption("dbreg.athena_tmp_location")` or else the connection's
#'   `s3_staging_dir` (in a `dbreg_tmp/` prefix), and it is dropped with its
#'   S3 files; on BigQuery it goes to the connection's default dataset (or
#'   `getOption("dbreg.bigquery_tmp_dataset")`) and expires after a day.
#' - `dialect_write_temp_table()`: creates one from an R data frame of
#'   numbers: [DBI::dbWriteTable()] (to a regular table on BigQuery), except
#'   on Spark and Athena, where the
#'   rows are written as literals in the SQL. Through the Spark ODBC driver,
#'   `dbWriteTable()` fails on open-source Spark (which rejects its `CREATE
#'   TABLE` and its parameterised `INSERT`) and has stored other rows than the
#'   ones sent, without an error, on Databricks.
#' - `dialect_create_temp_union()`: creates one as the `UNION ALL` of several
#'   `SELECT`s. Where one query can't read a temporary table twice
#'   ([dialect_reopens_temp_table()]), or with `split = TRUE`, each `SELECT`
#'   runs as its own statement: the first creates the table and the others
#'   `INSERT` into it, or, on Spark (whose temporary views take no `INSERT`),
#'   each is written to a table of its own and these are stacked.
#' - `dialect_drop_table()`: drops one if it exists, ignoring errors.
#' @param backend Backend name from [detect_backend()], or a connection.
#' @param conn Database connection.
#' @param name Table name (from `dialect_temp_name()`), or base name.
#' @param select_sql The `SELECT` statement (without `CREATE TABLE`).
#' @param selects Character vector of `SELECT` statements with the same
#'   columns.
#' @param split Whether to run each of `selects` as its own statement.
#' @param data Data frame of finite integer and double columns.
#' @param max_bytes Approximate largest size of one SQL statement of literals;
#'   more rows are split over several statements.
#' @name dialect-temp-tables
#' @keywords internal
NULL

#' @rdname dialect-temp-tables
dialect_temp_name = function(backend, name) {
  backend = dialect_backend(backend)
  dataset = getOption("dbreg.bigquery_tmp_dataset")
  if (backend == "sqlserver") {
    paste0("#", name)
  } else if (backend == "bigquery" && !is.null(dataset)) {
    paste0("`", dataset, ".", name, "`")
  } else {
    name
  }
}

#' @rdname dialect-temp-tables
dialect_create_temp_table = function(backend, conn, name, select_sql) {
  backend = dialect_backend(backend)
  if (backend == "spark" && !dialect_spark_temp_tables(conn)) {
    # Open-source Spark and Databricks clusters: no CREATE TEMPORARY TABLE ...
    # AS. A temporary view is lazy, so it would be recomputed by every query
    # that reads it: cache it (CACHE TABLE is eager and spills to disk). By
    # default a view stores its SQL text, so it breaks when a view it reads
    # from is dropped (as the alternating projections do); store the analyzed
    # plan instead, for this statement only. Replace rather than fail, since
    # session temp views can linger across scopes.
    plan_conf = "spark.sql.legacy.storeAnalyzedPlanForView"
    tryCatch(dbExecute(conn, glue("SET {plan_conf} = true")), error = function(e) NULL)
    on.exit(tryCatch(dbExecute(conn, glue("RESET {plan_conf}")), error = function(e) NULL), add = TRUE)
    dbExecute(conn, glue("CREATE OR REPLACE TEMPORARY VIEW {name} AS {select_sql}"))
    return(dbExecute(conn, glue("CACHE TABLE {name}")))
  }
  sql = if (backend == "sqlserver") {
    # SQL Server: SELECT ... INTO #table FROM ...
    paste0(sub("^SELECT", paste0("SELECT * INTO ", name, " FROM (SELECT"), select_sql, ignore.case = TRUE), ") AS __subq")
  } else if (backend == "spark") {
    # Databricks SQL warehouse: session temporary tables, and no CACHE TABLE
    # (a view left uncached would be recomputed by every reader). Replace
    # rather than fail, as above.
    glue("CREATE OR REPLACE TEMP TABLE {name} AS {select_sql}")
  } else if (dialect_regular_temp_tables(backend)) {
    return(create_regular_table(backend, conn, name, select_sql))
  } else {
    glue("CREATE TEMPORARY TABLE {name} AS {select_sql}")
  }
  dbExecute(conn, sql)
}

# Athena/Presto/Trino and BigQuery: no temporary tables dbreg can use (none
# on Athena; on BigQuery only in scripts and sessions, which bigrquery
# doesn't open). A regular table instead, dropped by dialect_drop_table(),
# with a clause that places it (Athena: S3, which needs an empty location,
# hence the random suffix, unless the workgroup has one) or expires it after
# a day in case it isn't dropped (BigQuery, where an existing one is
# replaced rather than fail).
create_regular_table = function(backend, conn, name, select_sql) {
  sql = function(clause) paste(c(
    if (backend == "bigquery") "CREATE OR REPLACE TABLE" else "CREATE TABLE",
    name, clause, "AS", select_sql
  ), collapse = " ")
  if (backend == "bigquery") {
    return(regular_table_hint(backend, dbExecute(conn, sql(paste0("OPTIONS (", bigquery_expiry, ")")))))
  }
  location = athena_tmp_location(conn, name)
  if (is.null(location)) {
    return(regular_table_hint(backend, dbExecute(conn, sql(NULL))))
  }
  # A workgroup that overrides client-side settings places the table itself
  # (and rejects external_location): then retry without one, unless the
  # location was set explicitly (fail rather than write elsewhere).
  athena_tables[[name]] = location
  located = paste0("WITH (format = 'PARQUET', external_location = ", dialect_string_literal(backend, location), ")")
  tryCatch(dbExecute(conn, sql(located)), error = function(e) {
    rm(list = name, envir = athena_tables)
    if (!is.null(getOption("dbreg.athena_tmp_location"))) stop(e)
    regular_table_hint(backend, tryCatch(dbExecute(conn, sql(NULL)), error = function(e2) stop(e)))
  })
}

# (the expiry of BigQuery's regular tables)
bigquery_expiry = "expiration_timestamp = TIMESTAMP_ADD(CURRENT_TIMESTAMP(), INTERVAL 1 DAY)"

# Evaluates `expr`, adding to a permission or missing-location error where
# the regular tables go
regular_table_hint = function(backend, expr) {
  where = list(athena = c("Athena", "dbreg.athena_tmp_location"), bigquery = c("BigQuery", "dbreg.bigquery_tmp_dataset"))[[backend]]
  tryCatch(expr, error = function(e) {
    if (!grepl("denied|permission|not found|dataset|database|schema|location", conditionMessage(e), ignore.case = TRUE)) stop(e)
    stop(conditionMessage(e), "\n[dbreg] ", where[1], " has no temporary tables dbreg can use, so it creates regular ",
         "tables (named dbreg_*), which needs permission to create them where they go: see ?`dbreg-options` (",
         "options(", where[2], ")).", call. = FALSE)
  })
}

#' @rdname dialect-temp-tables
dialect_create_temp_union = function(backend, conn, name, selects, split = !dialect_reopens_temp_table(backend)) {
  backend = dialect_backend(backend)
  if (!split || length(selects) == 1L) {
    return(invisible(dialect_create_temp_table(backend, conn, name, paste(selects, collapse = " UNION ALL "))))
  }
  if (backend != "spark") {
    dialect_create_temp_table(backend, conn, name, selects[1L])
    for (sql in selects[-1L]) dbExecute(conn, paste("INSERT INTO", name, sql))
    return(invisible(NULL))
  }
  parts = paste0(name, "_", seq_along(selects))
  on.exit(for (part in parts) dialect_drop_table(backend, conn, part), add = TRUE)
  for (k in seq_along(selects)) {
    dialect_create_temp_table(backend, conn, parts[k], selects[k])
  }
  invisible(dialect_create_temp_table(backend, conn, name, paste0("SELECT * FROM ", parts, collapse = " UNION ALL ")))
}

#' @rdname dialect-temp-tables
dialect_write_temp_table = function(backend, conn, name, data, max_bytes = 4 * 1024^2) {
  backend = dialect_backend(backend)
  if (backend == "athena") {
    return(invisible(athena_write_temp_table(conn, name, data, max_bytes = min(max_bytes, 2e5))))
  }
  if (backend == "bigquery") {
    # (a regular table, as in dialect_create_temp_table(); bigrquery reads
    # the name without backticks)
    return(invisible(regular_table_hint(backend, {
      dbWriteTable(conn, gsub("`", "", name, fixed = TRUE), data, overwrite = TRUE)
      dbExecute(conn, glue("ALTER TABLE {name} SET OPTIONS ({bigquery_expiry})"))
    })))
  }
  if (backend != "spark") {
    return(invisible(dbWriteTable(conn, name, data, temporary = TRUE)))
  }
  if (!all(vapply(data, function(x) is.numeric(x) && all(is.finite(x)), logical(1)))) {
    stop("Only finite numbers can be written as SQL literals.", call. = FALSE)
  }
  if (!nrow(data)) {
    # An empty table with the columns' types (as JSON, `[[]]` would explode
    # into one empty row, whose r[0] is out of bounds: one FE in a GLM)
    cols = ifelse(vapply(data, is.integer, logical(1)), dialect_cast_int(backend, "NULL"), dialect_cast_double(backend, "NULL"))
    return(invisible(dialect_create_temp_table(backend, conn, name, paste0(
      "SELECT ", paste(cols, "AS", names(data), collapse = ", "), " FROM (SELECT 1 AS dbreg_one) t WHERE 1 = 0"
    ))))
  }
  # One JSON array of rows per statement: a single string literal, which the
  # parser reads far faster than as many VALUES rows (and exactly: 17
  # significant digits round-trip a double)
  rows = paste0("[", do.call(paste, c(lapply(data, function(x) sprintf("%.17g", x)), sep = ",")), "]")
  element = sprintf("r[%d]", seq_along(data) - 1L)
  int = vapply(data, is.integer, logical(1))
  element[int] = dialect_cast_int(backend, element[int])
  select = function(rows) {
    paste0(
      "SELECT ", paste(element, "AS", names(data), collapse = ", "),
      " FROM (SELECT explode(from_json('[", paste(rows, collapse = ","), "]', 'ARRAY<ARRAY<DOUBLE>>')) AS r) t"
    )
  }
  # (one statement per part, stacked into `name`)
  parts = unname(split(rows, cumsum(nchar(rows) + 1) %/% max_bytes))
  dialect_create_temp_union(backend, conn, name, vapply(parts, select, character(1)), split = TRUE)
}

# S3 locations of the Athena tables created here, by name (for the warning
# when they can't be deleted)
athena_tables = new.env()

# S3 location for a table Athena creates: under
# getOption("dbreg.athena_tmp_location"), else the connection's staging
# directory (noctua/RAthena; NULL for other Presto/Trino drivers)
athena_tmp_location = function(conn, name) {
  root = getOption("dbreg.athena_tmp_location")
  if (is.null(root) && isS4(conn)) {
    root = tryCatch(conn@info[["s3_staging"]], error = function(e) NULL)
  }
  if (is.null(root) || !nzchar(root)) {
    return(NULL)
  }
  suffix = paste(sample(c(letters, 0:9), 8, replace = TRUE), collapse = "")
  paste0(sub("/*$", "/", root), "dbreg_tmp/", name, "_", suffix, "/")
}

# Athena: rows as VALUES literals in a CREATE TABLE AS (DBI's dbWriteTable()
# makes no temporary tables there, and noctua's uploads a file per table).
# Every literal is written in exponent form, so each column is DOUBLE
# throughout (a bare 2.5 would be DECIMAL); integer columns are cast back.
# Queries are capped at 256 KB, so rows are split over several statements.
athena_write_temp_table = function(conn, name, data, max_bytes) {
  if (!all(vapply(data, function(x) is.numeric(x) && all(is.finite(x)), logical(1)))) {
    stop("Only finite numbers can be written as SQL literals.", call. = FALSE)
  }
  int = vapply(data, is.integer, logical(1))
  cols = paste0("c", seq_along(data))
  element = ifelse(int, dialect_cast_int("athena", cols), dialect_cast_double("athena", cols))
  head = paste0("SELECT ", paste(element, "AS", names(data), collapse = ", "), " FROM (VALUES ")
  tail = paste0(") AS t(", paste(cols, collapse = ", "), ")")
  if (!nrow(data)) {
    zero = paste0("(", paste(rep("0e0", length(data)), collapse = ", "), ")")
    return(dialect_create_temp_table("athena", conn, name, paste0(head, zero, tail, " WHERE 1 = 0")))
  }
  rows = paste0("(", do.call(paste, c(lapply(data, function(x) sprintf("%.17e", as.double(x))), sep = ", ")), ")")
  parts = unname(split(rows, cumsum(nchar(rows) + 2) %/% max_bytes))
  selects = vapply(parts, function(r) paste0(head, paste(r, collapse = ", "), tail), character(1))
  dialect_create_temp_union("athena", conn, name, selects, split = TRUE)
}

#' @rdname dialect-temp-tables
dialect_drop_table = function(backend, conn, name) {
  backend = dialect_backend(backend)
  if (backend == "athena" && inherits(conn, "AthenaConnection")) {
    # DROP TABLE leaves an Athena table's files in S3: noctua/RAthena's
    # dbRemoveTable() deletes them too (confirm = TRUE skips its prompt).
    # Unlike temporary tables, what it misses stays: say so. Tables never
    # created (e.g. on early exit) are skipped quietly.
    location = athena_tables[[name]]
    if (!is.null(location)) rm(list = name, envir = athena_tables)
    if (!isTRUE(tryCatch(dbExistsTable(conn, name), error = function(e) TRUE))) {
      return(invisible(NULL))
    }
    return(invisible(tryCatch(
      suppressMessages(dbRemoveTable(conn, name, delete_data = TRUE, confirm = TRUE)),
      error = function(e) {
        # (noctua deletes the files first: drop the table from the catalog anyway)
        tryCatch(dbExecute(conn, glue("DROP TABLE IF EXISTS {name}")), error = function(e2) NULL)
        warning(sprintf(
          "[dbreg] Could not delete the S3 files of the Athena table %s (%s). They remain at %s. Deleting them needs s3:ListBucket and s3:DeleteObject there (see ?`dbreg-options`).",
          name, conditionMessage(e), if (is.null(location)) "the workgroup's output location" else location
        ), call. = FALSE)
      }
    )))
  }
  spark_view = backend == "spark" && !dialect_spark_temp_tables(conn)
  if (spark_view) {
    # (temp views, cached by dialect_create_temp_table())
    tryCatch(dbExecute(conn, glue("UNCACHE TABLE IF EXISTS {name}")), error = function(e) NULL)
  }
  sql = if (backend == "sqlserver") {
    glue("IF OBJECT_ID('tempdb..{name}') IS NOT NULL DROP TABLE {name}")
  } else if (spark_view) {
    glue("DROP VIEW IF EXISTS {name}")
  } else if (backend == "spark") {
    glue("DROP TEMP TABLE IF EXISTS {name}")
  } else {
    glue("DROP TABLE IF EXISTS {name}")
  }
  tryCatch(dbExecute(conn, sql), error = function(e) NULL)
}
