# Connections to the database backends started by docker/compose.yml, and to
# a Databricks workspace of your own.
#
# Sourced by test_backends.R; also handy interactively when a backend test
# fails:
#   source("inst/tinytest/backends.R"); con = backend_connect("postgres")
#
# Hosts default to localhost (the ports compose.yml publishes); the R runner
# container points them at the compose service names instead.
#
# "databricks" is not a container: it connects with odbc::databricks(), which
# reads DATABRICKS_HOST and your credentials (e.g. DATABRICKS_TOKEN), to the
# SQL warehouse or cluster in DBREG_DATABRICKS_HTTP_PATH (or DATABRICKS_SQL_PATH).
# Set DATABRICKS_ODBC_DRIVER if odbc cannot auto-discover the driver.
# On a SQL warehouse, the fixture is a session temporary table (no schema write
# permissions needed). On a cluster without session temporary tables, set
# DBREG_DATABRICKS_CATALOG and DBREG_DATABRICKS_SCHEMA to a writable schema.
# It is run only when named, never by "all".

backend_env = function(var, default) {
  val = Sys.getenv(var)
  if (nzchar(val)) val else default
}

backend_connectors = list(
  duckdb = function() DBI::dbConnect(duckdb::duckdb()),
  sqlite = function() DBI::dbConnect(RSQLite::SQLite(), ":memory:"),
  postgres = function() DBI::dbConnect(
    RPostgres::Postgres(), host = backend_env("DBREG_PG_HOST", "localhost"),
    port = 5432, user = "dbreg", password = "dbreg", dbname = "dbreg"
  ),
  mysql = function() DBI::dbConnect(
    RMariaDB::MariaDB(), host = backend_env("DBREG_MYSQL_HOST", "127.0.0.1"),
    port = 3306,
    user = "dbreg", password = "dbreg", dbname = "dbreg"
  ),
  mariadb = function() DBI::dbConnect(
    RMariaDB::MariaDB(), host = backend_env("DBREG_MARIADB_HOST", "127.0.0.1"),
    port = if (nzchar(Sys.getenv("DBREG_MARIADB_HOST"))) 3306 else 3307,
    user = "dbreg", password = "dbreg", dbname = "dbreg"
  ),
  sqlserver = function() DBI::dbConnect(
    odbc::odbc(), driver = "ODBC Driver 18 for SQL Server",
    server = backend_env("DBREG_MSSQL_HOST", "localhost"), port = 1433,
    uid = "sa", pwd = "Dbreg_pass1", TrustServerCertificate = "yes"
  ),
  # Same driver odbc::databricks() uses; UseNativeQuery stops it rewriting SQL
  spark = function() DBI::dbConnect(
    odbc::odbc(), driver = "Simba Spark ODBC Driver",
    host = backend_env("DBREG_SPARK_HOST", "localhost"), port = 10000,
    SparkServerType = 3, AuthMech = 2, UID = "dbreg", ThriftTransport = 1,
    UseNativeQuery = 1
  ),
  databricks = function() {
    http_path = backend_env("DBREG_DATABRICKS_HTTP_PATH", backend_env("DATABRICKS_SQL_PATH", ""))
    if (!nzchar(http_path)) {
      stop("Set DBREG_DATABRICKS_HTTP_PATH (or DATABRICKS_SQL_PATH) and DATABRICKS_HOST to test on Databricks",
           call. = FALSE)
    }
    conn = DBI::dbConnect(odbc::databricks(), httpPath = http_path,
                          driver = backend_env("DATABRICKS_ODBC_DRIVER", NULL))
    for (level in c("CATALOG", "SCHEMA")) {
      value = backend_env(paste0("DBREG_DATABRICKS_", level), "")
      if (nzchar(value)) DBI::dbExecute(conn, paste("USE", level, value))
    }
    conn
  }
)

# The backends compose.yml starts or that run in process: what "all" means
backends_local = setdiff(names(backend_connectors), "databricks")

# Backends named in DBREG_TEST_BACKENDS (comma-separated; "all" for every one)
backends_requested = function() {
  req = trimws(strsplit(Sys.getenv("DBREG_TEST_BACKENDS"), ",")[[1]])
  if (identical(req, "all")) backends_local else req[nzchar(req)]
}

backend_connect = function(name) {
  if (!name %in% names(backend_connectors)) {
    stop("Unknown backend '", name, "'. Known: ", toString(names(backend_connectors)))
  }
  # Container databases may still be starting: `docker compose up --wait`
  # waits for their healthchecks, but finch compose has neither, so retry
  # for up to DBREG_BACKEND_WAIT seconds (default 180)
  if (!name %in% c("postgres", "mysql", "mariadb", "sqlserver", "spark")) {
    return(backend_connectors[[name]]())
  }
  deadline = Sys.time() + as.numeric(Sys.getenv("DBREG_BACKEND_WAIT", "180"))
  repeat {
    con = tryCatch(backend_connectors[[name]](), error = function(e) e)
    if (!inherits(con, "error")) return(con)
    if (Sys.time() > deadline) stop(con)
    Sys.sleep(2)
  }
}

# dbWriteTable with a sum check, falling back to CREATE TABLE + batched
# INSERTs for drivers whose dbWriteTable fails or miswrites rows
backend_write = function(conn, name, df) {
  try(DBI::dbRemoveTable(conn, name), silent = TRUE)
  # odbc writes strings to SQL Server as VARCHAR, in the database's code page,
  # which loses non-ASCII characters outside it: NVARCHAR keeps them
  field_types = NULL
  if (identical(dbreg:::detect_backend(conn), "sqlserver")) {
    chr = names(df)[vapply(df, is.character, logical(1))]
    field_types = stats::setNames(rep("NVARCHAR(255)", length(chr)), chr)
  }
  ok = tryCatch({
    DBI::dbWriteTable(conn, name, df, field.types = field_types)
    num = names(df)[vapply(df, is.numeric, logical(1))]
    stored = DBI::dbGetQuery(conn, paste0(
      "SELECT COUNT(*) AS n_rows, ", paste0("SUM(1.0 * ", num, ") AS ", num, collapse = ", "), " FROM ", name
    ))
    sent = c(nrow(df), vapply(df[num], function(x) sum(as.numeric(x)), numeric(1)))
    isTRUE(all.equal(unname(vapply(stored, as.numeric, numeric(1))), unname(sent), tolerance = 1e-9))
  }, error = function(e) FALSE)
  if (ok) return(invisible(TRUE))
  try(DBI::dbExecute(conn, paste("DROP TABLE IF EXISTS", name)), silent = TRUE)
  backend_write_sql(conn, name, df)
}

backend_write_sql = function(conn, name, df, kind = "TABLE") {
  type = vapply(df, function(v) {
    if (is.character(v)) "STRING" else if (is.integer(v)) "INT" else "DOUBLE"
  }, "")
  DBI::dbExecute(conn, sprintf("CREATE %s %s (%s)", kind, name, paste(names(df), type, collapse = ", ")))
  lit = function(v) {
    if (is.character(v)) {
      out = dbreg:::dialect_string_literal(conn, v)
      out[is.na(v)] = "NULL"
      return(out)
    }
    out = format(v, digits = 17, scientific = FALSE, trim = TRUE)
    out[is.na(v)] = "NULL"
    if (any(is.nan(v))) out[is.nan(v)] = dbreg:::dialect_cast_double(conn, "'NaN'")
    out
  }
  rows = do.call(paste, c(lapply(df, lit), sep = ", "))
  for (chunk in split(rows, ceiling(seq_along(rows) / 500))) {
    DBI::dbExecute(conn, sprintf("INSERT INTO %s VALUES (%s)", name, paste(chunk, collapse = "), (")))
  }
  invisible(TRUE)
}

# Set up the fixture and return a function that drops it and reports leftover
# dbreg temp tables. On Spark/Databricks, skip dbWriteTable() (which fails on
# Spark and hangs/miswrites on Databricks ODBC) and check session temp objects
# via SHOW TABLES instead of dbListTables() (which lists permanent tables).
backend_fixture = function(backend, conn, name, df) {
  if (backend %in% c("databricks", "spark")) {
    temp_tbl = isTRUE(dbreg:::dialect_spark_temp_tables(conn))
    if (temp_tbl) {
      backend_write_sql(conn, name, df, kind = "OR REPLACE TEMPORARY TABLE")
    } else {
      try(DBI::dbExecute(conn, paste("DROP TABLE IF EXISTS", name)), silent = TRUE)
      backend_write_sql(conn, name, df, kind = "TABLE")
    }
    return(function() {
      drop_sql = if (temp_tbl) paste("DROP TEMPORARY TABLE IF EXISTS", name) else paste("DROP TABLE IF EXISTS", name)
      try(DBI::dbExecute(conn, drop_sql), silent = TRUE)
      tables = DBI::dbGetQuery(conn, "SHOW TABLES LIKE 'dbreg*'")
      tables[["tableName"]][as.logical(tables[["isTemporary"]])]
    })
  }
  backend_write(conn, name, df)
  function() {
    leftover = grep("dbreg", DBI::dbListTables(conn), value = TRUE)
    try(DBI::dbRemoveTable(conn, name), silent = TRUE)
    leftover
  }
}
