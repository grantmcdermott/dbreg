# Connections to the database backends started by docker/compose.yml.
#
# Sourced by test_backends.R; also handy interactively when a backend test
# fails:
#   source("inst/tinytest/backends.R"); con = backend_connect("postgres")
#
# Hosts default to localhost (the ports compose.yml publishes); the R runner
# container points them at the compose service names instead.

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
  )
)

# Backends named in DBREG_TEST_BACKENDS (comma-separated; "all" for every one)
backends_requested = function() {
  req = trimws(strsplit(Sys.getenv("DBREG_TEST_BACKENDS"), ",")[[1]])
  if (identical(req, "all")) names(backend_connectors) else req[nzchar(req)]
}

backend_connect = function(name) {
  if (!name %in% names(backend_connectors)) {
    stop("Unknown backend '", name, "'. Known: ", toString(names(backend_connectors)))
  }
  backend_connectors[[name]]()
}

# dbWriteTable, falling back to CREATE TABLE + batched INSERTs for drivers
# whose dbWriteTable doesn't work against the server (e.g. Spark over ODBC)
backend_write = function(conn, name, df) {
  try(DBI::dbRemoveTable(conn, name), silent = TRUE)
  ok = tryCatch({
    DBI::dbWriteTable(conn, name, df)
    nrow(DBI::dbGetQuery(conn, paste("SELECT * FROM", name))) == nrow(df)
  }, error = function(e) FALSE)
  if (ok) return(invisible(TRUE))
  try(DBI::dbExecute(conn, paste("DROP TABLE IF EXISTS", name)), silent = TRUE)
  type = vapply(df, function(v) {
    if (is.character(v)) "STRING" else if (is.integer(v)) "INT" else "DOUBLE"
  }, "")
  DBI::dbExecute(conn, sprintf("CREATE TABLE %s (%s)", name, paste(names(df), type, collapse = ", ")))
  lit = function(v) if (is.character(v)) dbreg:::dialect_string_literal(conn, v) else format(v, digits = 17, scientific = FALSE, trim = TRUE)
  rows = do.call(paste, c(lapply(df, lit), sep = ", "))
  for (chunk in split(rows, ceiling(seq_along(rows) / 500))) {
    DBI::dbExecute(conn, sprintf("INSERT INTO %s VALUES (%s)", name, paste(chunk, collapse = "), (")))
  }
  invisible(TRUE)
}
