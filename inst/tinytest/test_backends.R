# Cross-backend tests: the same models on every backend in DBREG_TEST_BACKENDS
# (comma-separated, or "all"), checked against fixest. Start the databases
# with docker/compose.yml; see docker/README.md. The detection tests at the
# top need no database and always run.

library(dbreg)
library(DBI)

## Backend detection (no databases needed) ----

# Native DBI drivers don't report dbms.name, so they are recognised by class.
# Fake connections stand in for the drivers (no driver packages needed).
fake = function(cls) structure(list(), class = cls)
detect = function(conn) dbreg:::detect_backend(conn)

expect_equal(detect(fake("PqConnection")), "postgres", info = "RPostgres")
expect_equal(detect(fake(c("RedshiftConnection", "PqConnection"))), "postgres", info = "RPostgres Redshift")
expect_equal(detect(fake("PostgreSQLConnection")), "postgres", info = "RPostgreSQL")
expect_equal(detect(fake("MariaDBConnection")), "mysql", info = "RMariaDB")
expect_equal(detect(fake("MySQLConnection")), "mysql", info = "RMySQL")
expect_equal(detect(fake("SQLiteConnection")), "sqlite", info = "RSQLite")
expect_equal(detect(fake("AthenaConnection")), "athena", info = "noctua / RAthena")
expect_equal(detect(fake("PrestoConnection")), "athena", info = "RPresto")
expect_equal(detect(fake("BigQueryConnection")), "bigquery", info = "bigrquery")
expect_equal(dbreg:::dialect_count("postgres"), "COUNT(*)", info = "COUNT_BIG only on SQL Server")

# Real connections
con = DBI::dbConnect(duckdb::duckdb())
expect_equal(detect(con), "duckdb")
DBI::dbDisconnect(con)
if (requireNamespace("RSQLite", quietly = TRUE)) {
  con = DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  expect_equal(detect(con), "sqlite", info = "real RSQLite connection")
  DBI::dbDisconnect(con)
}

# String literals: no database needed either.

# Spark and MySQL read backslash escapes inside a literal, and Spark reads ''
# as two literals side by side: these characters stay out of the literals
lit = function(backend, x) dbreg:::dialect_string_literal(backend, x)
strings = c("a", "b\\c", "d'e", "\\", "")
expect_equal(lit("duckdb", strings), c("'a'", "'b\\c'", "'d''e'", "'\\'", "''"), info = "standard SQL")
expect_equal(lit("postgres", strings), lit("duckdb", strings))
expect_equal(lit("spark", strings),
             c("'a'", "CONCAT('b', CHAR(92), 'c')", "CONCAT('d', CHAR(39), 'e')", "CHAR(92)", "''"), info = "Spark")
expect_equal(lit("mysql", strings), c("'a'", "_utf8mb4 X'625C63'", "'d''e'", "_utf8mb4 X'5C'", "''"), info = "MySQL")
expect_equal(lit("bigquery", c(strings, "x\ny")), c("'a'", "'b\\\\c'", "'d\\'e'", "'\\\\'", "''", "'x\\ny'"), info = "BigQuery")
expect_equal(lit("spark", "it's a\\b"), "CONCAT('it', CHAR(39), 's a', CHAR(92), 'b')")
expect_equal(lit(fake("spark_connection"), "d'e"), "CONCAT('d', CHAR(39), 'e')", info = "from a connection")
# SQL Server reads a plain literal in the database's code page, so non-ASCII
# strings take the N prefix (ASCII ones don't, so VARCHAR columns aren't
# converted on every row)
expect_equal(lit("sqlserver", c("a", "Zo\u00eb", "d'e", "\u6771\u4eac")),
             c("'a'", "N'Zo\u00eb'", "'d''e'", "N'\u6771\u4eac'"), info = "SQL Server")
expect_equal(lit("duckdb", "Zo\u00eb"), "'Zo\u00eb'", info = "N prefix on SQL Server only")
# Against a VARCHAR column, N'...' would bring in Unicode equality: converted
# to VARCHAR in the column's collation instead
vc = list(unicode = FALSE, collation = "SQL_Latin1_General_CP1_CI_AS")
expect_equal(dbreg:::dialect_string_literal("sqlserver", c("a", "Zo\u00eb"), column = vc),
             c("'a'", "CAST(N'Zo\u00eb' COLLATE SQL_Latin1_General_CP1_CI_AS AS VARCHAR(MAX))"),
             info = "SQL Server, VARCHAR column")
expect_equal(dbreg:::dialect_string_literal("sqlserver", "Zo\u00eb", column = list(unicode = TRUE, collation = "x")),
             "N'Zo\u00eb'", info = "SQL Server, NVARCHAR column")
expect_equal(dbreg:::dialect_string_literal("sqlserver", "Zo\u00eb", column = list(unicode = FALSE, collation = "x; DROP")),
             "N'Zo\u00eb'", info = "SQL Server, collation names are checked")

# odbc-style connections are still recognised by dbms.name
setClass("FakeOdbcConnection", representation(dbms = "character"))
setMethod("dbGetInfo", "FakeOdbcConnection", function(dbObj, ...) list(dbms.name = dbObj@dbms))
odbc_like = function(dbms) new("FakeOdbcConnection", dbms = dbms)
expect_equal(detect(odbc_like("Microsoft SQL Server")), "sqlserver")
expect_equal(dbreg:::dialect_count(odbc_like("Microsoft SQL Server"), "x", distinct = TRUE, alias = "n"), "COUNT_BIG(DISTINCT x) AS n")
expect_equal(detect(odbc_like("Spark SQL")), "spark")
expect_equal(detect(odbc_like("PostgreSQL")), "postgres")
expect_equal(detect(odbc_like("MySQL")), "mysql")
expect_equal(detect(odbc_like("Trino")), "athena")
expect_equal(detect(odbc_like("Oracle")), "other")

## Spark temporary objects (no databases needed) ----

# Databricks SQL warehouses have session temporary tables and reject CACHE
# TABLE; open-source Spark and Databricks clusters are the reverse. A fake
# connection records the statements it is sent. `dbsql`: the warehouse
# version current_version() reports ("" on a cluster, NA where the function
# doesn't exist: open-source Spark).
sent = new.env()
setClass("FakeSparkConnection", representation(dbsql = "character", ptr = "externalptr", connectionString = "list"))
setMethod("dbGetInfo", "FakeSparkConnection", function(dbObj, ...) list(dbms.name = "Spark SQL"))
setMethod("dbExecute", "FakeSparkConnection", function(conn, statement, ...) {
  sent[["sql"]] = c(sent[["sql"]], as.character(statement))
  0L
})
setMethod("dbGetQuery", "FakeSparkConnection", function(conn, statement, ...) {
  sent[["sql"]] = c(sent[["sql"]], as.character(statement))
  if (is.na(conn@dbsql)) stop("[UNRESOLVED_ROUTINE] Cannot resolve routine `current_version`")
  data.frame(v = if (nzchar(conn@dbsql)) conn@dbsql else NA_character_)
})
spark_like = function(dbsql, host) {
  new("FakeSparkConnection", dbsql = as.character(dbsql), ptr = new("externalptr"), connectionString = list(host = host))
}
statements = function(expr) {
  sent[["sql"]] = NULL
  force(expr)
  sent[["sql"]]
}
warehouse = spark_like("2025.35", "warehouse")
cluster = spark_like("", "cluster")
open_source = spark_like(NA, "open-source")
expect_equal(detect(warehouse), "spark")
expect_true(dbreg:::dialect_spark_temp_tables(warehouse), info = "Databricks SQL warehouse")
expect_false(dbreg:::dialect_spark_temp_tables(cluster), info = "Databricks cluster")
expect_false(dbreg:::dialect_spark_temp_tables(open_source), info = "open-source Spark")
expect_false(dbreg:::dialect_spark_temp_tables(fake("spark_connection")), info = "sparklyr")
expect_null(statements(dbreg:::dialect_spark_temp_tables(warehouse)), info = "the server is asked once per connection")
expect_null(statements(dbreg:::dialect_spark_temp_tables(open_source)), info = "the server is asked once per connection")

expect_equal(
  statements({
    dbreg:::dialect_create_temp_table("spark", warehouse, "t", "SELECT 1 AS a")
    dbreg:::dialect_drop_table("spark", warehouse, "t")
  }),
  c("CREATE OR REPLACE TEMP TABLE t AS SELECT 1 AS a", "DROP TEMP TABLE IF EXISTS t"),
  info = "warehouse: temporary tables"
)
for (conn in list(cluster, open_source)) {
  expect_equal(
    statements({
      dbreg:::dialect_create_temp_table("spark", conn, "t", "SELECT 1 AS a")
      dbreg:::dialect_drop_table("spark", conn, "t")
    }),
    c("SET spark.sql.legacy.storeAnalyzedPlanForView = true", "CREATE OR REPLACE TEMPORARY VIEW t AS SELECT 1 AS a",
      "CACHE TABLE t", "RESET spark.sql.legacy.storeAnalyzedPlanForView", "UNCACHE TABLE IF EXISTS t", "DROP VIEW IF EXISTS t"),
    info = "other Spark: cached temporary views"
  )
}

## Regular tables for temporary ones: Athena and BigQuery (no databases needed) ----

# A fake connection records the statements it is sent, and rejects those
# matching `fail`. `info`: noctua's connection info (its S3 staging dir)
setClass("FakeRegularConnection", representation(fail = "character", info = "list"))
setMethod("dbExecute", "FakeRegularConnection", function(conn, statement, ...) {
  sent[["sql"]] = c(sent[["sql"]], as.character(statement))
  if (nzchar(conn@fail) && grepl(conn@fail, statement)) stop("Access Denied")
  0L
})
regular = function(fail = "") new("FakeRegularConnection", fail = fail, info = list(s3_staging = "s3://b/stage/"))
create = function(backend, conn, name) dbreg:::dialect_create_temp_table(backend, conn, name, "SELECT 1 AS a")

athena = statements(create("athena", regular(), "t1"))
expect_true(grepl("^CREATE TABLE t1 WITH \\(format = 'PARQUET', external_location = 's3://b/stage/dbreg_tmp/t1_[a-z0-9]{8}/'\\) AS SELECT 1 AS a$", athena),
            info = "Athena: Parquet under the staging dir")
expect_equal(statements(create("athena", regular("external_location"), "t2"))[2], "CREATE TABLE t2 AS SELECT 1 AS a",
             info = "Athena: workgroup location when external_location is rejected")
op = options(dbreg.athena_tmp_location = "s3://b/mine/")
expect_error(create("athena", regular("external_location"), "t3"), "Access Denied", info = "Athena: no fallback from a set location")
options(op)
expect_equal(statements(create("bigquery", regular(), "t4")),
             "CREATE OR REPLACE TABLE t4 OPTIONS (expiration_timestamp = TIMESTAMP_ADD(CURRENT_TIMESTAMP(), INTERVAL 1 DAY)) AS SELECT 1 AS a",
             info = "BigQuery: expiring table")
expect_error(create("bigquery", regular("CREATE"), "t5"), "dbreg.bigquery_tmp_dataset", info = "BigQuery: where the tables go")
op = options(dbreg.bigquery_tmp_dataset = "p.d")
expect_equal(dbreg:::dialect_temp_name("bigquery", "t6"), "`p.d.t6`", info = "BigQuery: dataset from the option")
options(op)

# R numbers go to Spark as literals (its ODBC driver miswrites data frames),
# in several statements past max_bytes
rows_json = function(json) {
  paste0("SELECT CAST(r[0] AS INT) AS idx, r[1] AS g0 FROM (SELECT explode(from_json('", json, "', 'ARRAY<ARRAY<DOUBLE>>')) AS r) t")
}
values = data.frame(idx = 1:3, g0 = c(0.5, -2.25, 3))
expect_equal(
  statements(dbreg:::dialect_write_temp_table("spark", warehouse, "g", values)),
  paste("CREATE OR REPLACE TEMP TABLE g AS", rows_json("[[1,0.5],[2,-2.25],[3,3]]")),
  info = "literal upload, one statement"
)
expect_equal(
  statements(dbreg:::dialect_write_temp_table("spark", warehouse, "g", values, max_bytes = 20)),
  c(paste("CREATE OR REPLACE TEMP TABLE g_1 AS", rows_json("[[1,0.5],[2,-2.25]]")),
    paste("CREATE OR REPLACE TEMP TABLE g_2 AS", rows_json("[[3,3]]")),
    "CREATE OR REPLACE TEMP TABLE g AS SELECT * FROM g_1 UNION ALL SELECT * FROM g_2",
    "DROP TEMP TABLE IF EXISTS g_1", "DROP TEMP TABLE IF EXISTS g_2"),
  info = "literal upload, several statements"
)
expect_error(dbreg:::dialect_write_temp_table("spark", warehouse, "g", data.frame(idx = 1:2, g0 = c(1, NaN))),
             "finite", info = "literal upload: no NaN")
removeMethod("dbGetInfo", "FakeSparkConnection")
removeMethod("dbExecute", "FakeSparkConnection")
removeMethod("dbGetQuery", "FakeSparkConnection")
removeClass("FakeSparkConnection")

# Other backends take the data frame through the driver
con = DBI::dbConnect(duckdb::duckdb())
dbreg:::dialect_write_temp_table(con, con, "g", values)
expect_equal(DBI::dbGetQuery(con, "SELECT * FROM g ORDER BY idx"), values, info = "dbWriteTable upload")

# A UNION ALL, in one statement or (where a query can't read a temp table
# twice) one per SELECT, inserted into the first
selects = sprintf("SELECT idx, g0 * %d AS g0 FROM g", 1:3)
union = do.call(rbind, lapply(1:3, function(k) transform(values, g0 = g0 * k)))
union = union[order(union$g0), ]
rownames(union) = NULL
for (split in c(FALSE, TRUE)) {
  dbreg:::dialect_create_temp_union(con, con, "u", selects, split = split)
  expect_equal(DBI::dbGetQuery(con, "SELECT * FROM u ORDER BY g0"), union,
               info = sprintf("temp union, split = %s", split))
  DBI::dbExecute(con, "DROP TABLE u")
}
DBI::dbDisconnect(con, shutdown = TRUE)

## Models on each backend ----

if (!nzchar(Sys.getenv("DBREG_TEST_BACKENDS"))) {
  exit_file("Set DBREG_TEST_BACKENDS to run cross-backend tests")
}
if (!requireNamespace("fixest", quietly = TRUE)) exit_file("fixest not installed")
library(fixest)
source("backends.R")

tol = 1e-6
tol_ap = 1e-5 # alternating projections stop at their own tolerance

# Fixture: lower-case names (Postgres folds case), integer and string FE,
# unbalanced FE so 2-way demeaning needs alternating projections
set.seed(20261130)
n = 2000L
dat = data.frame(
  fe1 = sample.int(30L, n, TRUE),
  fe2 = sample.int(12L, n, TRUE),
  grp = sample(c("a", "b", "c", "d"), n, TRUE),
  d1 = sample.int(5L, n, TRUE),
  d2 = sample(0:1, n, TRUE),
  x1 = rnorm(n),
  x2 = rnorm(n),
  w = runif(n, 0.5, 2)
)
dat$cl = sample.int(15L, n, TRUE)
dat$fec = sprintf("f%02d", dat$fe1) # 30-level factor regressor
dat$fe1g = sprintf("g%d", (dat$fe1 - 1) %/% 5) # fe1 is nested in it
dat$z = dat$x1 + rnorm(n)
dat$d = 0.5 * dat$z + rnorm(n)
dat$y = 1 + 0.7 * dat$x1 - 0.3 * dat$x2 + 0.4 * dat$d + 0.2 * dat$d1 + sin(dat$fe1) + dat$fe2 / 10 + rnorm(n)
dat$cnt = rpois(n, exp(0.3 + 0.4 * dat$x1 + dat$fe2 / 20))
dat$bin = runif(n) < plogis(0.2 + 0.5 * dat$x1 + dat$fe2 / 20)
# Discrete instrument and endogenous regressor, for IV compress
dat$zc = sample(0:2, n, TRUE)
dat$dc = as.integer(dat$zc + rbinom(n, 1, 0.5) > 1)
# Large integer outcome: its cluster-by-cell sums pass 2^31
dat$big = as.integer(3e8 + round(1e5 * dat$y))
# Factor levels with a backslash and a quote, which string literals treat
# differently across backends
dat$lvl = sample(c("a", "b\\c", "d'e"), n, TRUE)
# Non-ASCII factor levels, which on SQL Server can fall outside the database's
# code page. All lower case, so every backend sorts them as R does; and no
# "zoe" next to "zoe" with an accent, which accent-insensitive collations
# (the default on MySQL and MariaDB) read as one level.
dat$ulvl = sample(c("a", "zo\u00eb", "\u6771\u4eac"), n, TRUE)
# A heavy-tailed regressor: Poisson IRLS with 2 FE halves its steps (at
# each of its first three iterations), whose FE values are new states too
set.seed(7)
dat$xh = rt(n, 2)
dat$cnth = rpois(n, exp(pmin(1.2 * dat$xh + rnorm(30)[dat$fe1], 8)))
# Overflowing first step (see the backend loop), and its fit on DuckDB in
# memory, the reference for every backend
set.seed(2)
dat_ov = data.frame(x = runif(1500), w = 1)
dat_ov$y = rpois(1500, exp(5 * dat_ov$x))
dat_ov = rbind(dat_ov, data.frame(x = 400, w = 0.01, y = 0)) # (far enough that the moments of the step would overflow)
if ("family" %in% names(formals(dbreg))) {
  op = options(dbreg.glm_max_iter = 5)
  coef_ov = suppressWarnings(coef(dbreg(y ~ x, data = dat_ov, family = poisson, weights = "w")))
  options(op)
}
# Group means of the regressors by fe1: the Mundlak reference (R side only)
mundlak_dat = transform(dat, m_d1 = ave(d1, fe1), m_x1 = ave(x1, fe1))

fx = function(...) suppressMessages(feols(..., data = dat, fixef.rm = "none"))

# Each case: a dbreg call on (conn, table) and the fixest reference
cases = list(
  list(label = "moments iid",
       db = function(conn) dbreg(y ~ x1 + x2, conn = conn, table = "dat", strategy = "moments"),
       ref = fx(y ~ x1 + x2, vcov = "iid")),
  list(label = "moments hc1",
       db = function(conn) dbreg(y ~ x1 + x2, conn = conn, table = "dat", strategy = "moments", vcov = "hc1"),
       ref = fx(y ~ x1 + x2, vcov = "hc1")),
  list(label = "moments cluster, weights",
       db = function(conn) dbreg(y ~ x1 + x2, conn = conn, table = "dat", strategy = "moments", vcov = ~cl, weights = "w"),
       ref = fx(y ~ x1 + x2, vcov = ~cl, weights = ~w)),
  # Factor regressors: the moments and meats are aggregated by factor cells
  # (no interactions: vcov() names them by alias, not as coef() does)
  list(label = "moments factor cells, hc1",
       db = function(conn) dbreg(y ~ x1 + x2 + grp, conn = conn, table = "dat", strategy = "moments", vcov = "hc1"),
       ref = fx(y ~ x1 + x2 + grp, vcov = "hc1")),
  list(label = "moments factor cells, cluster, weights",
       db = function(conn) dbreg(y ~ x1 + x2 + grp, conn = conn, table = "dat", strategy = "moments", vcov = ~cl, weights = "w"),
       ref = fx(y ~ x1 + x2 + grp, vcov = ~cl, weights = ~w)),
  list(label = "compress",
       db = function(conn) dbreg(y ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = "hc1"),
       ref = fx(y ~ d1 + d2, vcov = "hc1")),
  list(label = "compress, string factor",
       db = function(conn) dbreg(y ~ d2 + grp, conn = conn, table = "dat", strategy = "compress"),
       ref = fx(y ~ d2 + grp, vcov = "iid")),
  list(label = "demean 1 FE",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1, conn = conn, table = "dat", strategy = "demean", vcov = ~cl),
       ref = fx(y ~ x1 + x2 | fe1, vcov = ~cl)),
  list(label = "demean 2 FE, one nested in a multiway cluster (ssc nested)",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1 + fe2, conn = conn, table = "dat", strategy = "demean", vcov = ~fe1g + cl),
       ref = fx(y ~ x1 + x2 | fe1 + fe2, vcov = ~fe1g + cl), tol = tol_ap),
  list(label = "demean 2 FE",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1 + fe2, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(y ~ x1 + x2 | fe1 + fe2, vcov = "iid"), tol = tol_ap, solvers = TRUE),
  list(label = "demean 2 FE, weights",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1 + grp, conn = conn, table = "dat", strategy = "demean", weights = "w"),
       ref = fx(y ~ x1 + x2 | fe1 + grp, vcov = "iid", weights = ~w), tol = tol_ap, solvers = TRUE),
  # (the direct solver's crosstab of the largest FE reads its rows once per
  # other FE: MySQL can't do that in one query)
  list(label = "demean 3 FE",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1 + fe2 + grp, conn = conn, table = "dat", strategy = "demean", vcov = "hc1"),
       ref = fx(y ~ x1 + x2 | fe1 + fe2 + grp, vcov = "hc1"), tol = tol_ap, solvers = TRUE),
  list(label = "compress with FE",
       db = function(conn) dbreg(y ~ d1 | fe2, conn = conn, table = "dat", strategy = "compress"),
       ref = fx(y ~ d1 | fe2, vcov = "iid")),
  # Integer outcome and regressors: no integer AVG() or division in SQL
  list(label = "compress, integer outcome",
       db = function(conn) dbreg(cnt ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = "hc1"),
       ref = fx(cnt ~ d1 + d2, vcov = "hc1")),
  list(label = "demean 1 FE, integer outcome",
       db = function(conn) dbreg(cnt ~ d1 + x1 | fe1, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(cnt ~ d1 + x1 | fe1, vcov = "iid")),
  list(label = "demean 2 FE, integer outcome",
       db = function(conn) dbreg(cnt ~ d1 + x1 | grp + d2, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(cnt ~ d1 + x1 | grp + d2, vcov = "iid"), solvers = TRUE),
  list(label = "compress, clustered",
       db = function(conn) dbreg(y ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = ~cl),
       ref = fx(y ~ d1 + d2, vcov = ~cl)),
  # Multiway and interacted clusters: GROUP BY several columns (one of them a
  # string, one a regressor), in the score pass and both compressed paths
  list(label = "moments multiway cluster, weights",
       db = function(conn) dbreg(y ~ x1 + x2, conn = conn, table = "dat", strategy = "moments", vcov = ~cl + grp, weights = "w"),
       ref = fx(y ~ x1 + x2, vcov = ~cl + grp, weights = ~w)),
  # (factor cells: the meats are summed in SQL from the cells' scores)
  list(label = "moments factor cells, interacted and multiway cluster",
       db = function(conn) dbreg(y ~ x1 + fec, conn = conn, table = "dat", strategy = "moments", vcov = ~cl^grp + fe2),
       ref = fx(y ~ x1 + fec, vcov = ~cl^grp + fe2)),
  list(label = "demean 1 FE, multiway cluster",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1, conn = conn, table = "dat", strategy = "demean", vcov = ~cl + fe2),
       ref = fx(y ~ x1 + x2 | fe1, vcov = ~cl + fe2)),
  list(label = "compress, interacted and multiway cluster",
       db = function(conn) dbreg(y ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = ~cl^d2 + fe2),
       ref = fx(y ~ d1 + d2, vcov = ~cl^d2 + fe2)),
  list(label = "compress, multiway clustered fallback",
       db = function(conn) dbreg(y ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = ~cl^d2 + fe2, drop_missings = FALSE),
       ref = fx(y ~ d1 + d2, vcov = ~cl^d2 + fe2)),
  # Mundlak: the slopes of OLS on X and the fe1 means of X (integer d1:
  # exercises the cast before AVG())
  list(label = "mundlak, integer regressor",
       db = function(conn) dbreg(y ~ d1 + x1 | fe1, conn = conn, table = "dat", strategy = "mundlak"),
       ref = suppressMessages(feols(y ~ d1 + x1 + m_d1 + m_x1, data = mundlak_dat, vcov = "iid")),
       coefs = c("d1", "x1")),
  list(label = "iv compress, clustered",
       db = function(conn) dbivreg(y ~ d2 | dc ~ zc, conn = conn, table = "dat", strategy = "compress", vcov = ~cl),
       ref = fx(y ~ d2 | dc ~ zc, vcov = ~cl)),
  # drop_missings = FALSE forces the cluster-by-cell fallback, which sums the
  # outcome in SQL: no 32-bit integer overflow on SQL Server
  list(label = "compress, clustered fallback, large integer outcome",
       db = function(conn) dbreg(big ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = ~cl, drop_missings = FALSE),
       ref = fx(big ~ d1 + d2, vcov = ~cl)),
  list(label = "iv compress, clustered fallback, large integer outcome",
       db = function(conn) dbivreg(big ~ d2 | dc ~ zc, conn = conn, table = "dat", strategy = "compress", vcov = ~cl, drop_missings = FALSE),
       ref = fx(big ~ d2 | dc ~ zc, vcov = ~cl)),
  list(label = "factor levels with a backslash and a quote",
       db = function(conn) dbreg(y ~ x1 + lvl, conn = conn, table = "dat", strategy = "moments"),
       ref = fx(y ~ x1 + lvl, vcov = "iid")),
  list(label = "i() levels with a backslash and a quote",
       db = function(conn) dbreg(y ~ i(lvl, x1), conn = conn, table = "dat", strategy = "moments"),
       ref = fx(y ~ i(lvl, x1), vcov = "iid")),
  list(label = "non-ASCII factor levels",
       db = function(conn) dbreg(y ~ x1 + ulvl, conn = conn, table = "dat", strategy = "moments"),
       ref = fx(y ~ x1 + ulvl, vcov = "iid")),
  list(label = "non-ASCII i() levels",
       db = function(conn) dbreg(y ~ i(ulvl, x1), conn = conn, table = "dat", strategy = "moments"),
       ref = fx(y ~ i(ulvl, x1), vcov = "iid")),
  list(label = "iv moments",
       db = function(conn) dbivreg(y ~ x1 | d ~ z, conn = conn, table = "dat", strategy = "moments", vcov = "hc1"),
       ref = fx(y ~ x1 | d ~ z, vcov = "hc1")),
  list(label = "iv demean 1 FE",
       db = function(conn) dbivreg(y ~ x1 | fe1 | d ~ z, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(y ~ x1 | fe1 | d ~ z, vcov = "iid"))
)

# FE that aren't demeaned analytically: once with the direct solver (an error
# of it fails the case, rather than falling back) and once with alternating
# projections
solvers = c("direct solver" = "moments", "AP" = "iterative")
cases = unlist(lapply(cases, function(case) {
  if (!isTRUE(case[["solvers"]])) return(list(case))
  lapply(names(solvers), function(nm) {
    utils::modifyList(case, list(label = sprintf("%s (%s)", case[["label"]], nm), solver = solvers[[nm]]))
  })
}), recursive = FALSE)

# GLMs, where this version of dbreg has them
if ("family" %in% names(formals(dbreg))) {
  cases = c(cases, list(
    list(label = "poisson",
         db = function(conn) dbreg(cnt ~ x1, conn = conn, table = "dat", family = poisson),
         ref = suppressMessages(fepois(cnt ~ x1, data = dat, vcov = "iid"))),
    list(label = "binomial, logical outcome",
         db = function(conn) dbreg(bin ~ x1, conn = conn, table = "dat", family = binomial),
         ref = suppressMessages(feglm(bin ~ x1, data = dat, family = binomial(), vcov = "iid"))),
    list(label = "poisson 1 FE",
         db = function(conn) dbreg(cnt ~ x1 | fe2, conn = conn, table = "dat", family = poisson, vcov = ~cl),
         ref = suppressMessages(fepois(cnt ~ x1 | fe2, data = dat, vcov = ~cl, fixef.rm = "none")), tol = tol_ap),
    list(label = "poisson 2 FE, step halving",
         db = function(conn) dbreg(cnth ~ xh | fe1 + fe2, conn = conn, table = "dat", family = poisson),
         ref = suppressMessages(fepois(cnth ~ xh | fe1 + fe2, data = dat, vcov = "iid", fixef.rm = "none")), tol = tol_ap),
    list(label = "poisson, offset ~log()",
         db = function(conn) dbreg(cnt ~ x1 + x2, conn = conn, table = "dat", family = poisson, offset = ~log(w)),
         ref = suppressMessages(fepois(cnt ~ x1 + x2, data = dat, offset = ~log(w), vcov = "iid")))
  ))
}

for (backend in backends_requested()) {
  conn = tryCatch(backend_connect(backend), error = function(e) e)
  if (inherits(conn, "error")) {
    expect_true(FALSE, info = paste0("[", backend, "] connect: ", conditionMessage(conn)))
    next
  }
  finish = tryCatch(backend_fixture(backend, conn, "dat", dat), error = function(e) e)
  if (inherits(finish, "error")) {
    expect_true(FALSE, info = paste0("[", backend, "] write fixture: ", conditionMessage(finish)))
    DBI::dbDisconnect(conn)
    next
  }
  detected = c(mariadb = "mysql", databricks = "spark")
  expect_equal(dbreg:::detect_backend(conn), if (backend %in% names(detected)) detected[[backend]] else backend,
               info = paste0("[", backend, "] detect_backend"))

  # R numbers written to a temporary table, as the direct FE solver does:
  # stored as sent (to the last digit), also over several statements where
  # they go as SQL literals
  up = data.frame(idx = 1:300, g0 = c(0.1, -1 / 3, 1e-300, 1e300, rnorm(296)), g1 = rnorm(300) * 10^sample(-20:20, 300, TRUE))
  up_table = dbreg:::dialect_temp_name(conn, "dbreg_upload")
  stored = tryCatch({
    dbreg:::dialect_write_temp_table(conn, conn, up_table, up, max_bytes = 4000)
    DBI::dbGetQuery(conn, paste("SELECT idx, g0, g1 FROM", up_table, "ORDER BY idx"))
  }, error = function(e) e)
  if (inherits(stored, "error")) {
    expect_true(FALSE, info = paste0("[", backend, "] upload: ", conditionMessage(stored)))
  } else {
    expect_equal(as.numeric(stored[["idx"]]), as.numeric(up[["idx"]]), info = paste0("[", backend, "] upload (idx)"))
    expect_identical(stored[["g0"]], up[["g0"]], info = paste0("[", backend, "] upload (g0)"))
    expect_identical(stored[["g1"]], up[["g1"]], info = paste0("[", backend, "] upload (g1)"))
  }
  dbreg:::dialect_drop_table(conn, conn, up_table)
  # No rows (one FE: no levels left to solve), as an empty table
  stored = tryCatch({
    dbreg:::dialect_write_temp_table(conn, conn, up_table, up[0, ])
    DBI::dbGetQuery(conn, paste("SELECT COUNT(*) AS n FROM", up_table))
  }, error = function(e) e)
  expect_true(!inherits(stored, "error") && as.numeric(stored[["n"]]) == 0,
              info = paste0("[", backend, "] upload of no rows", if (inherits(stored, "error")) paste(":", conditionMessage(stored))))
  dbreg:::dialect_drop_table(conn, conn, up_table)

  for (case in cases) {
    info = paste0("[", backend, "] ", case[["label"]])
    if (nzchar(Sys.getenv("DBREG_TEST_TRACE"))) message(info)
    old_solver = if (is.null(case[["solver"]])) list() else options(dbreg.ap_solver = case[["solver"]])
    fit = tryCatch(suppressMessages(case[["db"]](conn)), error = function(e) e)
    options(old_solver)
    if (inherits(fit, "error")) {
      expect_true(FALSE, info = paste0(info, ": ", conditionMessage(fit)))
      next
    }
    ctol = if (is.null(case[["tol"]])) tol else case[["tol"]]
    ref = case[["ref"]]
    # Compare on fixest's coefficients (dbreg may also report FE as dummies)
    b_ref = coef(ref)
    se_ref = se(ref)
    names(b_ref) = names(se_ref) = sub("^fit_", "", names(b_ref))
    nm = if (is.null(case[["coefs"]])) names(b_ref) else case[["coefs"]]
    V = as.matrix(vcov(fit))
    expect_equal(unname(coef(fit)[nm]), unname(b_ref[nm]), tolerance = ctol, info = paste(info, "(coef)"))
    expect_equal(unname(sqrt(diag(V)[nm])), unname(as.vector(se_ref[nm])), tolerance = ctol, info = paste(info, "(se)"))
    expect_equal(as.numeric(fit[["nobs_orig"]]), as.numeric(nobs(ref)), info = paste(info, "(nobs)"))
  }

  # GLMs with FE stop at the crosstab cap off DuckDB (no AP fallback), and
  # linear models fall back to AP there
  if (backend != "duckdb" && "family" %in% names(formals(dbreg))) {
    op = options(dbreg.fe_max_crosstab = 5, dbreg.ap_solver = "auto")
    fit = tryCatch(suppressMessages(dbreg(cnt ~ x1 | fe1 + fe2, conn = conn, table = "dat", family = poisson)), error = function(e) e)
    expect_true(inherits(fit, "error") && grepl("fe_max_crosstab", conditionMessage(fit)) && !grepl("mundlak", conditionMessage(fit)),
                info = paste0("[", backend, "] GLM at the crosstab cap: an error"))
    # "moments" lifts the cap
    options(dbreg.ap_solver = "moments")
    fit = tryCatch(suppressMessages(dbreg(cnt ~ x1 | fe1 + fe2, conn = conn, table = "dat", family = poisson)), error = function(e) e)
    ref = suppressMessages(fepois(cnt ~ x1 | fe1 + fe2, data = dat, fixef.rm = "none"))
    expect_true(!inherits(fit, "error") && isTRUE(all.equal(unname(coef(fit)), unname(coef(ref)), tolerance = tol_ap)),
                info = paste0("[", backend, "] GLM with dbreg.ap_solver = \"moments\": no cap", if (inherits(fit, "error")) paste(":", conditionMessage(fit))))
    options(op)
  }

  # A first step that overshoots (a high-leverage row of tiny weight): eta
  # passes exp()'s range, an error on Postgres and SQL Server, where DuckDB
  # gives Inf and halves the step. Every backend follows DuckDB's path.
  if ("family" %in% names(formals(dbreg))) {
    fin_ov = tryCatch(backend_fixture(backend, conn, "dat_ov", dat_ov), error = function(e) e)
    if (inherits(fin_ov, "error")) {
      expect_true(FALSE, info = paste0("[", backend, "] write overflow fixture: ", conditionMessage(fin_ov)))
    } else {
      op = options(dbreg.glm_max_iter = 5)
      fit = suppressWarnings(tryCatch(dbreg(y ~ x, conn = conn, table = "dat_ov", family = poisson, weights = "w"), error = function(e) e))
      options(op)
      expect_true(!inherits(fit, "error") && isTRUE(all.equal(coef(fit), coef_ov, tolerance = 1e-8)),
                  info = paste0("[", backend, "] poisson, overflowing step: DuckDB's path", if (inherits(fit, "error")) paste(":", conditionMessage(fit))))
      fin_ov()
    }
  }

  # NaN is missing, where a floating-point NaN is a value rather than a NULL
  if (!is.null(dbreg:::dialect_is_nan(conn, "x1"))) {
    nan_table = dbreg:::dialect_temp_name(conn, "dat_nan")
    dbreg:::dialect_drop_table(conn, conn, nan_table)
    dbreg:::dialect_create_temp_table(conn, conn, nan_table, paste0(
      "SELECT fe1, x2, y, w, cl, CASE WHEN cl = 7 AND d2 = 1 THEN ",
      dbreg:::dialect_cast_double(conn, "'NaN'"), " ELSE x1 END AS x1 FROM dat"
    ))
    dat_nan = transform(dat, x1 = ifelse(cl == 7 & d2 == 1, NaN, x1))
    nan_cases = list(
      list(label = "NaN regressor, moments",
           db = function(conn) dbreg(y ~ x1 + x2, conn = conn, table = nan_table, strategy = "moments", vcov = "hc1"),
           ref = suppressMessages(feols(y ~ x1 + x2, dat_nan, vcov = "hc1", notes = FALSE))),
      list(label = "NaN regressor, demean with weights",
           db = function(conn) dbreg(y ~ x1 + x2 | fe1, conn = conn, table = nan_table, strategy = "demean", weights = "w"),
           ref = suppressMessages(feols(y ~ x1 + x2 | fe1, dat_nan, vcov = "iid", weights = ~w, fixef.rm = "none", notes = FALSE)))
    )
    for (case in nan_cases) {
      info = paste0("[", backend, "] ", case[["label"]])
      if (nzchar(Sys.getenv("DBREG_TEST_TRACE"))) message(info)
      fit = tryCatch(suppressMessages(case[["db"]](conn)), error = function(e) e)
      if (inherits(fit, "error")) {
        expect_true(FALSE, info = paste0(info, ": ", conditionMessage(fit)))
        next
      }
      ref = case[["ref"]]
      expect_equal(unname(coef(fit)[names(coef(ref))]), unname(coef(ref)), tolerance = tol, info = paste(info, "(coef)"))
      expect_equal(unname(sqrt(diag(as.matrix(vcov(fit))))[names(coef(ref))]), unname(as.vector(se(ref))), tolerance = tol, info = paste(info, "(se)"))
      expect_equal(as.numeric(fit[["nobs_orig"]]), as.numeric(nobs(ref)), info = paste(info, "(nobs)"))
    }
    dbreg:::dialect_drop_table(conn, conn, nan_table)
  }

  # dbbinsreg: same bins and fits as on DuckDB
  if (backend != "duckdb") {
    duck = DBI::dbConnect(duckdb::duckdb())
    DBI::dbWriteTable(duck, "dat", dat)
    brk = c(floor(min(dat$x1)), -1, -0.3, 0.3, 1, ceiling(max(dat$x1))) # fixed breaks
    # SQLite hangs on points of degree > 0 with a continuous x ("too many
    # columns in result set"), so it checks only the binned means
    pts_list = if (backend == "sqlite") list(c(0, 0)) else list(c(0, 0), c(1, 0))
    for (pts in pts_list) {
      info = paste0("[", backend, "] dbbinsreg points = ", deparse(pts))
      if (nzchar(Sys.getenv("DBREG_TEST_TRACE"))) message(info)
      a = tryCatch(dbbinsreg(y ~ x1, conn = conn, table = "dat", binspos = brk, points = pts, plot = FALSE)[["points"]],
                   error = function(e) e)
      if (inherits(a, "error")) {
        expect_true(FALSE, info = paste0(info, ": ", conditionMessage(a)))
        next
      }
      b = dbbinsreg(y ~ x1, conn = duck, table = "dat", binspos = brk, points = pts, plot = FALSE)[["points"]]
      expect_equal(a[["fit"]], b[["fit"]], tolerance = 1e-6, info = info)
    }
    info = paste0("[", backend, "] dbbinsreg quantile breaks")
    if (nzchar(Sys.getenv("DBREG_TEST_TRACE"))) message(info)
    a = tryCatch(dbbinsreg(y ~ x1, conn = conn, table = "dat", nbins = 5, plot = FALSE)[["points"]],
                 error = function(e) e)
    if (inherits(a, "error")) {
      expect_true(FALSE, info = paste0(info, ": ", conditionMessage(a)))
    } else {
      b = dbbinsreg(y ~ x1, conn = duck, table = "dat", nbins = 5, plot = FALSE)[["points"]]
      expect_equal(a[["fit"]], b[["fit"]], tolerance = 1e-6, info = info)
    }
    DBI::dbDisconnect(duck)
  }

  # The fixture's strings, which are literals where dbWriteTable() fails:
  # stored as sent?
  for (v in c("lvl", "ulvl")) {
    expect_equal(sort(DBI::dbGetQuery(conn, paste("SELECT DISTINCT", v, "FROM dat"))[[1]]), sort(unique(dat[[v]])),
                 info = paste0("[", backend, "] fixture strings (", v, ")"))
  }

  # SQL Server VARCHAR columns. Under a legacy SQL collation, Unicode rules
  # equate "strasse" with the same word spelled with a sharp s and the
  # column's own rules don't; and a column whose collation differs from the
  # database's stores characters outside the database's code page. Also on a
  # temporary table, whose metadata is read the same way.
  if (backend == "sqlserver") {
    vdat = data.frame(
      y = dat$y, x1 = dat$x1,
      vlvl = sample(c("a", "strasse", "stra\u00dfe"), n, TRUE),
      jlvl = sample(c("a", "b", "\u6771\u4eac"), n, TRUE)
    )
    # odbc sends strings in the database's code page, so they go through an
    # NVARCHAR table and the server converts them to each column's own
    for (tbl in c("dat_varchar", "dat_varchar_src")) try(DBI::dbRemoveTable(conn, tbl), silent = TRUE)
    DBI::dbWriteTable(conn, "dat_varchar_src", vdat, field.types = c(vlvl = "NVARCHAR(20)", jlvl = "NVARCHAR(20)"))
    DBI::dbExecute(conn, paste(
      "CREATE TABLE dat_varchar (y FLOAT, x1 FLOAT,",
      "vlvl VARCHAR(20) COLLATE SQL_Latin1_General_CP1_CI_AS, jlvl VARCHAR(20) COLLATE Japanese_CI_AS)"
    ))
    DBI::dbExecute(conn, "INSERT INTO dat_varchar SELECT y, x1, vlvl, jlvl FROM dat_varchar_src")
    DBI::dbRemoveTable(conn, "dat_varchar_src")
    for (v in c("vlvl", "jlvl")) {
      expect_equal(sort(DBI::dbGetQuery(conn, paste("SELECT DISTINCT", v, "FROM dat_varchar"))[[1]]), sort(unique(vdat[[v]])),
                   info = sprintf("[sqlserver] VARCHAR fixture strings (%s)", v))
    }
    DBI::dbExecute(conn, "SELECT * INTO #dat_varchar FROM dat_varchar")
    for (tbl in c("dat_varchar", "#dat_varchar")) {
      for (v in c("vlvl", "jlvl")) {
        info = sprintf("[sqlserver] VARCHAR levels (%s, %s)", v, tbl)
        fml = stats::as.formula(paste("y ~ x1 +", v))
        fit = tryCatch(dbreg(fml, conn = conn, table = tbl, strategy = "moments"), error = function(e) e)
        ref = suppressMessages(feols(fml, vdat, vcov = "iid"))
        if (inherits(fit, "error")) {
          expect_true(FALSE, info = paste0(info, ": ", conditionMessage(fit)))
        } else {
          expect_equal(unname(coef(fit)[names(coef(ref))]), unname(coef(ref)), tolerance = tol, info = paste(info, "(coef)"))
        }
      }
    }
    DBI::dbExecute(conn, "DROP TABLE #dat_varchar")
    DBI::dbRemoveTable(conn, "dat_varchar")
  }

  # dialect_sample(): syntax and row count on every backend
  info = paste0("[", backend, "] dialect_sample")
  if (nzchar(Sys.getenv("DBREG_TEST_TRACE"))) message(info)
  q = dbreg:::dialect_sample(conn, "x1", "dat", "x1 > 0", 50L, n_rows = sum(dat$x1 > 0))
  s = tryCatch(DBI::dbGetQuery(conn, q), error = function(e) e)
  if (inherits(s, "error")) {
    expect_true(FALSE, info = paste0(info, ": ", conditionMessage(s)))
  } else {
    expect_true(nrow(s) > 0L && nrow(s) <= 50L, info = paste(info, "(rows)"))
  }

  leftover = finish()
  expect_equal(length(leftover), 0L, info = paste0("[", backend, "] temp tables dropped: ", toString(leftover)))
  DBI::dbDisconnect(conn)
}
