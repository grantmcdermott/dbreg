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
expect_equal(lit("spark", "it's a\\b"), "CONCAT('it', CHAR(39), 's a', CHAR(92), 'b')")
expect_equal(lit(fake("spark_connection"), "d'e"), "CONCAT('d', CHAR(39), 'e')", info = "from a connection")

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
dat$z = dat$x1 + rnorm(n)
dat$d = 0.5 * dat$z + rnorm(n)
dat$y = 1 + 0.7 * dat$x1 - 0.3 * dat$x2 + 0.4 * dat$d + 0.2 * dat$d1 + sin(dat$fe1) + dat$fe2 / 10 + rnorm(n)
dat$cnt = rpois(n, exp(0.3 + 0.4 * dat$x1 + dat$fe2 / 20))
# Discrete instrument and endogenous regressor, for IV compress
dat$zc = sample(0:2, n, TRUE)
dat$dc = as.integer(dat$zc + rbinom(n, 1, 0.5) > 1)
# Large integer outcome: its cluster-by-cell sums pass 2^31
dat$big = as.integer(3e8 + round(1e5 * dat$y))
# Factor levels with a backslash and a quote, which string literals treat
# differently across backends
dat$lvl = sample(c("a", "b\\c", "d'e"), n, TRUE)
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
  list(label = "compress",
       db = function(conn) dbreg(y ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = "hc1"),
       ref = fx(y ~ d1 + d2, vcov = "hc1")),
  list(label = "compress, string factor",
       db = function(conn) dbreg(y ~ d2 + grp, conn = conn, table = "dat", strategy = "compress"),
       ref = fx(y ~ d2 + grp, vcov = "iid")),
  list(label = "demean 1 FE",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1, conn = conn, table = "dat", strategy = "demean", vcov = ~cl),
       ref = fx(y ~ x1 + x2 | fe1, vcov = ~cl)),
  list(label = "demean 2 FE (AP)",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1 + fe2, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(y ~ x1 + x2 | fe1 + fe2, vcov = "iid"), tol = tol_ap),
  list(label = "demean 2 FE (AP), weights",
       db = function(conn) dbreg(y ~ x1 + x2 | fe1 + grp, conn = conn, table = "dat", strategy = "demean", weights = "w"),
       ref = fx(y ~ x1 + x2 | fe1 + grp, vcov = "iid", weights = ~w), tol = tol_ap),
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
  list(label = "demean 2 FE (AP), integer outcome",
       db = function(conn) dbreg(cnt ~ d1 + x1 | grp + d2, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(cnt ~ d1 + x1 | grp + d2, vcov = "iid")),
  list(label = "compress, clustered",
       db = function(conn) dbreg(y ~ d1 + d2, conn = conn, table = "dat", strategy = "compress", vcov = ~cl),
       ref = fx(y ~ d1 + d2, vcov = ~cl)),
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
  list(label = "iv moments",
       db = function(conn) dbivreg(y ~ x1 | d ~ z, conn = conn, table = "dat", strategy = "moments", vcov = "hc1"),
       ref = fx(y ~ x1 | d ~ z, vcov = "hc1")),
  list(label = "iv demean 1 FE",
       db = function(conn) dbivreg(y ~ x1 | fe1 | d ~ z, conn = conn, table = "dat", strategy = "demean"),
       ref = fx(y ~ x1 | fe1 | d ~ z, vcov = "iid"))
)

# GLMs, where this version of dbreg has them
if ("family" %in% names(formals(dbreg))) {
  cases = c(cases, list(
    list(label = "poisson",
         db = function(conn) dbreg(cnt ~ x1, conn = conn, table = "dat", family = poisson),
         ref = suppressMessages(fepois(cnt ~ x1, data = dat, vcov = "iid"))),
    list(label = "poisson 1 FE",
         db = function(conn) dbreg(cnt ~ x1 | fe2, conn = conn, table = "dat", family = poisson, vcov = ~cl),
         ref = suppressMessages(fepois(cnt ~ x1 | fe2, data = dat, vcov = ~cl, fixef.rm = "none")), tol = tol_ap)
  ))
}

for (backend in backends_requested()) {
  conn = tryCatch(backend_connect(backend), error = function(e) e)
  if (inherits(conn, "error")) {
    expect_true(FALSE, info = paste0("[", backend, "] connect: ", conditionMessage(conn)))
    next
  }
  setup = tryCatch(backend_write(conn, "dat", dat), error = function(e) e)
  if (inherits(setup, "error")) {
    expect_true(FALSE, info = paste0("[", backend, "] write fixture: ", conditionMessage(setup)))
    DBI::dbDisconnect(conn)
    next
  }
  expect_equal(dbreg:::detect_backend(conn), sub("mariadb", "mysql", backend),
               info = paste0("[", backend, "] detect_backend"))

  for (case in cases) {
    info = paste0("[", backend, "] ", case[["label"]])
    if (nzchar(Sys.getenv("DBREG_TEST_TRACE"))) message(info)
    fit = tryCatch(suppressMessages(case[["db"]](conn)), error = function(e) e)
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

  # NaN is missing, where a floating-point NaN is a value rather than a NULL
  if (!is.null(dbreg:::dialect_is_nan(conn, "x1"))) {
    try(DBI::dbExecute(conn, "DROP TABLE IF EXISTS dat_nan"), silent = TRUE)
    DBI::dbExecute(conn, paste0(
      "CREATE TABLE dat_nan AS SELECT fe1, x2, y, w, cl, CASE WHEN cl = 7 AND d2 = 1 THEN ",
      dbreg:::dialect_cast_double(conn, "'NaN'"), " ELSE x1 END AS x1 FROM dat"
    ))
    dat_nan = transform(dat, x1 = ifelse(cl == 7 & d2 == 1, NaN, x1))
    nan_cases = list(
      list(label = "NaN regressor, moments",
           db = function(conn) dbreg(y ~ x1 + x2, conn = conn, table = "dat_nan", strategy = "moments", vcov = "hc1"),
           ref = suppressMessages(feols(y ~ x1 + x2, dat_nan, vcov = "hc1", notes = FALSE))),
      list(label = "NaN regressor, demean with weights",
           db = function(conn) dbreg(y ~ x1 + x2 | fe1, conn = conn, table = "dat_nan", strategy = "demean", weights = "w"),
           ref = suppressMessages(feols(y ~ x1 + x2 | fe1, dat_nan, vcov = "iid", weights = ~w, fixef.rm = "none", notes = FALSE)))
    )
    for (case in nan_cases) {
      info = paste0("[", backend, "] ", case[["label"]])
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
    try(DBI::dbExecute(conn, "DROP TABLE IF EXISTS dat_nan"), silent = TRUE)
  }

  # dbbinsreg: same bins and fits as on DuckDB
  if (backend != "duckdb") {
    duck = DBI::dbConnect(duckdb::duckdb())
    DBI::dbWriteTable(duck, "dat", dat)
    brk = c(floor(min(dat$x1)), -1, -0.3, 0.3, 1, ceiling(max(dat$x1))) # fixed: quantiles are sampled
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
    DBI::dbDisconnect(duck)
  }

  # The fixture's strings, which are literals where dbWriteTable() fails:
  # stored as sent?
  expect_equal(sort(DBI::dbGetQuery(conn, "SELECT DISTINCT lvl FROM dat")[[1]]), sort(unique(dat$lvl)),
               info = paste0("[", backend, "] fixture strings"))

  leftover = grep("dbreg", DBI::dbListTables(conn), value = TRUE)
  expect_equal(length(leftover), 0L, info = paste0("[", backend, "] temp tables dropped: ", toString(leftover)))
  try(DBI::dbRemoveTable(conn, "dat"), silent = TRUE)
  DBI::dbDisconnect(conn)
}
