library(dbreg)
if (!requireNamespace("fixest", quietly = TRUE)) exit_file("fixest not installed")
library(fixest)

# NaN is a value on DuckDB (and Spark), not a NULL: it passes IS NOT NULL,
# sorts above every number (so a NaN weight is "> 0") and makes every moment
# NaN. It is missing all the same, as in R. References: feols(), which drops
# NaN rows like NA rows.
set.seed(42)
n = 400
dat = data.frame(
  fe1 = sample(8, n, TRUE), fe2 = sample(5, n, TRUE), d = sample(0:2, n, TRUE),
  x1 = rnorm(n), x2 = rnorm(n), w = runif(n, 0.5, 2),
  day = as.Date("2024-01-01") + sample(0:3, n, TRUE),
  txt = sample(c("NaN", "b", "c"), n, TRUE) # a text level, not a number
)
dat$z = dat$x1 + rnorm(n)
dat$y = 1 + dat$x1 - 0.5 * dat$x2 + dat$d + rnorm(n)
dat$x1[c(3, 77)] = NaN
dat$y[10] = NaN
dat$x2[5] = NA
dat$w[20] = NaN
dat$z[30] = NaN
fx = function(...) suppressMessages(feols(..., data = dat, fixef.rm = "none", notes = FALSE))
tol = 1e-8

same = function(fit, ref, info, coefs = names(coef(ref))) {
  expect_equal(unname(coef(fit)[coefs]), unname(coef(ref)[coefs]), tolerance = tol, info = paste(info, "(coef)"))
  expect_equal(unname(sqrt(diag(as.matrix(vcov(fit))))[coefs]), unname(se(ref)[coefs]), tolerance = tol, info = paste(info, "(se)"))
  expect_equal(as.numeric(fit[["nobs_orig"]]), as.numeric(nobs(ref)), info = paste(info, "(nobs)"))
}

same(dbreg(y ~ x1 + x2, data = dat, strategy = "moments"), fx(y ~ x1 + x2, vcov = "iid"), "moments")
same(dbreg(y ~ x1 + x2 | fe1, data = dat, strategy = "demean", vcov = "hc1"), fx(y ~ x1 + x2 | fe1, vcov = "hc1"), "demean")
same(dbreg(y ~ d | fe2, data = dat, strategy = "compress"), fx(y ~ d | fe2, vcov = "iid"), "compress, NaN outcome")
same(dbreg(y ~ x2 | fe1 + fe2, data = dat, strategy = "demean", weights = "w"), fx(y ~ x2 | fe1 + fe2, vcov = "iid", weights = ~w),
     "NaN weight")

# A database table rather than a data frame
con = DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "dat", dat)
same(dbreg(y ~ x1 + x2, conn = con, table = "dat", strategy = "moments"), fx(y ~ x1 + x2, vcov = "iid"), "table")
expect_equal(dbreg:::sql_not_nan(con, "FROM dat", c("fe1", "x1", "day", "txt", "y")),
             c("NOT isnan(CAST(x1 AS DOUBLE))", "NOT isnan(CAST(y AS DOUBLE))"),
             info = "only floating-point columns are tested")
expect_equal(dbreg:::sql_not_nan(con, "FROM dat", c("fe1", "txt")), character(0))
expect_equal(dbreg:::sql_not_nan(con, "FROM dat", "no_such_column"), character(0), info = "a failing query is left to the fit")
expect_equal(dbreg:::sql_not_nan(NULL, "FROM dat", "x1"), character(0))
# A result without the requested columns (a driver that returns nothing for
# an empty query): no filter, but a warning rather than silence
setOldClass(c("dbreg_fake_spark", "spark_connection"))
setMethod("dbGetQuery", c("dbreg_fake_spark", "character"), function(conn, statement, ...) data.frame())
fake_spark = structure(list(), class = c("dbreg_fake_spark", "spark_connection"))
expect_warning(out <- dbreg:::sql_not_nan(fake_spark, "FROM dat", "x1"), "NaN values are not treated as missing")
expect_equal(out, character(0))
DBI::dbDisconnect(con, shutdown = TRUE)

# Dates and text are left alone: a level called "NaN" is a level
same(dbreg(y ~ x2 | txt + day, data = dat, strategy = "compress"), fx(y ~ x2 | txt + day, vcov = "iid"), "text and date FE")

# IV: NaN in the instrument
fit = dbivreg(y ~ x2 | x1 ~ z, data = dat)
ref = fx(y ~ x2 | x1 ~ z, vcov = "iid")
expect_equal(unname(coef(fit)[c("x1", "x2")]), unname(coef(ref)[c("fit_x1", "x2")]), tolerance = tol, info = "IV (coef)")
expect_equal(as.numeric(fit[["nobs_orig"]]), as.numeric(nobs(ref)), info = "IV (nobs)")

# Backends without a NaN (or where it isn't handled yet): no clause
expect_null(dbreg:::dialect_is_nan("sqlserver", "x"))
# BigQuery has IS_NAN()
expect_equal(dbreg:::dialect_is_nan("bigquery", "x"), "IS_NAN(CAST(x AS FLOAT64))")
# Postgres has no isnan(), but NaN = NaN there
expect_equal(dbreg:::dialect_is_nan("postgres", "x"), "(CAST(x AS DOUBLE PRECISION) = CAST('NaN' AS DOUBLE PRECISION))")
expect_equal(dbreg:::dialect_is_nan("spark", c("x", "y")), c("isnan(CAST(x AS DOUBLE))", "isnan(CAST(y AS DOUBLE))"))

# dbbinsreg: the same rows as on the data without the NaN rows
complete = dat[complete.cases(dat[c("y", "x1")]), ]
a = dbbinsreg(y ~ x1, data = dat, nbins = 5, plot = FALSE)
b = dbbinsreg(y ~ x1, data = complete, nbins = 5, plot = FALSE)
expect_equal(a$points, b$points, info = "dbbinsreg: NaN rows are missing")
