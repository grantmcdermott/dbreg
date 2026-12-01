library(dbreg)

# Drivers that return BIGINT (counts) as bit64 integer64 -- RPostgres, odbc
# for SQL Server and Spark/Databricks -- must give the same results as those
# that return doubles. DuckDB's bigint = "integer64" mimics them.
con64 = tryCatch(DBI::dbConnect(duckdb::duckdb(bigint = "integer64")), error = function(e) NULL)
if (is.null(con64)) exit_file("duckdb integer64 mode unavailable (bit64 not installed?)")
con = DBI::dbConnect(duckdb::duckdb())

set.seed(7)
n = 3000L
dat = data.frame(
  fe1 = sample.int(150, n, TRUE), fe2 = sample.int(40, n, TRUE),
  fe3 = sample.int(6, n, TRUE), d1 = sample.int(5, n, TRUE),
  x1 = rnorm(n), w = runif(n, 0.5, 2)
)
dat[["cl"]] = sample.int(20, n, TRUE)
dat[["z"]] = dat[["x1"]] + rnorm(n)
dat[["d"]] = 0.5 * dat[["z"]] + rnorm(n)
dat[["y"]] = dat[["x1"]] + 0.4 * dat[["d"]] + 0.2 * dat[["d1"]] + sin(dat[["fe1"]]) + rnorm(n)
dat = dat[-sample.int(n, 300), ] # unbalanced
DBI::dbWriteTable(con, "dat", dat)
DBI::dbWriteTable(con64, "dat", dat)

expect_same = function(fit, fit64, label) {
  expect_equal(fit64[["coeftable"]], fit[["coeftable"]], tolerance = 1e-10, info = paste(label, "(coeftable)"))
  expect_equal(unclass(as.matrix(vcov(fit64))), unclass(as.matrix(vcov(fit))), tolerance = 1e-10,
               check.attributes = FALSE, info = paste(label, "(vcov)"))
  expect_equal(confint(fit64), confint(fit), tolerance = 1e-10, info = paste(label, "(confint)"))
  expect_false(inherits(fit64[["nobs_orig"]], "integer64"), info = paste(label, "(nobs_orig is not integer64)"))
  expect_false(inherits(fit64[["df_residual"]], "integer64"), info = paste(label, "(df_residual is not integer64)"))
}

cases = list(
  list(label = "moments iid", args = list(y ~ x1 + d1, strategy = "moments")),
  list(label = "moments hc1, weights", args = list(y ~ x1 + d1, strategy = "moments", vcov = "hc1", weights = "w")),
  list(label = "moments cluster", args = list(y ~ x1 + d1, strategy = "moments", vcov = ~cl)),
  list(label = "compress", args = list(y ~ d1, strategy = "compress", vcov = "hc1")),
  list(label = "compress cluster", args = list(y ~ d1 | fe3, strategy = "compress", vcov = ~cl)),
  list(label = "demean 1 FE cluster", args = list(y ~ x1 | fe1, strategy = "demean", vcov = ~cl)),
  list(label = "demean 3 FE", args = list(y ~ x1 | fe1 + fe2 + fe3, strategy = "demean")),
  list(label = "mundlak", args = list(y ~ x1 | fe1 + fe2, strategy = "mundlak", vcov = "hc1"))
)
for (case in cases) {
  fit = do.call(dbreg, c(case[["args"]], list(conn = con, table = "dat")))
  fit64 = do.call(dbreg, c(case[["args"]], list(conn = con64, table = "dat")))
  expect_same(fit, fit64, case[["label"]])
}

iv = dbivreg(y ~ x1 | d ~ z, conn = con, table = "dat", strategy = "moments", vcov = "hc1")
iv64 = dbivreg(y ~ x1 | d ~ z, conn = con64, table = "dat", strategy = "moments", vcov = "hc1")
expect_same(iv, iv64, "iv moments")

# Sanity check on what broke before: a t of ~50 has p ~ 0, not 1
fit64 = dbreg(y ~ x1 | fe1 + fe2 + fe3, conn = con64, table = "dat", strategy = "demean")
expect_true(fit64[["coeftable"]]["x1", 4] < 1e-10, info = "p-value with integer64 counts")

# Adjacent BIGINT identifiers that round to the same double.
DBI::dbExecute(con64, "CREATE VIEW big_ids AS
  SELECT y, CAST(d1 AS BIGINT) AS x,
         9007199254740992::BIGINT + fe1 % 2 AS id FROM dat")
DBI::dbExecute(con64, "CREATE VIEW text_ids AS
  SELECT y, x, CAST(id AS VARCHAR) AS id FROM big_ids")

fe_fit = function(tbl) dbreg(y ~ x | id, conn = con64, table = tbl, strategy = "compress")
fe_big = fe_fit("big_ids")
expect_equal(levels(fe_big[["data"]][["id"]]), c("9007199254740992", "9007199254740993"))
expect_equal(fe_big[["coeftable"]], fe_fit("text_ids")[["coeftable"]], tolerance = 1e-10)

cluster_fit = function(tbl) dbreg(y ~ x, conn = con64, table = tbl, strategy = "compress",
                                  vcov = ~id, drop_missings = FALSE)
v_big = vcov(cluster_fit("big_ids"))
expect_equal(attr(v_big, "n_clusters"), 2L)
expect_true(all(is.finite(v_big)))
expect_equal(v_big, vcov(cluster_fit("text_ids")), tolerance = 1e-10)

# BIGINT regression inputs for prediction and both stages of compressed IV.
for (connection in list(con, con64)) {
  DBI::dbExecute(connection, "CREATE VIEW big_regressors AS
    SELECT y, CAST(d1 AS BIGINT) AS x, CAST(ROUND(d) AS BIGINT) AS d,
           CAST(ROUND(z) AS BIGINT) AS z, cl FROM dat")
}
fit_predict = function(connection) {
  dbreg(y ~ x + d, conn = connection, table = "big_regressors", strategy = "compress")
}
fit = fit_predict(con)
fit64 = fit_predict(con64)
expect_identical(fit64[["data"]][["x"]], as.numeric(fit64[["data"]][["x"]]))
# SQL can return cells in different orders on the two connections.
ordered_predictions = function(model) {
  cells = model[["data"]]
  predict(model)[order(cells[["dbreg_cell"]])]
}
expect_equal(ordered_predictions(fit64), ordered_predictions(fit), tolerance = 1e-10)
new_x = "SELECT x, d FROM big_regressors ORDER BY x, d LIMIT 100"
expect_equal(predict(fit64, newdata = DBI::dbGetQuery(con64, new_x)),
             predict(fit, newdata = DBI::dbGetQuery(con, new_x)), tolerance = 1e-10)

# Compare the fitted i() coefficients with the same IDs stored as text.
for (strategy in c("moments", "compress")) {
  fit_i = function(tbl) dbreg(y ~ x + i(id), conn = con64, table = tbl, strategy = strategy)
  big = coef(fit_i("big_ids"))
  expect_true("id::9007199254740993" %in% names(big))
  expect_equal(big, coef(fit_i("text_ids")), tolerance = 1e-10)
  if (strategy == "compress") {
    expect_equal(ordered_predictions(fit_i("big_ids")), ordered_predictions(fit_i("text_ids")),
                 tolerance = 1e-10)
  }
}

DBI::dbExecute(con64, "CREATE VIEW signed_ids AS
  SELECT y, x, CAST(x % 3 - 2 AS BIGINT) AS id FROM big_ids")
expect_equal(levels(fe_fit("signed_ids")[["data"]][["id"]]), c("-2", "-1", "0"))

iv_args = list(iid = list(vcov = "iid"), hc1 = list(vcov = "hc1"),
               cluster_sql = list(vcov = ~cl), cluster_r = list(vcov = ~cl, drop_missings = FALSE))
for (label in names(iv_args)) {
  iv_fit = function(connection) {
    do.call(dbivreg, c(list(y ~ x | d ~ z, conn = connection, table = "big_regressors",
                           strategy = "compress"), iv_args[[label]]))
  }
  iv = iv_fit(con)
  iv64 = iv_fit(con64)
  expect_same(iv, iv64, paste("compressed IV", label))
  expect_equal(iv64[["diagnostics"]][["first_stage_wald"]], iv[["diagnostics"]][["first_stage_wald"]],
               tolerance = 1e-10, info = paste("first stage", label))
}

DBI::dbDisconnect(con)
DBI::dbDisconnect(con64)
