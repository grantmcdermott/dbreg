library(dbreg)

# In-memory data frame inputs

set.seed(42)
n = 1000
d = data.frame(
  y = rnorm(n),
  x_cont = rnorm(n),                          # continuous
  x_disc = as.numeric(sample(1:5, n, TRUE)),  # few distinct doubles
  x.dot = rnorm(n),                           # name needing quotes
  g = sample(letters[1:4], n, TRUE)
)
d$y = d$y + 0.5 * d$x_cont + 0.3 * d$x_disc

# Auto strategy without FE: the continuity check alone decides between moments
# and compress (compress_ratio = 1 never fails the compression test).
# For n >= 250 the threshold is > 50 distinct values.
auto = function(fml, data, ...) dbreg(fml, data = data, compress_ratio = 1, ...)$strategy
d$x50 = as.numeric(rep_len(1:50, n))
d$x51 = as.numeric(rep_len(1:51, n))
expect_equal(auto(y ~ x50, d), "compress", info = "auto: 50 distinct values is not continuous")
expect_equal(auto(y ~ x51, d), "moments", info = "auto: 51 distinct values is continuous")
expect_equal(auto(y ~ x.dot, d), "moments", info = "auto: dotted continuous name")
expect_equal(auto(y ~ x_disc + x_cont, d), "moments", info = "auto: any continuous regressor")

# Small n: the threshold is 0.2 * n (8 rows -> more than 1.6 distinct values)
small = data.frame(y = rnorm(8), x1 = rep(1, 8), x2 = rep(1:2, 4) + 0)
expect_equal(auto(y ~ x1, small), "compress", info = "auto: small n, one value")
expect_equal(auto(y ~ x2, small), "moments", info = "auto: small n, two values")

# With `table`, an ignored `data` argument must not drive the check
con = DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "d50", d[c("y", "x50")])
decoy = data.frame(y = 1, x50 = 1.5)
expect_equal(
  dbreg(y ~ x50, conn = con, table = "d50", data = decoy, compress_ratio = 1)$strategy,
  "compress",
  info = "auto: check skipped for table input"
)
DBI::dbDisconnect(con)

# tibble and data.table inputs give the same fit as a data.frame
fit_df = dbreg(y ~ x_cont + x_disc | g, data = d, vcov = "hc1")
if (requireNamespace("tibble", quietly = TRUE)) {
  fit_tb = dbreg(y ~ x_cont + x_disc | g, data = tibble::as_tibble(d), vcov = "hc1")
  expect_equal(coef(fit_tb), coef(fit_df), info = "tibble input matches data.frame")
  expect_equal(vcov(fit_tb), vcov(fit_df), info = "tibble vcov matches data.frame")
}

if (requireNamespace("data.table", quietly = TRUE)) {
  dt = data.table::as.data.table(d)
  ref = data.table::copy(dt)
  fit_dt = dbreg(y ~ x_cont + x_disc | g, data = dt, vcov = "hc1")
  expect_equal(coef(fit_dt), coef(fit_df), info = "data.table input matches data.frame")
  expect_equal(vcov(fit_dt), vcov(fit_df), info = "data.table vcov matches data.frame")
  # The user's data.table is never modified
  dbivreg(y ~ 1 | x_cont ~ x.dot, data = dt)
  dbreg(y ~ x_disc, data = dt, weights = "x_disc")
  expect_identical(dt, ref, info = "data.table input left unmodified")
  expect_true(data.table::is.data.table(dt), info = "data.table input keeps its class")
}
