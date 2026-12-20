library(dbreg)
library(fixest)

# Load test data
data("trade", package = "fixest")

# Fit models
mod_db = dbreg(
  Euros ~ dist_km | Destination + Origin,
  data = trade,
  vcov = 'hc1'
)

mod_fe = feols(
  Euros ~ dist_km | Destination + Origin,
  data = trade,
  vcov = 'hc1'
)

# nobs counts the retained rows even when the fit uses aggregated moments.
local({
  con = DBI::dbConnect(duckdb::duckdb(config = list(threads = "1")))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set.seed(1522)
  n = 1200L
  d = data.frame(g = rep(1:30, each = 40), x = rnorm(n))
  d$y = rbinom(n, 1, plogis(-1 + 0.2 * d$x))
  d$x[50] = NA_real_
  # Missing values and zero weights are excluded. Positive weights can
  # change the coefficient estimates while each row still counts once.
  d$w = rep(c(.5, 1, 2), length.out = n)
  d$w[51:52] = c(NA_real_, 0)
  for (strategy in c("moments", "compress", "demean", "mundlak")) {
    fml = if (strategy %in% c("demean", "mundlak")) y ~ x | g else y ~ x
    weighted = dbreg(fml, conn = con, data = d, weights = ~w, strategy = strategy)
    expect_identical(nobs(weighted), as.numeric(n - 3L))
    expect_equal(nobs(weighted), glance(weighted)$nobs)
  }
})

# Test vcov method
vcov_db = vcov(mod_db)
vcov_fe = vcov(mod_fe)
expect_equal(vcov_db["dist_km", "dist_km"], vcov_fe["dist_km", "dist_km"], tolerance = 1e-6)

# Test confint method
ci_db = confint(mod_db)
ci_fe = confint(mod_fe, "dist_km")
expect_equal(ci_db["dist_km", 1], ci_fe[, 1], tolerance = 1e-4)
expect_equal(ci_db["dist_km", 2], ci_fe[, 2], tolerance = 1e-4)

# Test confint with different level
ci90_db = confint(mod_db, level = 0.90)
ci90_fe = confint(mod_fe, "dist_km", level = 0.90)
expect_equal(ci90_db["dist_km", 1], ci90_fe[, 1], tolerance = 1e-4)
expect_equal(ci90_db["dist_km", 2], ci90_fe[, 2], tolerance = 1e-4)

# Test gof function
gof_vals = gof(mod_db)
fe_stats = fitstat(mod_fe, ~ r2 + ar2 + rmse, simplify = TRUE, verbose = FALSE)
expect_equal(as.numeric(gof_vals["r2"]), as.numeric(fe_stats$r2), tolerance = 1e-6)
expect_equal(as.numeric(gof_vals["adj_r2"]), as.numeric(fe_stats$ar2), tolerance = 1e-6)
expect_equal(as.numeric(gof_vals["rmse"]), as.numeric(fe_stats$rmse), tolerance = 1e-6)

# Test fe argument
mod_nofe = dbreg(
  Temp ~ Wind | Month,
  data = airquality
)

ci_nofe = confint(mod_nofe, fe = FALSE)
expect_equal(nrow(ci_nofe), 1)
expect_equal(rownames(ci_nofe), "Wind")

ci_fe = confint(mod_nofe, fe = TRUE)
expect_true(nrow(ci_fe) > 1)
expect_true("Wind" %in% rownames(ci_fe))

# Demeaning sees only the demeaned outcome: within R2 (fixest's wr2, war2)
trade$yr = log(trade$Year)
f = Euros ~ dist_km + yr | Destination + Origin
fe_stats = fitstat(feols(f, trade, fixef.rm = "none"), ~ wr2 + war2 + r2 + ar2, simplify = TRUE, verbose = FALSE)
g = gof(dbreg(f, data = trade, strategy = "demean"))
expect_equal(as.numeric(g[c("within_r2", "adj_within_r2")]), as.numeric(c(fe_stats$wr2, fe_stats$war2)), tolerance = 1e-6)
expect_true(is.na(glance(dbreg(f, data = trade, strategy = "demean"))[["r.squared"]]))
g = gof(dbreg(f, data = trade, strategy = "compress"))
expect_equal(as.numeric(g[c("r2", "adj_r2")]), as.numeric(c(fe_stats$r2, fe_stats$ar2)), tolerance = 1e-6)
