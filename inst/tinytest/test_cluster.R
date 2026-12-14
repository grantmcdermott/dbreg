library(fixest)
library(dbreg)

# Multiway (~a + b) and interacted (~a^b) clustering, against fixest. As in
# test_trade.R, ssc(K.fixef = "full") matches dbreg's default ssc = "full".

data("trade", package = "fixest")
trade$ld = log(trade$dist_km)
trade$ly = log(trade$Euros)
trade$yr = as.character(trade$Year)

tol = 1e-6
ses = function(x) setNames(x$coeftable[, "std.error"], rownames(x$coeftable))
fse = function(x) {s = se(x); setNames(as.numeric(s), names(s))}
check = function(fml, vcov, strategy = "auto", weights = NULL) {
  db = dbreg(fml, data = trade, vcov = vcov, strategy = strategy, weights = weights)
  fx = feols(fml, data = trade, vcov = vcov, ssc = ssc(K.fixef = "full"), fixef.rm = "none",
    weights = if (!is.null(weights)) reformulate(weights))
  expect_equal(ses(db)[names(fse(fx))], fse(fx), tolerance = tol, info = paste(deparse(fml), deparse(vcov), strategy))
}

twoway = ~Origin + Destination
for (v in list(twoway, ~Origin^Destination, ~Origin^Product + Destination, ~Origin + Destination + Product)) {
  check(ly ~ ld | Year, v, "compress")
  check(ly ~ ld | Origin + Year, v, "demean")
  check(ly ~ ld + Year, v, "moments")
}
# Factor regressors: the factor-cell meat (moments) and compressed cells
# without FE (fixest warns that its VCOV was fixed, as dbreg does)
trade$prod = sprintf("p%02d", trade$Product)
suppressWarnings({
  check(ly ~ ld + yr, twoway, "moments")
  # (wide: the meats are formed in R from each set's cluster rows)
  check(ly ~ ld + prod, ~Origin^Year + Destination, "moments")
  check(ly ~ ld + prod, twoway, "demean")
  check(ly ~ yr, twoway, "compress")
})
check(ly ~ ld | Year, twoway, "demean", weights = "ld")

# Mundlak: OLS on the regressors and their group means
trade$ld_bar = ave(trade$ld, trade$Origin)
db = dbreg(ly ~ ld | Origin, data = trade, vcov = twoway, strategy = "mundlak")
fx = feols(ly ~ ld + ld_bar, data = trade, vcov = twoway)
expect_equal(unname(ses(db)), unname(fse(fx)), tolerance = tol)

# ssc = "nested": the Origin FE is nested in the Origin cluster
db = dbreg(ly ~ ld | Origin + Year, data = trade, vcov = twoway, ssc = "nested", strategy = "demean")
fx = feols(ly ~ ld | Origin + Year, data = trade, vcov = twoway, fixef.rm = "none")
expect_equal(ses(db)[["ld"]], fse(fx)[["ld"]], tolerance = tol)

# Poisson and IV
db = dbreg(Euros ~ ld | Year, data = trade, family = "poisson", vcov = twoway)
fx = fepois(Euros ~ ld | Year, data = trade, vcov = twoway, ssc = ssc(K.fixef = "full"))
expect_equal(ses(db)[["ld"]], fse(fx)[["ld"]], tolerance = tol)
db = dbivreg(ly ~ 1 | Year | ld ~ Euros, data = trade, vcov = twoway)
fx = feols(ly ~ 1 | Year | ld ~ Euros, data = trade, vcov = twoway, ssc = ssc(K.fixef = "full"))
expect_equal(ses(db)[["ld"]], fse(fx)[["fit_ld"]], tolerance = tol)

# Equivalent specifications, and the number of clusters per dimension
db = dbreg(ly ~ ld | Year, data = trade, vcov = twoway)
expect_equal(ses(dbreg(ly ~ ld | Year, data = trade, cluster = c("Origin", "Destination"))), ses(db))
expect_equal(attr(db$vcov, "n_clusters"), c(15, 15))
expect_equal(
  ses(dbreg(ly ~ ld | Year, data = trade, cluster = "Origin^Destination")),
  ses(dbreg(ly ~ ld | Year, data = trade, vcov = ~Origin^Destination))
)
expect_true(any(grepl("Two-way clustered (15, 15 clusters)", capture.output(print(db)), fixed = TRUE)))
