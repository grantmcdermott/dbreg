if (!requireNamespace("fixest", quietly = TRUE)) exit_file("fixest not installed")
library(fixest)
library(dbreg)

# Degrees of freedom against fixest's defaults: clustered tests and intervals
# on G - 1, and the FE parameter count of every strategy

set.seed(1)
n = 120
d = data.frame(x = rnorm(n), z = rnorm(n), g = rep(1:12, each = 10), cl = rep(1:4, 30))
d$st = ceiling(d$g / 3) # g is nested in st
d$endog = 0.7 * d$z + rnorm(n)
d$y = 0.3 * d$x + 0.5 * d$endog + d$g / 5 + rnorm(n)
d$cnt = rpois(n, exp(0.2 * d$x))
tol = 1e-8

check = function(db, fx, info) {
  ct = coeftable(fx)
  rownames(ct) = sub("^fit_", "", rownames(ct))
  ci = as.matrix(confint(fx))
  nm = rownames(confint(db))
  expect_equal(as.numeric(db$coeftable[nm, "p.value"]), as.numeric(ct[nm, 4]), tolerance = tol, info = info)
  expect_equal(as.numeric(confint(db)), as.numeric(ci[match(nm, sub("^fit_", "", rownames(ci))), ]), tolerance = tol, info = info)
}

# Clustered: t tests on G - 1 (the smallest G of multiway clusters)
for (s in c("moments", "compress")) for (v in list(~cl, ~cl + g)) {
  suppressWarnings(check(dbreg(y ~ x + z, data = d, strategy = s, vcov = v), feols(y ~ x + z, d, vcov = v), paste(s, deparse(v))))
}
for (s in c("demean", "compress")) {
  check(dbreg(y ~ x + z | g, data = d, strategy = s, vcov = ~cl), feols(y ~ x + z | g, d, vcov = ~cl), s)
  # ssc = "nested" (the default), as fixest's K.fixef = "nonnested": an FE
  # nested in a cluster (checked), an FE that is a cluster (not checked), and
  # FE not checked because every cluster is an FE (st nests g, but fixest
  # doesn't look)
  for (cs in list(list(y ~ x | g, ~st), list(y ~ x | g, ~st^cl), list(y ~ x | g + cl, ~st + cl),
    list(y ~ x | g + cl, ~g), list(y ~ x | g + st, ~st))) {
    check(dbreg(cs[[1]], data = d, strategy = s, vcov = cs[[2]]), feols(cs[[1]], d, vcov = cs[[2]]),
      paste(s, deparse(cs[[1]]), deparse(cs[[2]])))
  }
}
check(dbreg(y ~ x + z, data = d, vcov = "iid"), feols(y ~ x + z, d), "iid")
check(dbreg(y ~ x + z | g, data = d, vcov = "hc1"), feols(y ~ x + z | g, d, vcov = "hetero"), "hc1")
# GLMs: z tests with a fixed dispersion, G - 1 otherwise
check(dbreg(cnt ~ x | g, data = d, family = "poisson", vcov = ~st, ssc = "nested"), fepois(cnt ~ x | g, d, vcov = ~st), "poisson")
check(dbreg(cnt ~ x, data = d, family = "quasipoisson", vcov = ~st), feglm(cnt ~ x, d, family = quasipoisson, vcov = ~st), "quasipoisson")
# IV, and the first-stage Wald test, whose df2 is N - K of its vcov
iv = dbivreg(y ~ x | g | endog ~ z, data = d, vcov = ~st, ssc = "nested")
fx = feols(y ~ x | g | endog ~ z, d, vcov = ~st)
check(iv, fx, "iv")
wald = fitstat(fx, "ivwald1")[[1]]
expect_equal(iv$diagnostics$first_stage_wald$endog[c("stat", "p", "df2")], wald[c("stat", "p", "df2")], tolerance = tol)

# predict(): the critical value on the test df, the noise on the residual df
db = dbreg(y ~ x + z, data = d, vcov = ~st)
fx = feols(y ~ x + z, d, vcov = ~st)
for (i in c("confidence", "prediction")) {
  expect_equal(predict(db, d, interval = i)$lwr, predict(fx, d, interval = i)$ci_low, tolerance = tol, info = i)
}

# Compress counts FE parameters as demean and fixest do (K.exact = FALSE),
# with FE that are nested, or dummies dropped as collinear
d2 = d[!(d$g <= 6 & d$cl == 1), ]
d2$g2 = ifelse(d2$g <= 6, d2$cl, d2$cl + 10) # disconnected from g
d2$xg = d2$g %% 5 # absorbed by g: dropped, not a g dummy
for (fml in list(y ~ x | g + st, y ~ x | g + g2, y ~ x + xg | g)) for (v in list("iid", ~cl)) {
  fx = feols(fml, d2, vcov = v, ssc = ssc(K.fixef = "full"), fixef.rm = "none") # (K as counted for df_residual)
  for (s in c("compress", "demean")) {
    db = suppressMessages(dbreg(fml, data = d2, strategy = s, vcov = v, ssc = "full"))
    info = paste(deparse(fml), deparse(v), s)
    expect_equal(db$df_residual, degrees_freedom(fx, "resid"), info = info)
    expect_equal(db$coeftable["x", "std.error"], as.numeric(se(fx)), tolerance = tol, info = info)
  }
}
