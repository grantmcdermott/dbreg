library(fixest)
library(dbreg)

# Moments by factor cells: with factor regressors (or i() terms), the moments
# strategy aggregates by factor cells instead of expanding dummies row by row.
# Compare to fixest and to the row-wise path (dbreg.factor_moments_max = 0).

tol = 1e-8

set.seed(42)
n = 1000
d = data.frame(
  x1 = rnorm(n),
  x2 = rpois(n, 3),
  g = sample(letters[1:5], n, replace = TRUE),
  h = sample(c("u", "v", "w"), n, replace = TRUE),
  p = sample(1:4, n, replace = TRUE),
  tr = sample(c(TRUE, FALSE), n, replace = TRUE),
  w = runif(n),
  cl = sample(1:30, n, replace = TRUE)
)
d$y = d$x1 + 0.3 * d$x2 + (d$g == "b") + d$p * d$tr + rnorm(n)

op = options(dbreg.factor_moments_max = NULL)

# The cells path is used with factors, unless turned off
by_cells = function(...) grepl("GROUP BY", dbreg(..., data = d, strategy = "moments", sql_only = TRUE))
expect_true(by_cells(y ~ x1 + g))
expect_true(by_cells(y ~ x2 + i(p, x1)))
expect_false(by_cells(y ~ x1 + x2))
expect_false(by_cells(y ~ i(p) + p + x1)) # (p is both a factor and numeric)
options(dbreg.factor_moments_max = 0)
expect_false(by_cells(y ~ x1 + g))
options(dbreg.factor_moments_max = NULL)

#
## Against fixest ----

for (fml in list(y ~ x1 + g, y ~ x1 * g + h, y ~ x2 + i(p, x1), y ~ x1 + i(p, tr, ref = 1))) {
  for (v in c("iid", "hc1")) {
    m = dbreg(fml, data = d, strategy = "moments", vcov = v)
    fx = feols(fml, data = d, vcov = v)
    expect_equal(unname(coef(m)), unname(coef(fx)), tolerance = tol, info = paste(deparse(fml), v, "coef"))
    expect_equal(unname(sqrt(diag(vcov(m)))), unname(sqrt(diag(vcov(fx)))), tolerance = tol, info = paste(deparse(fml), v, "se"))
  }
}

# weighted
m = dbreg(y ~ x1 * g, data = d, strategy = "moments", weights = "w", vcov = "hc1")
fx = feols(y ~ x1 * g, data = d, weights = ~w, vcov = "hc1")
expect_equal(unname(coef(m)), unname(coef(fx)), tolerance = tol)
expect_equal(unname(sqrt(diag(vcov(m)))), unname(sqrt(diag(vcov(fx)))), tolerance = tol)

#
## Against the row-wise path ----

fmls = list(y ~ x1 + g:h, y ~ g + h, y ~ 0 + g + x1, y ~ x1 + x1:x2 + g, y ~ i(p) + p + x1)
for (fml in fmls) {
  for (v in list("iid", "hc1", ~cl)) {
    for (wt in list(NULL, "w")) {
      options(dbreg.factor_moments_max = NULL)
      a = dbreg(fml, data = d, strategy = "moments", vcov = v, weights = wt)
      options(dbreg.factor_moments_max = 0)
      b = dbreg(fml, data = d, strategy = "moments", vcov = v, weights = wt)
      info = paste(deparse(fml), deparse(v), !is.null(wt))
      expect_equal(coef(a), coef(b), tolerance = tol, info = info)
      expect_equal(vcov(a), vcov(b), tolerance = tol, info = info)
    }
  }
}

# Missing values in a factor, a regressor and the outcome
dm = d
dm$x1[1:20] = NA
dm$g[21:40] = NA
dm$y[41:50] = NA
for (drop in c(TRUE, FALSE)) {
  options(dbreg.factor_moments_max = NULL)
  a = dbreg(y ~ x1 + g, data = dm, strategy = "moments", vcov = "hc1", drop_missings = drop)
  options(dbreg.factor_moments_max = 0)
  b = dbreg(y ~ x1 + g, data = dm, strategy = "moments", vcov = "hc1", drop_missings = drop)
  expect_equal(coef(a), coef(b), tolerance = tol, info = paste("missings", drop))
  expect_equal(vcov(a), vcov(b), tolerance = tol, info = paste("missings", drop))
}

options(op)
