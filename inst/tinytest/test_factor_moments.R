if (!requireNamespace("fixest", quietly = TRUE)) exit_file("fixest not installed")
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
  for (v in list("iid", "hc1", ~cl)) {
    m = dbreg(fml, data = d, strategy = "moments", vcov = v)
    fx = feols(fml, data = d, vcov = v)
    info = paste(deparse(fml), deparse(v))
    expect_equal(unname(coef(m)), unname(coef(fx)), tolerance = tol, info = paste(info, "coef"))
    expect_equal(unname(sqrt(diag(vcov(m)))), unname(sqrt(diag(vcov(fx)))), tolerance = tol, info = paste(info, "se"))
  }
}

# weighted
for (v in list("hc1", ~cl)) {
  m = dbreg(y ~ x1 * g, data = d, strategy = "moments", weights = "w", vcov = v)
  fx = feols(y ~ x1 * g, data = d, weights = ~w, vcov = v)
  expect_equal(unname(coef(m)), unname(coef(fx)), tolerance = tol)
  expect_equal(unname(sqrt(diag(vcov(m)))), unname(sqrt(diag(vcov(fx)))), tolerance = tol, info = paste("weighted", deparse(v)))
}

# Clustered by cells: a cluster that is also a factor of the design, and one
# that is a numeric regressor (the row-wise score pass is used then)
for (cv in list(~g, ~x2)) {
  m = dbreg(y ~ x2 + g + h, data = d, strategy = "moments", vcov = cv)
  fx = feols(y ~ x2 + g + h, data = d, vcov = cv)
  expect_equal(unname(sqrt(diag(vcov(m)))), unname(sqrt(diag(vcov(fx)))), tolerance = tol, info = paste("cluster", deparse(cv)))
}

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

# The cap counts every column of the table of cells: y ~ x1 + g has 6
# possible cells (5 levels or missing) of 14 values (7 columns, a count and 6
# sums), 84 in all; counting the columns alone (5 x 7 = 35) would pass 50
options(dbreg.factor_moments_max = 50)
expect_false(by_cells(y ~ x1 + g), info = "cap counts the count and sums columns")
options(dbreg.factor_moments_max = 100)
expect_true(by_cells(y ~ x1 + g))
# 0 turns the cells off, even with a factor that has no level
options(dbreg.factor_moments_max = 0)
dn = transform(d, h = NA_character_)
expect_false(grepl("GROUP BY", dbreg(y ~ x1 + h, data = dn, strategy = "moments", sql_only = TRUE, drop_missings = FALSE)), info = "0 turns cells off")
options(dbreg.factor_moments_max = NULL)

# With drop_missings = FALSE, the rows are expanded row by row: missing
# values make a cell's sums differ from the row-wise ones (two i() terms
# whose inputs are never observed together have a zero cross-product, from
# the dummies' zeros, but no cell has an observed product)
dn = transform(d, xa = ifelse(seq_len(n) %% 2 == 0, x1, NA), xb = ifelse(seq_len(n) %% 2 == 1, x2, NA))
expect_false(grepl("GROUP BY", dbreg(y ~ i(p, xa) + i(p, xb), data = dn, strategy = "moments", sql_only = TRUE, drop_missings = FALSE)), info = "drop_missings = FALSE: row by row")
dn = transform(d, y = NA_real_)
expect_true(all(is.na(coef(dbreg(y ~ x1 + g, data = dn, strategy = "moments", drop_missings = FALSE)))), info = "all-missing outcome")

# strategy = "auto": compress_nmax, a limit on the rows fetched, is checked
# with an exact count near it (the DuckDB estimate is approximate)
set.seed(9)
dk = expand.grid(g1 = letters[1:10], g2 = sprintf("L%03d", 1:100), stringsAsFactors = FALSE) # 1000 cells
dk = dk[rep(seq_len(nrow(dk)), 20), ]
dk$y = rnorm(nrow(dk))
expect_equal(dbreg(y ~ g1 + g2, data = dk, compress_ratio = 1, compress_nmax = 1000)[["strategy"]], "compress", info = "compress_nmax met exactly")
expect_equal(dbreg(y ~ g1 + g2, data = dk, compress_ratio = 1, compress_nmax = 999)[["strategy"]], "moments", info = "compress_nmax exceeded by one cell")

# Clustered by cells with variables far from zero (centered, #97): the slopes'
# standard errors don't depend on the shifts. (x2, not x1: an interaction
# with a variable far from zero, e.g. (1e6 + x1):g, is near-collinear with g's
# dummies and dropped, as the centering shifts plain numeric columns only)
do = transform(d, y = y + 1e8, x2 = x2 + 1e6)
for (wt in list(NULL, "w")) {
  a = dbreg(y ~ x1 * g + x2, data = do, strategy = "moments", vcov = ~cl, weights = wt)
  b = dbreg(y ~ x1 * g + x2, data = d, strategy = "moments", vcov = ~cl, weights = wt)
  expect_equal(sqrt(diag(vcov(a)))[-1], sqrt(diag(vcov(b)))[-1], tolerance = 1e-7, info = paste("cluster, far from zero", !is.null(wt)))
}

options(op)
