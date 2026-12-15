if (!requireNamespace("fixest", quietly = TRUE)) exit_file("fixest not installed")
library(fixest)
library(dbreg)

# Collinear regressors: of collinear columns, the later ones are dropped, as in
# lm(); regressors absorbed by the fixed effects are dropped, as in fixest.

set.seed(7)
n = 3000
d = data.frame(
  f1 = sample(1:150, n, replace = TRUE),
  f2 = sample(1:30, n, replace = TRUE),
  x1 = rnorm(n),
  year = sample(1990:2010, n, replace = TRUE)
)
d$y = d$x1 + rnorm(n)

#
## Collinearity among the regressors ----

d$year2 = 2 * d$year + 3
m = dbreg(y ~ x1 + year + year2, data = d, strategy = "moments")
expect_equal(names(coef(m)), c("(Intercept)", "x1", "year"), info = "the later of exactly collinear regressors is dropped")
expect_equal(m[["collin.var"]], "year2", info = "moments strategy reports the dropped regressor")
expect_equal(coef(m), coef(lm(y ~ x1 + year, d)), tolerance = 1e-8, info = "coefficients without the dropped regressor")

# Two distinct rare dummies next to a regressor on a much larger scale: kept,
# as by lm() (collinearity is judged relative to each regressor's own scale)
d$inc = exp(rnorm(n, 11, 1))
d$rare = as.numeric(seq_len(n) <= 10)
d$rare2 = d$rare + 1e-3 * (seq_len(n) == 11)
m = dbreg(y ~ inc + rare + rare2, data = d, strategy = "moments")
expect_equal(names(coef(m)), c("(Intercept)", "inc", "rare", "rare2"), info = "distinct regressors on different scales are kept")
expect_equal(coef(m), coef(lm(y ~ inc + rare + rare2, d)), tolerance = 1e-6)

# independent_columns() directly: zero columns, duplicates, order
A = crossprod(cbind(a = d$x1, z = 0, b = d$year, a2 = d$x1, c = d$inc))
ind = dbreg:::independent_columns(A)
expect_equal(ind[["keep"]], c(1L, 3L, 5L), info = "zero and duplicated columns dropped")
expect_equal(dbreg:::independent_columns(A, block = 2L)[["keep"]], c(1L, 3L, 5L), info = "same across blocks")
expect_equal(crossprod(ind[["chol"]]), unname(A[ind[["keep"]], ind[["keep"]]]), info = "Cholesky factor of the kept columns")

#
## Regressors absorbed by the fixed effects ----

# Demeaned to rounding noise rather than exact zeros: dropped, as by fixest
a = rnorm(150)
b = rnorm(30)
d$xa = a[d$f1] + b[d$f2] # absorbed by f1 + f2
d$xc = 0.1 * (d$f1 %% 7) + 0.3 # constant within f1, non-integer
for (fml in list(y ~ x1 + xa | f1 + f2, y ~ x1 + xc | f1, y ~ x1 + xc | f1 + f2)) {
  m = dbreg(fml, data = d, strategy = "demean")
  fx = suppressMessages(feols(fml, d, fixef.rm = "none"))
  expect_equal(m[["collin.var"]], fx[["collin.var"]], info = paste(deparse(fml), "collin.var"))
  expect_equal(coef(m), coef(fx), tolerance = 1e-7, info = paste(deparse(fml), "coef"))
}

# weighted
d$w = runif(n)
m = dbreg(y ~ x1 + xc | f1, data = d, strategy = "demean", weights = "w")
fx = suppressMessages(feols(y ~ x1 + xc | f1, d, weights = ~w, fixef.rm = "none"))
expect_equal(m[["collin.var"]], "xc", info = "absorbed regressor dropped with weights")
expect_equal(coef(m), coef(fx), tolerance = 1e-7)

# dbivreg(): absorbed exogenous regressors and instruments are dropped, as by
# fixest (exactly absorbed ones used to make the instrument matrix singular)
d$z = rnorm(n)
d$dd = d$z + rnorm(n)
d$yiv = d$x1 + d$dd + rnorm(n)
d$xk = d$f1 %% 5 # integer, constant within f1: demeaned to exact zeros
d$zc = 0.1 * (d$f1 %% 3) + 0.7
for (fml in list(yiv ~ x1 + xk | f1 | dd ~ z, yiv ~ x1 + xc | f1 + f2 | dd ~ z, yiv ~ x1 | f1 | dd ~ z + zc)) {
  m = dbivreg(fml, data = d)
  fx = suppressMessages(feols(fml, d, fixef.rm = "none"))
  info = paste(deparse(fml), collapse = "")
  expect_equal(m[["collin.var"]], fx[["collin.var"]], info = paste(info, "collin.var"))
  expect_equal(unname(coef(m)[c("x1", "dd")]), unname(coef(fx)[c("x1", "fit_dd")]), tolerance = 1e-7, info = paste(info, "coef"))
  expect_equal(unname(sqrt(diag(vcov(m)))[1:2]), unname(sqrt(diag(vcov(fx)))[c(2, 1)]), tolerance = 1e-6, info = paste(info, "se"))
}

# Kept: a regressor whose within variation is small next to its between
# variation (here a large group-specific offset), as by fixest
gsign = ifelse(d$f1 %% 2 == 0, -1, 1)
within = ifelse(ave(seq_len(n), d$f1, FUN = seq_along) %% 2 == 0, -1, 1)
d$y2 = d$y + 0.5 * within
for (off in c(1e3, 1e6, 1e8)) {
  d$xo = off * gsign + within
  m = dbreg(y2 ~ x1 + xo | f1, data = d, strategy = "demean")
  fx = feols(y2 ~ x1 + xo | f1, d, fixef.rm = "none")
  expect_equal(coef(m), coef(fx), tolerance = 1e-7, info = paste("large group offset kept:", off))
}

# Dropped: a constant regressor (rounding noise once demeaned), and an
# absorbed one under a loose AP tolerance
d$const = 0.1
expect_equal(dbreg(y ~ x1 + const | f1, data = d, strategy = "demean")[["collin.var"]], "const", info = "constant regressor absorbed")
op = options(dbreg.ap_tol = 1e-7)
expect_equal(dbreg(y ~ x1 + xa | f1 + f2, data = d, strategy = "demean")[["collin.var"]], "xa", info = "absorbed under a loose AP tolerance")
options(op)

# Every regressor absorbed: a clear error
expect_error(dbreg(y ~ xc | f1, data = d, strategy = "demean"), "All regressors are absorbed", info = "all regressors absorbed")

# dbivreg(): no endogenous regressor left, or too few instruments: clear errors
d$dc = 0.2 * (d$f1 %% 4) # endogenous regressor absorbed by f1
expect_error(dbivreg(yiv ~ x1 | f1 | dc ~ z, data = d), "All endogenous regressors are absorbed", info = "IV: endogenous absorbed")
expect_error(dbivreg(yiv ~ x1 | f1 | dd ~ zc, data = d), "Fewer excluded instruments", info = "IV: only instrument absorbed")

# independent_columns(): no columns, and huge entries in a block that is
# factored column by column (a dropped column forces it)
expect_equal(dbreg:::independent_columns(matrix(0, 0, 0))[["keep"]], integer(0), info = "no columns")
A = crossprod(cbind(a = d$x1, b = d$year, a2 = d$x1, c = d$x1 + d$year))
expect_equal(dbreg:::independent_columns(A * 1e200)[["keep"]], dbreg:::independent_columns(A)[["keep"]], info = "scale-invariant, no overflow")
