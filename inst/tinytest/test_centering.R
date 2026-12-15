# Variables far from zero (#97). Uncentered sums of squares cancel when a
# variable's variation is small next to its level, so the residual sum of
# squares was noise (zero or negative, with NaN standard errors) and offset
# regressors were dropped as collinear with the constant.

library(dbreg)
if (!requireNamespace("fixest", quietly = TRUE)) exit_file("fixest not installed")
library(fixest)

est = function(fit, col = "estimate") fit$coeftable[, col]
se_of = function(fit) est(fit, "std.error")
rss_of = function(fit) attr(fit$vcov, "rss")
rename_fixest_iv = function(x) {
  names(x) = sub("^fit_", "", names(x))
  x
}

## ---- The example of the issue ---------------------------------------------

i = 0:23
issue = data.frame(x = i %% 3, y = 1e8 + i %% 2, g = i %% 4)
# Exact values: RSS = 6 on 22 df, and x has mean 1 and sum of squares 16
# about it. lm() agrees to its own rounding (its RSS is 5.9999999).
issue_se = c("(Intercept)" = sqrt(6 / 22 * (1 / 24 + 1 / 16)), x = sqrt(6 / 22 / 16))
ref = lm(y ~ x, data = issue)
for (s in c("moments", "compress")) {
  fit = dbreg(y ~ x, data = issue, strategy = s)
  expect_equal(rss_of(fit), 6, tolerance = 1e-12, info = paste(s, "issue: RSS"))
  expect_equal(attr(fit$vcov, "tss"), 6, tolerance = 1e-12, info = paste(s, "issue: TSS"))
  expect_equal(se_of(fit), issue_se, tolerance = 1e-12, info = paste(s, "issue: standard errors (0.1305582)"))
  expect_equal(est(fit), c("(Intercept)" = 1e8 + 0.5, x = 0), tolerance = 1e-12, info = paste(s, "issue: coefficients"))
  expect_equal(rss_of(fit), deviance(ref), tolerance = 1e-6, info = paste(s, "issue: RSS matches lm"))
  expect_equal(se_of(fit), sqrt(diag(vcov(ref))), tolerance = 1e-6, info = paste(s, "issue: standard errors match lm"))
}
# (x has the same mean in every group, so its group mean is dropped)
fit = dbreg(y ~ x | g, data = issue, strategy = "mundlak")
expect_equal(rss_of(fit), 6, tolerance = 1e-12, info = "mundlak issue: RSS")
expect_equal(se_of(fit)[["x"]], issue_se[["x"]], tolerance = 1e-12, info = "mundlak issue: standard error")

## ---- Fixture ----------------------------------------------------------------

# y0 is the reference outcome and y = y0 + 1e8. Its values are multiples of
# 1/64, so the offset loses none of their digits and the two fits must agree
# to rounding. Regressors are discrete (for strategy = "compress").
set.seed(97)
n = 400
dat = data.frame(
  x1 = sample(0:4, n, replace = TRUE),
  x2 = sample(c(0.5, 1.5, 2.5), n, replace = TRUE),
  z1 = sample(0:3, n, replace = TRUE),
  z2 = sample(0:2, n, replace = TRUE),
  f = sample(1:8, n, replace = TRUE),
  w = sample(1:3, n, replace = TRUE)
)
u = sample(-2:2, n, replace = TRUE)
dat$d = dat$z1 + dat$z2 + u
dat$y0 = 2 + 0.5 * dat$x1 - 0.25 * dat$x2 + 0.5 * dat$d + u + round(rnorm(n) * 64) / 64
dat$y = dat$y0 + 1e8
# Offset regressors, a constant far from zero and a factor
dat$x1_off = dat$x1 + 1e6
dat$d_off = dat$d + 1e6
dat$z1_off = dat$z1 + 1e6
dat$k = 1e6
dat$b = paste0("b", dat$x1)

tol = 1e-8

# Estimates and standard errors of `fit` match those of `ref` (a fit of y0,
# or of the regressors without their offset), up to the shift `int` of the
# intercept
expect_shifted = function(fit, ref_coef, ref_se, label, int = 1e8, tol_int = tol) {
  slopes = setdiff(names(ref_coef), "(Intercept)")
  expect_equal(est(fit)[slopes], ref_coef[slopes], tolerance = tol, info = paste(label, "slopes"))
  expect_equal(se_of(fit)[slopes], ref_se[slopes], tolerance = tol, info = paste(label, "slope standard errors"))
  if (!is.null(int)) {
    expect_equal(est(fit)[["(Intercept)"]] - int, ref_coef[["(Intercept)"]], tolerance = tol_int, info = paste(label, "intercept"))
  }
}

## ---- Outcome far from zero: OLS -------------------------------------------

vcovs = list(iid = "iid", hc1 = "hc1", cluster = ~f)
for (s in c("moments", "compress")) {
  for (v in names(vcovs)) {
    ref = feols(y0 ~ x1 + x2, data = dat, vcov = vcovs[[v]])
    fit = dbreg(y ~ x1 + x2, data = dat, strategy = s, vcov = vcovs[[v]])
    expect_shifted(fit, coef(ref), se(ref), paste(s, v))
    expect_equal(se_of(fit)[["(Intercept)"]], se(ref)[["(Intercept)"]], tolerance = tol, info = paste(s, v, "intercept standard error"))
    expect_equal(rss_of(fit), sum(resid(ref)^2), tolerance = tol, info = paste(s, v, "RSS"))

    refw = feols(y0 ~ x1 + x2, data = dat, vcov = vcovs[[v]], weights = ~w)
    fitw = dbreg(y ~ x1 + x2, data = dat, strategy = s, vcov = vcovs[[v]], weights = "w")
    expect_shifted(fitw, coef(refw), se(refw), paste(s, v, "weighted"))
  }
}

# Against lm() on the offset outcome itself
ref = lm(y ~ x1 + x2, data = dat)
for (s in c("moments", "compress")) {
  fit = dbreg(y ~ x1 + x2, data = dat, strategy = s)
  expect_equal(est(fit), coef(ref), tolerance = tol, info = paste(s, "coefficients match lm"))
  expect_equal(se_of(fit), sqrt(diag(vcov(ref))), tolerance = 1e-6, info = paste(s, "standard errors match lm"))
  expect_equal(rss_of(fit), deviance(ref), tolerance = 1e-6, info = paste(s, "RSS matches lm"))
}

# Fixed effects as dummies (compress) and as group means (mundlak)
ref = feols(y0 ~ x1 + x2 | f, data = dat, vcov = "iid")
fit = dbreg(y ~ x1 + x2 | f, data = dat, strategy = "compress")
expect_shifted(fit, coef(ref), se(ref), "compress with FE", int = NULL)
dat$x1bar = ave(dat$x1, dat$f)
dat$x2bar = ave(dat$x2, dat$f)
ref = lm(y0 ~ x1 + x2 + x1bar + x2bar, data = dat)
fit = dbreg(y ~ x1 + x2 | f, data = dat, strategy = "mundlak")
expect_equal(unname(est(fit)[c("x1", "x2")]), unname(coef(ref)[c("x1", "x2")]), tolerance = tol, info = "mundlak slopes")
expect_equal(unname(se_of(fit)[c("x1", "x2")]), unname(sqrt(diag(vcov(ref)))[c("x1", "x2")]), tolerance = tol, info = "mundlak standard errors")
expect_equal(rss_of(fit), deviance(ref), tolerance = tol, info = "mundlak RSS")
expect_equal(est(fit)[["(Intercept)"]] - 1e8, coef(ref)[["(Intercept)"]], tolerance = tol, info = "mundlak intercept")

## ---- Factor regressors ----------------------------------------------------

# strategy = "moments" sums these by factor cells, and its second pass too
dat$x2_off = dat$x2 + 1e6
for (s in c("moments", "compress")) {
  for (v in names(vcovs)) {
    ref = feols(y0 ~ x2 + b, data = dat, vcov = vcovs[[v]])
    fit = dbreg(y ~ x2 + b, data = dat, strategy = s, vcov = vcovs[[v]])
    expect_shifted(fit, coef(ref), se(ref), paste(s, v, "factor"))
    expect_equal(rss_of(fit), sum(resid(ref)^2), tolerance = tol, info = paste(s, v, "factor: RSS"))

    # Factor by numeric interaction, with weights
    refw = feols(y0 ~ x2 * b, data = dat, vcov = vcovs[[v]], weights = ~w)
    fitw = dbreg(y ~ x2 * b, data = dat, strategy = s, vcov = vcovs[[v]], weights = "w")
    expect_shifted(fitw, coef(refw), se(refw), paste(s, v, "factor interaction, weighted"))

    # Offset outcome and numeric regressor
    fit = dbreg(y ~ x2_off + b, data = dat, strategy = s, vcov = vcovs[[v]])
    expect_equal(length(fit$collin.var), 0L, info = paste(s, v, "factor: offset regressor is kept"))
    expect_shifted(
      fit, setNames(coef(ref), sub("^x2$", "x2_off", names(coef(ref)))), setNames(se(ref), sub("^x2$", "x2_off", names(coef(ref)))),
      paste(s, v, "factor, offset regressor"), int = NULL
    )
  }
}

## ---- Outcome far from zero: IV --------------------------------------------

for (s in c("moments", "compress")) {
  for (v in names(vcovs)) {
    ref = feols(y0 ~ x1 | d ~ z1 + z2, data = dat, vcov = vcovs[[v]])
    fit = dbivreg(y ~ x1 | d ~ z1 + z2, data = dat, strategy = s, vcov = vcovs[[v]])
    expect_shifted(fit, rename_fixest_iv(coef(ref)), rename_fixest_iv(se(ref)), paste("IV", s, v))
    expect_equal(rss_of(fit), sum(resid(ref)^2), tolerance = tol, info = paste("IV", s, v, "RSS"))
    # Diagnostics don't depend on the offset
    fit0 = dbivreg(y0 ~ x1 | d ~ z1 + z2, data = dat, strategy = s, vcov = vcovs[[v]])
    expect_equal(fit$diagnostics$first_stage_f$d$stat, fit0$diagnostics$first_stage_f$d$stat, tolerance = tol, info = paste("IV", s, v, "first-stage F"))
    expect_equal(fit$diagnostics$first_stage_wald$d$stat, fit0$diagnostics$first_stage_wald$d$stat, tolerance = tol, info = paste("IV", s, v, "first-stage Wald"))
    expect_equal(fit$diagnostics$overid$stat, fit0$diagnostics$overid$stat, tolerance = 1e-6, info = paste("IV", s, v, "over-identification test"))
  }
}

## ---- Regressors far from zero ---------------------------------------------

# lm() keeps x1_off (slope as for x1); it used to be dropped as collinear
ref0 = lm(y0 ~ x1 + x2, data = dat)
ref = lm(y0 ~ x1_off + x2, data = dat)
ref0_coef = setNames(coef(ref0), c("(Intercept)", "x1_off", "x2"))
ref0_se = setNames(sqrt(diag(vcov(ref0))), names(ref0_coef))
for (s in c("moments", "compress")) {
  fit = dbreg(y0 ~ x1_off + x2, data = dat, strategy = s)
  expect_equal(length(fit$collin.var), 0L, info = paste(s, "offset regressor is kept"))
  expect_shifted(fit, ref0_coef, ref0_se, paste(s, "offset regressor"), int = NULL)
  expect_equal(est(fit)[["(Intercept)"]], coef(ref)[["(Intercept)"]], tolerance = 1e-6, info = paste(s, "offset regressor: intercept matches lm"))
  expect_equal(se_of(fit)[["(Intercept)"]], sqrt(vcov(ref)["(Intercept)", "(Intercept)"]), tolerance = 1e-6, info = paste(s, "offset regressor: intercept standard error matches lm"))

  # Offset outcome and regressor, weights and clusters
  refw = feols(y0 ~ x1 + x2, data = dat, vcov = ~f, weights = ~w)
  fitw = dbreg(y ~ x1_off + x2, data = dat, strategy = s, vcov = ~f, weights = "w")
  expect_shifted(fitw, setNames(coef(refw), names(ref0_coef)), setNames(se(refw), names(ref0_coef)), paste(s, "offset outcome and regressor"), int = NULL)

  # A constant is still dropped, far from zero or not
  fit = dbreg(y0 ~ x1 + k + x2, data = dat, strategy = s)
  expect_equal(fit$collin.var, "k", info = paste(s, "constant regressor is dropped"))
  expect_equal(est(fit), coef(ref0), tolerance = tol, info = paste(s, "constant regressor: other coefficients"))
  expect_equal(se_of(fit), sqrt(diag(vcov(ref0))), tolerance = tol, info = paste(s, "constant regressor: standard errors"))
}

ref = lm(y0 ~ x1_off + x2 + ave(x1_off, f) + ave(x2, f), data = dat)
fit = dbreg(y0 ~ x1_off + x2 | f, data = dat, strategy = "mundlak")
expect_equal(unname(est(fit)[c("x1_off", "x2")]), unname(coef(ref)[c("x1_off", "x2")]), tolerance = tol, info = "mundlak, offset regressor: slopes")
expect_equal(unname(se_of(fit)[c("x1_off", "x2")]), unname(sqrt(diag(vcov(ref)))[c("x1_off", "x2")]), tolerance = 1e-6, info = "mundlak, offset regressor: standard errors")

# IV with an offset endogenous regressor and instrument
ref = feols(y0 ~ x1 | d ~ z1 + z2, data = dat, vcov = "hc1")
ref_coef = setNames(rename_fixest_iv(coef(ref)), c("(Intercept)", "d_off", "x1"))
ref_se = setNames(rename_fixest_iv(se(ref)), names(ref_coef))
for (s in c("moments", "compress")) {
  fit = dbivreg(y ~ x1 | d_off ~ z1_off + z2, data = dat, strategy = s, vcov = "hc1")
  expect_shifted(fit, ref_coef, ref_se, paste("IV", s, "offset endogenous regressor and instrument"), int = NULL)
  fit0 = dbivreg(y0 ~ x1 | d ~ z1 + z2, data = dat, strategy = s, vcov = "hc1")
  expect_equal(fit$diagnostics$first_stage_f$d_off$stat, fit0$diagnostics$first_stage_f$d$stat, tolerance = 1e-6, info = paste("IV", s, "offsets: first-stage F"))
  expect_equal(fit$diagnostics$overid$stat, fit0$diagnostics$overid$stat, tolerance = 1e-6, info = paste("IV", s, "offsets: over-identification test"))
}

# Clustered compress, with the cluster meat from the database score pass and
# from the R fallback (drop_missings = FALSE; there are no missings here)
ref = feols(y0 ~ x1 + x2, data = dat, vcov = ~f)
ref_iv = feols(y0 ~ x1 | d ~ z1 + z2, data = dat, vcov = ~f)
fit0 = dbivreg(y0 ~ x1 | d ~ z1 + z2, data = dat, strategy = "compress", vcov = ~f)
for (dm in c(TRUE, FALSE)) {
  label = if (dm) "(SQL cluster meat)" else "(R cluster meat)"
  fit = dbreg(y ~ x1_off + x2, data = dat, strategy = "compress", vcov = ~f, drop_missings = dm)
  expect_shifted(fit, setNames(coef(ref), names(ref0_coef)), setNames(se(ref), names(ref0_coef)), paste("compress, offsets, clustered", label), int = NULL)
  fit = dbivreg(y ~ x1 | d_off ~ z1_off + z2, data = dat, strategy = "compress", vcov = ~f, drop_missings = dm)
  expect_shifted(fit, setNames(rename_fixest_iv(coef(ref_iv)), names(ref_coef)), setNames(rename_fixest_iv(se(ref_iv)), names(ref_coef)), paste("IV compress, offsets, clustered", label), int = NULL)
  expect_equal(fit$diagnostics$first_stage_wald$d_off$stat, fit0$diagnostics$first_stage_wald$d$stat, tolerance = 1e-6, info = paste("IV compress, offsets, clustered: first-stage Wald", label))
}

## ---- No intercept ----------------------------------------------------------

# Without a constant to absorb a shift, the squared residuals are summed
# directly. Dummies span the constant here, as in dbbinsreg().
ref = lm(y0 ~ 0 + b + x2, data = dat)
for (s in c("moments", "compress")) {
  for (v in c("iid", "hc1")) {
    ref_se = if (v == "iid") sqrt(diag(vcov(ref))) else se(feols(y0 ~ 0 + b + x2, data = dat, vcov = "hc1"))
    fit = dbreg(y ~ 0 + b + x2, data = dat, strategy = s, vcov = v)
    expect_equal(as.numeric(se_of(fit)), as.numeric(ref_se), tolerance = 1e-6, info = paste(s, v, "no intercept: standard errors"))
    expect_equal(rss_of(fit), deviance(ref), tolerance = 1e-6, info = paste(s, v, "no intercept: RSS"))
    expect_equal(est(fit)[["x2"]], coef(ref)[["x2"]], tolerance = 1e-6, info = paste(s, v, "no intercept: slope"))
  }
}

dat$xb = (seq_len(n) %% 20) / 20
bins0 = dbbinsreg(y0 ~ xb + x1, data = dat, nbins = 4, plot = FALSE, ci = TRUE)
bins = dbbinsreg(y ~ xb + x1, data = dat, nbins = 4, plot = FALSE, ci = TRUE)
expect_equal(bins$points$se, bins0$points$se, tolerance = 1e-6, info = "dbbinsreg: standard errors don't depend on the offset")
expect_equal(bins$points$fit - 1e8, bins0$points$fit, tolerance = 1e-6, info = "dbbinsreg: fit is shifted by the offset")

## ---- No second pass for ordinary data --------------------------------------

fit = dbreg(y0 ~ x1 + x2, data = dat, strategy = "moments")
expect_false(grepl("- CAST", fit$query_string, fixed = TRUE), info = "ordinary data: moments are not re-centered")
expect_equal(est(fit), coef(ref0), tolerance = tol, info = "ordinary data: coefficients")

## ---- Integer regressors in the score pass -----------------------------------

# Coefficients enter SQL as literals: on DuckDB a plain decimal literal times
# an integer column is DECIMAL(18) arithmetic, which overflowed once the
# product reached 1000 (here 3 * year), so HC1 and clustered standard errors
# failed. Integer columns must give the doubles' results.
set.seed(5)
yr = data.frame(year = sample(1990:2020, 500, TRUE), g = sample.int(20, 500, TRUE))
yr$y = 3 * yr$year + rnorm(500)
yr_dbl = transform(yr, year = as.numeric(year))
for (v in list("hc1", ~g)) {
  label = if (is.character(v)) v else "cluster"
  for (s in c("moments", "demean", "mundlak")) {
    fml = if (s == "moments") y ~ year else y ~ year | g
    fit = tryCatch(dbreg(fml, data = yr, strategy = s, vcov = v), error = function(e) e)
    expect_false(inherits(fit, "error"), info = paste("integer regressor:", s, label))
    if (!inherits(fit, "error")) {
      expect_equal(vcov(fit), vcov(dbreg(fml, data = yr_dbl, strategy = s, vcov = v)), tolerance = 1e-8,
                   info = paste("integer regressor matches double:", s, label))
    }
  }
}
ref = feols(y ~ year, yr, vcov = "hc1")
expect_equal(se_of(dbreg(y ~ year, data = yr, vcov = "hc1")), se(ref), tolerance = 1e-6, check.attributes = FALSE,
             info = "integer regressor: HC1 standard errors as fixest")
