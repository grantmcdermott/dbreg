library(dbreg)
library(fixest)

# GLMs by IRLS (R/glm.R). References: glm() without FE, and feglm() with
# tight tolerances and dbreg's conventions: perfect-fit FE levels dropped,
# ssc(K.fixef = "full"). iid standard errors carry fixest's small sample
# correction (n - 1) / (n - K), which glm() doesn't: `adj()`.
tol = 1e-7
tight = list(glm.tol = 3e-13, glm.iter = 100, fixef.tol = 1e-11, fixef.iter = 1e5, fixef.rm = "perfect_fit")
glm_tight = glm.control(epsilon = 1e-14, maxit = 100)
ssc_full = ssc(K.fixef = "full")
adj = function(m) (nobs(m) - 1) / (nobs(m) - length(coef(m)))
options(dbreg.glm_tol = 1e-14)

set.seed(11)
n = 3000L
dat = data.frame(
  x1 = rnorm(n), x2 = rnorm(n), f = sample(letters[1:4], n, TRUE),
  fe1 = sample.int(150, n, TRUE), fe2 = sample.int(40, n, TRUE), fe3 = sample.int(6, n, TRUE),
  w = runif(n, 0.2, 2)
)
dat$cl = dat$fe2 %% 12 # fe2 nested in the clusters
dat$cnt = rpois(n, exp(0.3 * dat$x1 - 0.2 * dat$x2 + 0.4 * (dat$f == "b") + sin(dat$fe1) / 2 + dat$fe3 / 10))
dat$bin = rbinom(n, 1, plogis(0.5 * dat$x1 - 0.4 * dat$x2 + cos(dat$fe2) - 0.3))
# Levels with perfect fit: all-zero counts, and all-one / all-zero outcomes
dat$cnt[dat$fe1 %in% 1:3] = 0
dat$bin[dat$fe2 == 1] = 1
dat$bin[dat$fe2 == 2] = 0
dat$fe1_chr = sprintf("w%03d", dat$fe1) # character keys
dat$x1b = 2 * dat$x1 # collinear with x1

check = function(fml, family, info, dbreg_args = list(), feglm_args = list(), data = dat, tolerance = tol) {
  fit = do.call(dbreg, c(list(fml, data = data, family = family), dbreg_args))
  if (is.null(feglm_args[["ssc"]])) feglm_args[["ssc"]] = ssc_full
  ref = suppressMessages(do.call(feglm, c(list(fml, data, family = family), modifyList(tight, feglm_args))))
  expect_equal(sort(names(coef(fit))), sort(names(coef(ref))), info = paste(info, "(names)"))
  b = coef(ref)[names(coef(fit))]
  expect_equal(coef(fit), b, tolerance = tolerance, info = paste(info, "(coef)"))
  expect_equal(c(vcov(fit)), c(vcov(ref)[names(b), names(b)]), tolerance = tolerance, info = paste(info, "(vcov)"))
  expect_equal(fit[["nobs_orig"]], nobs(ref), info = paste(info, "(nobs)"))
  invisible(fit)
}

# Against glm(): coefficients, iid vcov (with fixest's correction) and deviance
check_glm = function(fit, ref, info) {
  expect_equal(coef(fit), coef(ref), tolerance = tol, info = paste(info, "(coef)"))
  expect_equal(vcov(fit), adj(ref) * vcov(ref), tolerance = tol, check.attributes = FALSE, info = paste(info, "(vcov)"))
  expect_equal(fit[["deviance"]], deviance(ref), tolerance = tol, info = paste(info, "(deviance)"))
}

## No FE: glm() ----
fit = dbreg(cnt ~ x1 + x2 + f, data = dat, family = poisson)
ref = glm(cnt ~ x1 + x2 + f, poisson, dat, control = glm_tight)
check_glm(fit, ref, "poisson")
expect_equal(gof(fit), c(deviance = fit[["deviance"]]), info = "gof() is the deviance")
expect_equal(fit[["strategy"]], "moments")
expect_stdout(print(fit), "GLM \\(poisson\\)", info = "print")

fit = dbreg(bin ~ x1 + x2, data = dat, family = "binomial", weights = "w")
ref = suppressWarnings(glm(bin ~ x1 + x2, binomial, dat, weights = w, control = glm_tight))
check_glm(fit, ref, "weighted logit")

# Native logical outcomes are treated as numeric 0/1, as by glm() and feglm()
dat$bin_logical = dat$bin == 1
check(bin_logical ~ x1 + x2 | fe1, binomial(), "logical binomial outcome")

# quasi families: iid scaled by the Pearson dispersion
for (fam in c("quasipoisson", "quasibinomial")) {
  y = if (fam == "quasipoisson") "cnt" else "bin"
  fml = reformulate(c("x1", "x2", "f"), y)
  fit = dbreg(fml, data = dat, family = fam)
  ref = glm(fml, fam, dat, control = glm_tight)
  check_glm(fit, ref, fam)
}

# A large constant offset makes the working response large while the
# intercept cancels it. Its moment RSS loses precision, so quasi dispersion
# is recomputed from row residuals.
dat$offset0 = 0
dat$offset_big = 1e8
fit0 = dbreg(bin ~ x1 + x2, data = dat, family = quasibinomial(), offset = "offset0")
fit_big = dbreg(bin ~ x1 + x2, data = dat, family = quasibinomial(), offset = "offset_big")
expect_equal(
  sqrt(diag(vcov(fit_big)))[c("x1", "x2")],
  sqrt(diag(vcov(fit0)))[c("x1", "x2")],
  tolerance = 1e-6,
  info = "quasibinomial dispersion with a large constant offset"
)

# no intercept; interactions
fit = dbreg(cnt ~ x1 + x2 - 1, data = dat, family = poisson)
expect_equal(coef(fit), coef(glm(cnt ~ x1 + x2 - 1, poisson, dat, control = glm_tight)), tolerance = tol, info = "no intercept")
fit = dbreg(cnt ~ x1 * f, data = dat, family = poisson)
ref = glm(cnt ~ x1 * f, poisson, dat, control = glm_tight)
expect_equal(coef(fit), coef(ref)[names(coef(fit))], tolerance = tol, info = "interactions (coef)")
expect_equal(sort(names(coef(fit))), sort(names(coef(ref))), info = "interactions (names)")

# collinear regressors: dropped once, so that IRLS converges
fit = dbreg(cnt ~ x1 + x1b + x2, data = dat, family = poisson)
expect_equal(fit[["collin.var"]], "x1b", info = "collinear regressor dropped")
expect_equal(coef(fit), coef(glm(cnt ~ x1 + x2, poisson, dat, control = glm_tight)), tolerance = tol, info = "collinear regressor (coef)")

# robust and clustered: feglm() without FE
check(cnt ~ x1 + x2 + f, poisson(), "poisson hc1", list(vcov = "hc1"), list(vcov = "hetero"))
check(cnt ~ x1 + x2 + f, poisson(), "poisson cluster", list(vcov = ~cl), list(vcov = ~cl))
check(bin ~ x1 + x2, binomial(), "logit cluster, weights", list(vcov = ~cl, weights = "w"), list(vcov = ~cl, weights = ~w))

## FE: feglm() ----
fit = check(cnt ~ x1 + x2 | fe1, poisson(), "poisson 1 FE")
expect_equal(fit[["strategy"]], "demean")
expect_true(fit[["nobs_orig"]] < n, info = "perfect-fit levels dropped")
check(cnt ~ x1 + x2 + f | fe1, poisson(), "poisson 1 FE hc1", list(vcov = "hc1"), list(vcov = "hetero"))
check(cnt ~ x1 + x2 | fe1 + fe2, poisson(), "poisson 2 FE")
check(cnt ~ x1 + x2 | fe1_chr + fe2, poisson(), "poisson 2 FE, character keys")
# Regressors named like the columns of the internal FE tables
dat_names = transform(dat, g0 = x1, g1 = x2, idx = x1 * x2)
check(cnt ~ g0 + g1 + idx | fe1 + fe2, poisson(), "poisson 2 FE, regressors named g0, g1, idx", data = dat_names)
check(cnt ~ g0 + idx | fe1, poisson(), "poisson 1 FE, regressors named g0, idx", data = dat_names)
# Unused columns named like the internal working columns
dat_internal = transform(dat, dbreg_dev = 1e6, dbreg_w = 5, dbreg_z = 3, dbreg_over = 1L)
check(cnt ~ x1 + x2 | fe1 + fe2, poisson(), "poisson 2 FE, unused dbreg_ columns", data = dat_internal)
fit = dbreg(bin ~ x1 + x2, data = dat_internal, family = binomial(), vcov = ~cl)
ref = dbreg(bin ~ x1 + x2, data = dat, family = binomial(), vcov = ~cl)
expect_identical(coef(fit), coef(ref), info = "logit, unused dbreg_ columns (coef)")
# (cluster meats are sums in the database, whose order can vary)
expect_equal(vcov(fit), vcov(ref), tolerance = 1e-12, info = "logit, unused dbreg_ columns (vcov)")
check(cnt ~ x1 + x2 | fe1 + fe2 + fe3, poisson(), "poisson 3 FE, weights, cluster",
      list(vcov = ~cl, weights = "w"), list(vcov = ~cl, weights = ~w))
check(cnt ~ x1 + x2 | fe1 + fe2 + fe3, poisson(), "poisson 3 FE, cluster, nested ssc",
      list(vcov = ~cl, ssc = "nested"), list(vcov = ~cl, ssc = ssc(K.fixef = "nested")))
check(cnt ~ x1 + x2 | fe1, "quasipoisson", "quasipoisson 1 FE")
check(cnt ~ x2 + i(fe3, x1, ref = 1) | fe1, poisson(), "i() with FE")
check(bin ~ x1 + x2 | fe2, binomial(), "logit 1 FE")
check(bin ~ x1 + x2 | fe1 + fe2, binomial(), "logit 2 FE, clustered by an FE", list(vcov = ~fe2), list(vcov = ~fe2))
check(bin ~ x1 + x2 + f | fe1 + fe2, binomial(), "logit 2 FE hc1", list(vcov = "hc1"), list(vcov = "hetero"))

# perfect fit that appears only once other rows are dropped: fe1 level 150
# is all one after the all-zero level fe2 == 2 goes
d2 = dat
d2$fe2[which(d2$fe1 == 150)[1:2]] = 2
d2$bin[d2$fe2 == 2] = 0
d2$bin[d2$fe1 == 150 & d2$fe2 != 2] = 1
fit = check(bin ~ x1 + x2 | fe1 + fe2, binomial(), "perfect fit in a second round", data = d2)
expect_true(fit[["n_fe_levels"]][1] < length(unique(d2$fe1[!d2$fe2 %in% 1:2])), info = "fe1 level dropped in a second round")

# poorly connected FE: workers who rarely change firms
set.seed(3)
nw = 600
yrs = 8
worker = rep(seq_len(nw), each = yrs)
year = rep(seq_len(yrs), nw)
cur = sample(60, nw, TRUE)
firm = integer(nw * yrs)
for (t in seq_len(yrs)) {
  if (t > 1) {
    mv = runif(nw) < 0.05
    cur[mv] = sample(60, sum(mv), TRUE)
  }
  firm[year == t] = cur
}
pan = data.frame(worker, firm, year, x1 = rnorm(nw * yrs))
pan$cnt = rpois(nrow(pan), exp(0.3 * pan$x1 + rnorm(nw, sd = 0.5)[worker] + rnorm(60, sd = 0.5)[firm]))
pan = pan[sample(nrow(pan), 0.9 * nrow(pan)), ]
# feglm() demeans these slowly: fixef.tol = 1e-11 takes ~60 s, while 1e-8
# takes ~3 s and still agrees with dbreg to ~1e-9
check(cnt ~ x1 | worker + firm, poisson(), "low mobility, cluster", list(vcov = ~firm), list(vcov = ~firm, fixef.tol = 1e-8), data = pan)
check(cnt ~ x1 | worker + firm + year, poisson(), "low mobility, 3 FE", feglm_args = list(fixef.tol = 1e-8), data = pan)

## Non-canonical links: probit and cloglog ----
# (IRLS is Fisher scoring for these links and converges linearly, so with FE
# both fits stop about 1e-7 from the optimum: tolerance 1e-6)
tol_nc = 1e-6
for (link in c("probit", "cloglog")) {
  fit = dbreg(bin ~ x1 + x2, data = dat, family = binomial(link), weights = "w")
  ref = suppressWarnings(glm(bin ~ x1 + x2, binomial(link), dat, weights = w, control = glm_tight))
  check_glm(fit, ref, paste(link, "weighted"))
  check(bin ~ x1 + x2 + f | fe2, binomial(link), paste(link, "1 FE hc1"), list(vcov = "hc1"), list(vcov = "hetero"), tolerance = tol_nc)
  check(bin ~ x1 + x2 | fe1 + fe2, binomial(link), paste(link, "2 FE, cluster"), list(vcov = ~cl), list(vcov = ~cl), tolerance = tol_nc)
}
fit = dbreg(bin ~ x1 + x2 + f, data = dat, family = quasibinomial("probit"))
ref = glm(bin ~ x1 + x2 + f, quasibinomial("probit"), dat, control = glm_tight)
expect_equal(vcov(fit), adj(ref) * vcov(ref), tolerance = tol, check.attributes = FALSE, info = "quasibinomial probit (vcov)")

## Step halving ----
# A heavy-tailed regressor: full steps raise the deviance at the second and
# third iterations, which are halved (with the FE values of the states)
set.seed(10)
nh = 1500L
dh = data.frame(x1 = rt(nh, 2), fe1 = sample.int(60, nh, TRUE), fe2 = sample.int(15, nh, TRUE))
dh$cnt = rpois(nh, exp(pmin(1.2 * dh$x1 + rnorm(60)[dh$fe1], 8)))
check(cnt ~ x1 | fe1 + fe2, poisson(), "step halving", data = dh)
expect_message(
  dbreg(cnt ~ x1 | fe1 + fe2, data = dh, family = poisson, verbose = TRUE),
  "iteration [2-9]: .* step halvings", info = "step halving after the first iteration"
)

## Offsets ----
# (reseeded: dbreg() calls above may draw from the RNG, e.g. in dbWriteTable())
set.seed(12)
dat$exposure = runif(n, 1, 5)
dat$lexp = log(dat$exposure)
dat$cnt_exp = rpois(n, dat$exposure * exp(0.3 * dat$x1 - 0.2 * dat$x2 + sin(dat$fe1) / 2))
fit = dbreg(cnt_exp ~ x1 + x2, data = dat, family = poisson, offset = ~lexp)
ref = glm(cnt_exp ~ x1 + x2, poisson, dat, offset = lexp, control = glm_tight)
check_glm(fit, ref, "offset")
check(cnt_exp ~ x1 + x2 | fe1 + fe2, poisson(), "offset, 2 FE, cluster", list(offset = "lexp", vcov = ~cl), list(offset = ~lexp, vcov = ~cl), tolerance = 1e-6)
check(bin ~ x1 + x2 | fe1, binomial(), "offset, logit 1 FE", list(offset = ~x2), list(offset = ~x2))
# linear models: the outcome less the offset
dat$y_lin = dat$x1 - dat$x2 + 0.5 * dat$lexp + sin(dat$fe1) + rnorm(n)
for (s in c("compress", "moments", "demean")) {
  fml = if (s == "moments") y_lin ~ x1 + x2 else y_lin ~ x1 + x2 | fe1
  fit = dbreg(fml, data = dat, offset = "lexp", strategy = s, vcov = "hc1")
  ref = feols(fml, dat, offset = ~lexp, vcov = "hetero", ssc = ssc_full)
  expect_equal(coef(fit), coef(ref)[names(coef(fit))], tolerance = tol, info = paste("OLS offset", s, "(coef)"))
  nm = names(coef(fit))
  expect_equal(c(as.matrix(vcov(fit))[nm, nm]), c(vcov(ref)[nm, nm]), tolerance = tol, info = paste("OLS offset", s, "(vcov)"))
  expect_equal(predict(fit, newdata = dat), unname(predict(ref, newdata = dat)), tolerance = tol, info = paste("OLS offset", s, "(predict)"))
}

# Offset subtraction happens in double precision, and an unused source column
# with the internal outcome name cannot shadow the generated one.
dat_offset_int = data.frame(
  y = as.integer(c(2000000000, 1999999999, 1999999998, 1999999997)),
  off = as.integer(rep(-2000000000, 4)),
  x = c(-1, 0, 1, 2),
  dbreg_y_offset = 123
)
fit = dbreg(y ~ x, data = dat_offset_int, offset = "off", strategy = "moments")
ref = dbreg(
  y ~ x,
  data = transform(dat_offset_int, y = as.numeric(y), off = as.numeric(off), dbreg_y_offset = NULL),
  offset = "off",
  strategy = "moments"
)
expect_equal(coef(fit), coef(ref), tolerance = tol, info = "integer offset subtraction as double")

# Offsets as transformations of a column (#94 review): log(), exp(), sqrt()
fit = dbreg(cnt_exp ~ x1 + x2, data = dat, family = poisson, offset = ~log(exposure))
ref = glm(cnt_exp ~ x1 + x2, poisson, dat, offset = log(exposure), control = glm_tight)
check_glm(fit, ref, "offset ~log(exposure)")
expect_equal(predict(fit, newdata = dat), unname(fitted(ref)), tolerance = tol, info = "offset ~log(exposure): predict")
expect_error(predict(fit, newdata = dat[, setdiff(names(dat), "exposure")]), "offset column", info = "predict without the offset column")
check(cnt_exp ~ x1 + x2 | fe1 + fe2, poisson(), "offset ~log(exposure), 2 FE", list(offset = ~log(exposure)), list(offset = ~log(exposure)))
dat$sexp = dat$lexp^2
fit = dbreg(cnt_exp ~ x1 + x2, data = dat, family = poisson, offset = ~sqrt(sexp))
ref = glm(cnt_exp ~ x1 + x2, poisson, dat, offset = sqrt(sexp), control = glm_tight)
check_glm(fit, ref, "offset ~sqrt()")
fit = dbreg(y_lin ~ x1 + x2 | fe1, data = dat, offset = ~exp(x2))
ref = feols(y_lin ~ x1 + x2 | fe1, dat, offset = ~exp(x2), ssc = ssc_full)
expect_equal(coef(fit), coef(ref), tolerance = tol, info = "OLS offset ~exp()")
dat$exposure0 = dat$exposure
dat$exposure0[5] = 0
expect_error(dbreg(cnt_exp ~ x1, data = dat, family = poisson, offset = ~log(exposure0)), "undefined for 1 row", info = "log() offset of a zero")
expect_error(dbreg(cnt_exp ~ x1, data = dat, family = poisson, offset = ~log(exposure + 1)), "log\\(\\), exp\\(\\) or sqrt\\(\\)", info = "other offset expressions are rejected")
expect_error(dbreg(cnt_exp ~ x1, data = dat, family = poisson, offset = y ~ lexp), "one-sided", info = "two-sided offset formula")
expect_error(dbreg(cnt_exp ~ x1, data = dat, family = poisson, offset = ~log(base = exposure)), "log\\(\\), exp\\(\\) or sqrt\\(\\)", info = "named offset argument is rejected")
expect_silent(dbreg(y_lin ~ x1, data = dat, offset = ~log(exposure0), strategy = "moments", sql_only = TRUE))
# An offset column that is also an FE key: predict() transforms it before the
# FE become factors
dat$e_fe = sample(1:5, n, TRUE)
fit = dbreg(cnt_exp ~ x1 | e_fe, data = dat, family = poisson, offset = ~log(e_fe))
ref = suppressMessages(feglm(cnt_exp ~ x1 | e_fe, dat, poisson, offset = ~log(e_fe)))
expect_equal(predict(fit, newdata = dat), unname(predict(ref, newdata = dat)), tolerance = 1e-6, info = "offset of an FE column: predict")

## Regressors far from zero (#97) ----
# Without FE, IRLS shifts them by their means: raw moments would cancel.
# Reference: glm() on the unshifted regressor (glm() itself struggles with the
# shifted one), whose slopes and their standard errors are the same, and whose
# intercept is shifted by 1e8 times the slope
dat$x1_far = 1e8 + dat$x1
# A single regressor (S[1, x] then loses its name)
fit = dbreg(cnt ~ x1_far, data = dat, family = poisson)
ref = glm(cnt ~ x1, poisson, dat, control = glm_tight)
expect_equal(coef(fit)[["x1_far"]], coef(ref)[["x1"]], tolerance = tol, info = "single regressor far from zero (slope)")
expect_equal(sqrt(vcov(fit)["x1_far", "x1_far"]), sqrt(adj(ref) * vcov(ref)["x1", "x1"]), tolerance = 1e-6, info = "single regressor far from zero (se)")
for (case in list(list(fml = cnt ~ x1_far + x2 + f, fam = poisson(), vc = "iid"), list(fml = bin ~ x1_far + x2, fam = binomial(), vc = "hc1"))) {
  info = paste("regressor far from zero,", case[["fam"]][["family"]])
  fit = dbreg(case[["fml"]], data = dat, family = case[["fam"]], vcov = case[["vc"]])
  ref = feglm(update(case[["fml"]], . ~ . - x1_far + x1), dat, case[["fam"]], vcov = if (case[["vc"]] == "hc1") "hetero" else "iid", ssc = ssc_full, glm.tol = 3e-13, glm.iter = 100)
  b = coef(ref)
  b[["(Intercept)"]] = b[["(Intercept)"]] - 1e8 * b[["x1"]]
  names(b)[names(b) == "x1"] = "x1_far"
  expect_equal(coef(fit), b[names(coef(fit))], tolerance = tol, info = paste(info, "(coef)"))
  slopes = setdiff(names(coef(fit)), c("(Intercept)", "x1_far"))
  expect_equal(sqrt(diag(vcov(fit)))[c("x1_far", slopes)], unname(se(ref)[c("x1", slopes)]), tolerance = 1e-6, check.attributes = FALSE, info = paste(info, "(se)"))
  expect_equal(predict(fit, newdata = dat), unname(predict(ref, newdata = dat)), tolerance = 1e-6, info = paste(info, "(predict)"))
}

## Regressors absorbed by the FE ----
# Constant within fe1, but not exactly zero once demeaned: dropped as feglm()
dat$x_fe1 = dat$fe1 * pi / 7 + 1e3
fit = dbreg(cnt ~ x1 + x2 + x_fe1 | fe1 + fe2, data = dat, family = poisson)
expect_equal(fit[["collin.var"]], "x_fe1", info = "absorbed regressor is dropped")
check(cnt ~ x1 + x2 + x_fe1 | fe1 + fe2, poisson(), "absorbed regressor")
expect_error(dbreg(cnt ~ x_fe1 | fe1, data = dat, family = poisson), "All regressors are absorbed", info = "all regressors absorbed")

## Predictions ----
fit = dbreg(cnt_exp ~ x1 + x2 + f, data = dat, family = poisson, offset = ~lexp)
ref = glm(cnt_exp ~ x1 + x2 + f, poisson, dat, offset = lexp, control = glm_tight)
expect_equal(predict(fit, newdata = dat), unname(fitted(ref)), tolerance = tol, info = "predict, response")
expect_equal(predict(fit, newdata = dat, type = "link"), unname(predict(ref)), tolerance = tol, info = "predict, link")
expect_equal(fit[["factor_levels"]][["f"]], sort(unique(dat$f)), info = "fitted factor levels are retained")
for (keep in list(c("b", "c"), "c", c("a", "c"))) {
  new = dat[dat$f %in% keep, ][1:10, ]
  info = paste("predict with fitted factor levels:", paste(keep, collapse = ","))
  expect_equal(
    predict(fit, newdata = new),
    unname(predict(ref, newdata = new, type = "response")),
    tolerance = tol,
    info = info
  )
  new$f = factor(new$f)
  expect_equal(
    predict(fit, newdata = new),
    unname(predict(ref, newdata = new, type = "response")),
    tolerance = tol,
    info = paste(info, "(factor newdata)")
  )
}
new = dat[1:3, ]
new$f = "unseen"
expect_error(predict(fit, newdata = new), "new level", info = "predict with an unseen factor level")

# Interactions use the same fitted contrasts when newdata has fewer levels
fit_factor_interaction = dbreg(cnt ~ x1 * f, data = dat, family = poisson)
ref_factor_interaction = glm(cnt ~ x1 * f, poisson, dat, control = glm_tight)
new = dat[dat$f == "c", ][1:10, ]
expect_equal(
  predict(fit_factor_interaction, newdata = new),
  unname(predict(ref_factor_interaction, newdata = new, type = "response")),
  tolerance = tol,
  info = "predict factor interaction with one fitted level in newdata"
)

# Logical regressors are categorical too; make their fitted levels explicit
# before model.matrix() applies xlev.
dat$flag = dat$fe3 > 3
fit_logical_x = dbreg(cnt ~ x1 + flag, data = dat, family = poisson)
ref_logical_x = glm(cnt ~ x1 + flag, poisson, dat, control = glm_tight)
new = dat[dat$flag, ][1:10, ]
expect_equal(
  predict(fit_logical_x, newdata = new),
  unname(predict(ref_logical_x, newdata = new, type = "response")),
  tolerance = tol,
  info = "predict logical regressor with one fitted level in newdata"
)

# Stored level metadata follows restored, non-syntactic variable names
dat[["group name"]] = dat$f
fit_non_syntactic = dbreg(cnt ~ x1 + `group name`, data = dat, family = poisson)
ref_non_syntactic = glm(cnt ~ x1 + `group name`, poisson, dat, control = glm_tight)
new = dat[dat[["group name"]] == "b", ][1:10, ]
expect_equal(
  predict(fit_non_syntactic, newdata = new),
  unname(predict(ref_non_syntactic, newdata = new, type = "response")),
  tolerance = tol,
  info = "predict factor with a non-syntactic name and one fitted level"
)

for (case in list(list(fml = cnt_exp ~ x1 + x2 | fe1 + fe2, fam = poisson(), off = "lexp"), list(fml = bin ~ x1 + x2 | fe1 + fe2 + fe3, fam = binomial("probit"), off = NULL))) {
  fit = dbreg(case[["fml"]], data = dat, family = case[["fam"]], offset = case[["off"]])
  ref = suppressMessages(do.call(feglm, c(list(case[["fml"]], dat, family = case[["fam"]], offset = if (!is.null(case[["off"]])) ~lexp), tight)))
  info = paste("predict with FE,", case[["fam"]][["link"]])
  expect_equal(predict(fit, newdata = dat), unname(predict(ref, newdata = dat)), tolerance = 1e-6, info = info)
  expect_equal(predict(fit, newdata = dat, type = "link"), unname(predict(ref, newdata = dat, type = "link")), tolerance = 1e-6, info = paste(info, "(link)"))
}
new = dat[1:3, ]
new$fe1[2] = 999 # a level not seen in estimation
expect_true(is.na(predict(fit, newdata = new)[2]) && !anyNA(predict(fit, newdata = new)[-2]), info = "predict, unseen FE level")

## Data sources: a table and a Parquet file give the in-memory results ----
con = DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "dat", dat)
pq = tempfile(fileext = ".parquet")
DBI::dbExecute(con, sprintf("COPY dat TO '%s' (FORMAT PARQUET)", pq))
fml = cnt ~ x1 + x2 | fe1 + fe2
fit_data = dbreg(fml, data = dat, family = poisson, vcov = ~cl)
fit_table = dbreg(fml, conn = con, table = "dat", family = poisson, vcov = ~cl)
fit_path = dbreg(fml, path = sprintf("read_parquet('%s')", pq), family = poisson, vcov = ~cl)
expect_equal(coef(fit_table), coef(fit_data), tolerance = 1e-10, info = "table source (coef)")
expect_equal(vcov(fit_table), vcov(fit_data), tolerance = 1e-10, info = "table source (vcov)")
expect_equal(coef(fit_path), coef(fit_data), tolerance = 1e-10, info = "Parquet source (coef)")
expect_equal(vcov(fit_path), vcov(fit_data), tolerance = 1e-10, info = "Parquet source (vcov)")
expect_false(any(grepl("dbreg", DBI::dbListTables(con))), info = "temporary tables dropped")
DBI::dbDisconnect(con)
unlink(pq)

## gaussian is OLS ----
expect_equal(
  coef(dbreg(cnt ~ x1 + x2 | fe1, data = dat, family = gaussian())),
  coef(dbreg(cnt ~ x1 + x2 | fe1, data = dat)),
  info = "gaussian family"
)
fit_ols = dbreg(y_lin ~ x1 + x2, data = dat, strategy = "moments")
expect_identical(
  predict(fit_ols, newdata = dat, type = "terms"),
  predict(fit_ols, newdata = dat),
  info = "type is ignored for OLS prediction"
)

## Convergence ----
op = options(dbreg.glm_max_iter = 1)
expect_warning(dbreg(cnt ~ x1, data = dat, family = poisson), "did not converge", info = "non-convergence warning")
options(op)
for (bad in list(
  list(option = "dbreg.glm_max_iter", value = 0),
  list(option = "dbreg.glm_max_iter", value = 1.5),
  list(option = "dbreg.glm_tol", value = 0),
  list(option = "dbreg.glm_tol", value = NA_real_)
)) {
  op = options(setNames(list(bad[["value"]]), bad[["option"]]))
  expect_error(
    dbreg(cnt ~ x1, data = dat, family = poisson),
    bad[["option"]],
    info = paste("invalid", bad[["option"]], bad[["value"]])
  )
  options(op)
}
# Stopped after a halved step: the coefficients are those of the accepted
# (halved) state, as the deviance and the FE values are, so the deviance of
# predict() is the one reported (#94 review)
dev_of = function(fit, d) {
  mu = predict(fit, newdata = d)
  sum(2 * (ifelse(d$cnt > 0, d$cnt * log(d$cnt / mu), 0) - (d$cnt - mu)))
}
op = options(dbreg.glm_max_iter = 1)
expect_warning(fit <- dbreg(cnt ~ x1 | fe1 + fe2, data = dh, family = poisson), "halved", info = "non-convergence after a halved step")
expect_equal(dev_of(fit, dh), fit[["deviance"]], tolerance = 1e-10, info = "halved, not converged: coefficients match the deviance (FE)")
fit = suppressWarnings(dbreg(cnt ~ x1, data = dh, family = poisson))
expect_equal(dev_of(fit, dh), fit[["deviance"]], tolerance = 1e-10, info = "halved, not converged: coefficients match the deviance (no FE)")
options(op)

## Errors ----
expect_error(dbreg(cnt ~ x1, data = dat, family = Gamma), "Supported families", info = "unsupported family")
expect_error(dbreg(cnt ~ x1, data = dat, family = binomial), "between 0 and 1", info = "binomial outcome")
expect_error(dbreg(x1 ~ x2, data = dat, family = poisson), "non-negative", info = "poisson outcome")
expect_error(dbreg(cnt ~ x1, data = dat, family = poisson, strategy = "compress"), "strategy", info = "compress")
expect_error(dbreg(cnt ~ x1 | fe1, data = dat, family = poisson, strategy = "mundlak"), "strategy", info = "mundlak")
expect_error(dbreg(cnt ~ x1, data = dat, family = poisson, sql_only = TRUE), "sql_only", info = "sql_only")
expect_error(dbreg(cnt ~ x1, data = dat, family = poisson, offset = c("x1", "x2")), "offset", info = "offset")
expect_error(
  dbreg(y ~ x, data = data.frame(y = NA_real_, x = 1), family = poisson()),
  "No observations remain",
  info = "empty estimation sample"
)
expect_error(
  dbreg(y ~ x | g, data = data.frame(y = 0, x = 1:3, g = 1:3), family = poisson()),
  "No observations remain after removing",
  info = "perfect-fit removal empties the sample"
)

## Signature ----
# family and offset come after the arguments of earlier versions, so that
# positional calls keep their meaning (#94 review)
expect_identical(
  head(names(formals(dbreg)), 16),
  c("fml", "conn", "table", "data", "path", "weights", "vcov", "strategy", "compress_ratio",
    "compress_nmax", "cluster", "ssc", "sql_only", "data_only", "drop_missings", "verbose"),
  info = "arguments of earlier versions keep their positions"
)

## FE levels in predict(): BIGINT keys (#94 review) ----
# A driver that returns BIGINT as integer64 stores the levels as "100000";
# newdata with doubles, whose factor labels are "1e+05", must still match
if (requireNamespace("bit64", quietly = TRUE)) {
  con64 = DBI::dbConnect(duckdb::duckdb(bigint = "integer64"))
  d64 = data.frame(x1 = dat$x1, cnt = dat$cnt, g = dat$fe2 * 100000)
  DBI::dbWriteTable(con64, "d64", d64)
  DBI::dbExecute(con64, "CREATE TABLE d64b AS SELECT x1, cnt, CAST(g AS BIGINT) AS g FROM d64")
  fit = dbreg(cnt ~ x1 | g, conn = con64, table = "d64b", family = poisson)
  ref = suppressMessages(feglm(cnt ~ x1 | g, d64, poisson, glm.tol = 3e-13, fixef.rm = "perfect_fit"))
  expect_equal(predict(fit, newdata = d64), unname(predict(ref, newdata = d64)), tolerance = 1e-6, info = "predict with BIGINT FE keys, double newdata")
  d64i = d64
  d64i$g = bit64::as.integer64(d64i$g)
  expect_equal(predict(fit, newdata = d64i), predict(fit, newdata = d64), info = "predict with integer64 newdata")
  d64f = d64
  d64f$g = factor(d64f$g) # labels "1e+05", ...
  expect_equal(predict(fit, newdata = d64f), predict(fit, newdata = d64), info = "predict with a factor of the numbers")
  DBI::dbDisconnect(con64)
}

# Keys are lossless: nearby doubles stay apart, integers match integer64
key = dbreg:::fe_level_key
expect_true(key(1) != key(1 + 1e-15), info = "nearby doubles keep distinct keys")
if (requireNamespace("bit64", quietly = TRUE)) {
  expect_identical(key(c(100000, -3)), key(bit64::as.integer64(c(100000, -3))), info = "integral doubles key as integer64")
}
expect_identical(key(factor(c(1e5, 0.1)), numeric = TRUE), key(c(1e5, 0.1)), info = "factor of numbers keyed as numbers")
expect_identical(key(c("a", "1e+05")), c("a", "1e+05"), info = "strings keyed as they are")

## FE solver options (GLMs have no alternating-projections fallback) ----
op = options(dbreg.ap_solver = "iterative")
expect_error(dbreg(cnt ~ x1 | fe1 + fe2, data = dat, family = poisson), "need the direct FE solver", info = "iterative with 2 FE")
check(cnt ~ x1 + x2 | fe1, poisson(), "iterative with 1 FE (exact means)")
options(op)
op = options(dbreg.ap_solver = "bogus", dbreg.fe_max_crosstab = -1)
check(cnt ~ x1 + x2 | fe1, poisson(), "1 FE ignores the solver options")
options(op)
op = options(dbreg.ap_solver = "moments")
check(cnt ~ x1 + x2 | fe1 + fe2, poisson(), "ap_solver = moments")
options(op)
op = options(dbreg.ap_solver = "bogus")
expect_error(dbreg(cnt ~ x1 | fe1 + fe2, data = dat, family = poisson), "dbreg.ap_solver must be", info = "invalid ap_solver")
options(op)
# The crosstab cap applies off DuckDB under "auto" (on backends: test_backends.R)
fake_sqlite = structure(list(), class = "SQLiteConnection")
expect_equal(dbreg:::fe_solver_options(fake_sqlite)[["max_collect"]], 1e7, info = "cap off DuckDB")
op = options(dbreg.fe_max_crosstab = 50)
expect_equal(dbreg:::fe_solver_options(fake_sqlite)[["max_collect"]], 50, info = "cap option")
options(op)

## confint(): z for binomial and Poisson, t for the quasi families ----
fit = dbreg(bin ~ x1 + x2, data = dat, family = binomial)
ref = glm(bin ~ x1 + x2, binomial, dat, control = glm_tight)
expect_equal(confint(fit), sqrt(adj(ref)) * (confint.default(ref) - coef(ref)) + coef(ref),
             tolerance = tol, check.attributes = FALSE, info = "confint: normal quantiles")
expect_equal(tidy(fit, conf.int = TRUE)[["conf.low"]], unname(confint(fit)[, 1]), info = "tidy() conf.int follows confint()")
fit = dbreg(bin ~ x1 + x2, data = dat, family = quasibinomial)
se = fit[["coeftable"]][, "std.error"]
expect_equal(unname(confint(fit)[, 2] - coef(fit)), unname(qt(0.975, fit[["df_residual"]]) * se),
             info = "confint: t quantiles for quasi families")

## Perfect fit: dropped rows counted and printed ----
fit = dbreg(cnt ~ x1 + x2 | fe1, data = dat, family = poisson)
expect_equal(fit[["n_perfect_fit"]], sum(dat$fe1 %in% 1:3), info = "perfect-fit rows counted")
expect_equal(fit[["nobs_orig"]] + fit[["n_perfect_fit"]], n, info = "perfect-fit rows and nobs add up")
expect_stdout(print(fit), "observations were removed because of perfect fit", info = "perfect-fit rows printed")
expect_message(dbreg(cnt ~ x1 + x2 | fe1, data = dat, family = poisson, verbose = TRUE), "removed because of perfect fit",
               info = "perfect-fit rows: verbose message")
fit = dbreg(bin ~ x1 + x2 | fe2, data = dat, family = binomial)
expect_equal(fit[["n_perfect_fit"]], sum(dat$fe2 %in% 1:2), info = "perfect-fit rows counted (binomial, all 0 or all 1)")
fit = dbreg(cnt ~ x1 + x2 | fe2, data = dat, family = poisson)
expect_equal(fit[["n_perfect_fit"]], 0, info = "no perfect fit, nothing counted")
expect_false(grepl("perfect fit", paste(capture.output(print(fit)), collapse = "\n")), info = "no perfect fit, nothing printed")

## Fitted values at the bounds: a separation warning, as in glm() ----
# (an integer regressor: the large coefficients of separation once overflowed
# DuckDB's DECIMAL arithmetic in the linear predictor)
sep = data.frame(x = 1:20, y = rep(0:1, each = 10), d = rep(c(0, 1), each = 10))
expect_warning(dbreg(y ~ x, data = sep, family = binomial), "probabilities numerically 0 or 1", info = "separation: logit")
expect_warning(dbreg(y ~ x, data = sep, family = binomial("probit")), "probabilities numerically 0 or 1", info = "separation: probit")
expect_warning(dbreg(y ~ x, data = sep, family = binomial("cloglog")), "probabilities numerically 0 or 1", info = "separation: cloglog")
set.seed(3)
sep$cnt = ifelse(sep$d == 1, 0, rpois(20, 3))
# (glm() stops while the rates are still about 1e-10; at this test's tight
# tolerance, IRLS goes on until they reach the bound)
op = options(dbreg.glm_max_iter = 100)
expect_warning(dbreg(cnt ~ d, data = sep, family = poisson), "rates numerically 0", info = "separation: poisson")
options(op)
# (no false alarm: no warning on a well-behaved fit, with or without FE)
expect_silent(dbreg(bin ~ x1 + x2, data = dat, family = binomial))
expect_silent(dbreg(cnt ~ x1 + x2 | fe1 + fe2, data = dat, family = poisson))

## Integer regressors (DECIMAL literals on DuckDB) ----
set.seed(8)
yr = data.frame(year = sample(1990:2020, 500, TRUE))
yr$cnt = rpois(500, exp(0.05 * (yr$year - 2000)))
fit = dbreg(cnt ~ year, data = yr, family = poisson, vcov = "hc1")
expect_equal(coef(fit), coef(glm(cnt ~ year, poisson, yr, control = glm_tight)), tolerance = tol, info = "integer regressor: poisson")
expect_equal(vcov(fit), vcov(dbreg(cnt ~ year, data = transform(yr, year = as.numeric(year)), family = poisson, vcov = "hc1")),
             tolerance = 1e-8, info = "integer regressor: poisson hc1 as double")

options(dbreg.glm_tol = NULL)
