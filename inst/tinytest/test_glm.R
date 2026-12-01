library(dbreg)
library(fixest)

# GLMs by IRLS (R/glm.R). References: glm() without FE, and feglm() with
# tight tolerances and dbreg's conventions: perfect-fit FE levels dropped,
# ssc(K.fixef = "full"), and no small sample correction for iid (as glm()).
tol = 1e-7
tight = list(glm.tol = 3e-13, glm.iter = 100, fixef.tol = 1e-11, fixef.iter = 1e5, fixef.rm = "perfect_fit")
glm_tight = glm.control(epsilon = 1e-14, maxit = 100)
ssc_full = ssc(K.fixef = "full")
ssc_iid = ssc(K.adj = FALSE, K.fixef = "full")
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
  ref = suppressMessages(do.call(feglm, c(list(fml, data, family = family), tight, feglm_args)))
  expect_equal(sort(names(coef(fit))), sort(names(coef(ref))), info = paste(info, "(names)"))
  b = coef(ref)[names(coef(fit))]
  expect_equal(coef(fit), b, tolerance = tolerance, info = paste(info, "(coef)"))
  expect_equal(c(vcov(fit)), c(vcov(ref)[names(b), names(b)]), tolerance = tolerance, info = paste(info, "(vcov)"))
  expect_equal(fit[["nobs_orig"]], nobs(ref), info = paste(info, "(nobs)"))
  invisible(fit)
}

## No FE: glm() ----
fit = dbreg(cnt ~ x1 + x2 + f, data = dat, family = poisson)
ref = glm(cnt ~ x1 + x2 + f, poisson, dat, control = glm_tight)
expect_equal(coef(fit), coef(ref), tolerance = tol, info = "poisson (coef)")
expect_equal(vcov(fit), vcov(ref), tolerance = tol, check.attributes = FALSE, info = "poisson (vcov)")
expect_equal(fit[["deviance"]], deviance(ref), tolerance = tol, info = "poisson (deviance)")
expect_equal(gof(fit), c(deviance = fit[["deviance"]]), info = "gof() is the deviance")
expect_equal(fit[["strategy"]], "moments")
expect_stdout(print(fit), "GLM \\(poisson\\)", info = "print")

fit = dbreg(bin ~ x1 + x2, data = dat, family = "binomial", weights = "w")
ref = suppressWarnings(glm(bin ~ x1 + x2, binomial, dat, weights = w, control = glm_tight))
expect_equal(coef(fit), coef(ref), tolerance = tol, info = "weighted logit (coef)")
expect_equal(vcov(fit), vcov(ref), tolerance = tol, check.attributes = FALSE, info = "weighted logit (vcov)")
expect_equal(fit[["deviance"]], deviance(ref), tolerance = tol, info = "weighted logit (deviance)")

# quasi families: iid scaled by the Pearson dispersion
for (fam in c("quasipoisson", "quasibinomial")) {
  y = if (fam == "quasipoisson") "cnt" else "bin"
  fml = reformulate(c("x1", "x2", "f"), y)
  fit = dbreg(fml, data = dat, family = fam)
  ref = glm(fml, fam, dat, control = glm_tight)
  expect_equal(coef(fit), coef(ref), tolerance = tol, info = paste(fam, "(coef)"))
  expect_equal(vcov(fit), vcov(ref), tolerance = tol, check.attributes = FALSE, info = paste(fam, "(vcov)"))
}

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
fit = check(cnt ~ x1 + x2 | fe1, poisson(), "poisson 1 FE", feglm_args = list(ssc = ssc_iid))
expect_equal(fit[["strategy"]], "demean")
expect_true(fit[["nobs_orig"]] < n, info = "perfect-fit levels dropped")
check(cnt ~ x1 + x2 + f | fe1, poisson(), "poisson 1 FE hc1", list(vcov = "hc1"), list(vcov = "hetero"))
check(cnt ~ x1 + x2 | fe1 + fe2, poisson(), "poisson 2 FE", feglm_args = list(ssc = ssc_iid))
check(cnt ~ x1 + x2 | fe1_chr + fe2, poisson(), "poisson 2 FE, character keys", feglm_args = list(ssc = ssc_iid))
check(cnt ~ x1 + x2 | fe1 + fe2 + fe3, poisson(), "poisson 3 FE, weights, cluster",
      list(vcov = ~cl, weights = "w"), list(vcov = ~cl, weights = ~w))
check(cnt ~ x1 + x2 | fe1 + fe2 + fe3, poisson(), "poisson 3 FE, cluster, nested ssc",
      list(vcov = ~cl, ssc = "nested"), list(vcov = ~cl, ssc = ssc(K.fixef = "nested")))
check(cnt ~ x1 + x2 | fe1, "quasipoisson", "quasipoisson 1 FE", feglm_args = list(ssc = ssc_iid))
check(cnt ~ x2 + i(fe3, x1, ref = 1) | fe1, poisson(), "i() with FE", feglm_args = list(ssc = ssc_iid))
check(bin ~ x1 + x2 | fe2, binomial(), "logit 1 FE", feglm_args = list(ssc = ssc_iid))
check(bin ~ x1 + x2 | fe1 + fe2, binomial(), "logit 2 FE, clustered by an FE", list(vcov = ~fe2), list(vcov = ~fe2))
check(bin ~ x1 + x2 + f | fe1 + fe2, binomial(), "logit 2 FE hc1", list(vcov = "hc1"), list(vcov = "hetero"))

# perfect fit that appears only once other rows are dropped: fe1 level 150
# is all one after the all-zero level fe2 == 2 goes
d2 = dat
d2$fe2[which(d2$fe1 == 150)[1:2]] = 2
d2$bin[d2$fe2 == 2] = 0
d2$bin[d2$fe1 == 150 & d2$fe2 != 2] = 1
fit = check(bin ~ x1 + x2 | fe1 + fe2, binomial(), "perfect fit in a second round", feglm_args = list(ssc = ssc_iid), data = d2)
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
check(cnt ~ x1 | worker + firm, poisson(), "low mobility, cluster", list(vcov = ~firm), list(vcov = ~firm), data = pan)
check(cnt ~ x1 | worker + firm + year, poisson(), "low mobility, 3 FE", feglm_args = list(ssc = ssc_iid), data = pan)

## Non-canonical links: probit and cloglog ----
# (IRLS is Fisher scoring for these links and converges linearly, so with FE
# both fits stop about 1e-7 from the optimum: tolerance 1e-6)
tol_nc = 1e-6
for (link in c("probit", "cloglog")) {
  fit = dbreg(bin ~ x1 + x2, data = dat, family = binomial(link), weights = "w")
  ref = suppressWarnings(glm(bin ~ x1 + x2, binomial(link), dat, weights = w, control = glm_tight))
  expect_equal(coef(fit), coef(ref), tolerance = tol, info = paste(link, "weighted (coef)"))
  expect_equal(vcov(fit), vcov(ref), tolerance = tol, check.attributes = FALSE, info = paste(link, "weighted (vcov)"))
  expect_equal(fit[["deviance"]], deviance(ref), tolerance = tol, info = paste(link, "weighted (deviance)"))
  check(bin ~ x1 + x2 + f | fe2, binomial(link), paste(link, "1 FE hc1"), list(vcov = "hc1"), list(vcov = "hetero"), tolerance = tol_nc)
  check(bin ~ x1 + x2 | fe1 + fe2, binomial(link), paste(link, "2 FE, cluster"), list(vcov = ~cl), list(vcov = ~cl), tolerance = tol_nc)
}
fit = dbreg(bin ~ x1 + x2 + f, data = dat, family = quasibinomial("probit"))
ref = glm(bin ~ x1 + x2 + f, quasibinomial("probit"), dat, control = glm_tight)
expect_equal(vcov(fit), vcov(ref), tolerance = tol, check.attributes = FALSE, info = "quasibinomial probit (vcov)")

## Step halving ----
# A heavy-tailed regressor: full steps raise the deviance at the second and
# third iterations, which are halved (with the FE values of the states)
set.seed(10)
nh = 1500L
dh = data.frame(x1 = rt(nh, 2), fe1 = sample.int(60, nh, TRUE), fe2 = sample.int(15, nh, TRUE))
dh$cnt = rpois(nh, exp(pmin(1.2 * dh$x1 + rnorm(60)[dh$fe1], 8)))
check(cnt ~ x1 | fe1 + fe2, poisson(), "step halving", feglm_args = list(ssc = ssc_iid), data = dh)
expect_message(
  dbreg(cnt ~ x1 | fe1 + fe2, data = dh, family = poisson, verbose = TRUE),
  "iteration [2-9]: .* step halvings", info = "step halving after the first iteration"
)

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

## Convergence ----
op = options(dbreg.glm_max_iter = 1)
expect_warning(dbreg(cnt ~ x1, data = dat, family = poisson), "did not converge", info = "non-convergence warning")
options(op)

## Errors ----
expect_error(dbreg(cnt ~ x1, data = dat, family = Gamma), "Supported families", info = "unsupported family")
expect_error(dbreg(cnt ~ x1, data = dat, family = binomial), "between 0 and 1", info = "binomial outcome")
expect_error(dbreg(x1 ~ x2, data = dat, family = poisson), "non-negative", info = "poisson outcome")
expect_error(dbreg(cnt ~ x1, data = dat, family = poisson, strategy = "compress"), "strategy", info = "compress")
expect_error(dbreg(cnt ~ x1 | fe1, data = dat, family = poisson, strategy = "mundlak"), "strategy", info = "mundlak")
expect_error(dbreg(cnt ~ x1, data = dat, family = poisson, sql_only = TRUE), "sql_only", info = "sql_only")
expect_error(predict(dbreg(cnt ~ x1, data = dat, family = poisson), newdata = dat), "GLMs", info = "predict")

options(dbreg.glm_tol = NULL)
