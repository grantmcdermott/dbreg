library(dbreg)
library(fixest)

# Direct FE solver (R/fe_solver.R): the default for strategy = "demean" on
# DuckDB when the FE can't be demeaned analytically. References: feols() with
# dbreg's conventions (fixef.rm = "none", ssc(K.fixef = "full")).
ssc_full = ssc(K.fixef = "full")
tol = 1e-8
# "moments": an error of the direct solver fails the test instead of falling
# back to alternating projections silently
old_solver = options(dbreg.ap_solver = "moments")

set.seed(7)
n = 3000L
dat = data.frame(
  fe1 = sample.int(150, n, TRUE), fe2 = sample.int(40, n, TRUE), fe3 = sample.int(6, n, TRUE),
  fe4 = sample(c("a", "b", "c", "d", "e"), n, TRUE), # character keys
  x1 = rnorm(n), x2 = rnorm(n), g = sample(letters[1:4], n, TRUE), w = runif(n, 0.2, 2)
)
dat$cl = dat$fe2 %% 12 # fe2 nested in the clusters
dat$cl2 = sample.int(30, n, TRUE)
dat$y = 0.5 * dat$x1 - dat$x2 + sin(dat$fe1) + cos(dat$fe2) + dat$fe3 / 5 + (dat$g == "b") + rnorm(n)
dat = dat[-sample.int(n, 300), ] # unbalanced

check = function(fml, info, data = dat, dbreg_args = list(), feols_args = list()) {
  fit = do.call(dbreg, c(list(fml, data = data, strategy = "demean"), dbreg_args))
  if (is.null(feols_args[["ssc"]])) feols_args[["ssc"]] = ssc_full
  ref = suppressMessages(do.call(feols, c(list(fml, data, fixef.rm = "none"), feols_args)))
  b = coef(ref)[names(coef(fit))]
  expect_equal(coef(fit), b, tolerance = tol, info = paste(info, "(coef)"))
  expect_equal(c(vcov(fit)), c(vcov(ref)[names(b), names(b)]), tolerance = tol, info = paste(info, "(vcov)"))
  invisible(fit)
}

## Uses the direct solver ----
expect_message(
  dbreg(y ~ x1 | fe1 + fe2, data = dat, strategy = "demean", verbose = TRUE),
  "Direct FE solver", info = "unbalanced two-way FE use the direct solver"
)

## Against fixest ----
check(y ~ x1 + x2 | fe1 + fe2, "two-way iid", dbreg_args = list(vcov = "iid"), feols_args = list(vcov = "iid"))
check(y ~ x1 + x2 | fe1 + fe2, "two-way weighted",
      dbreg_args = list(weights = "w", vcov = "iid"), feols_args = list(weights = ~w, vcov = "iid"))
check(y ~ x1 + x2 | fe1 + fe2 + fe3, "three-way", dbreg_args = list(vcov = "iid"), feols_args = list(vcov = "iid"))
check(y ~ x1 + x2 | fe1 + fe2 + fe3 + fe4, "four-way, character keys",
      dbreg_args = list(weights = "w", vcov = "iid"), feols_args = list(weights = ~w, vcov = "iid"))
check(y ~ x1 + x2 | fe1 + fe2, "hc1", dbreg_args = list(vcov = "hc1"), feols_args = list(vcov = "hetero"))
check(y ~ x1 + x2 | fe1 + fe2 + fe3, "weighted three-way hc1",
      dbreg_args = list(weights = "w", vcov = "hc1"), feols_args = list(weights = ~w, vcov = "hetero"))
check(y ~ x1 + x2 | fe1 + fe2, "cluster, crossing", dbreg_args = list(vcov = ~cl2), feols_args = list(vcov = ~cl2))
check(y ~ x1 + x2 | fe1 + fe2, "cluster, fe2 nested", dbreg_args = list(vcov = ~cl), feols_args = list(vcov = ~cl))
check(y ~ x1 + x2 | fe1 + fe2, "cluster on an FE", dbreg_args = list(vcov = ~fe2), feols_args = list(vcov = ~fe2))
check(y ~ x1 + x2 | fe1 + fe2, "cluster, ssc nested",
      dbreg_args = list(vcov = ~cl, ssc = "nested"), feols_args = list(vcov = ~cl, ssc = ssc(K.fixef = "nested")))
check(y ~ x1 * g | fe1 + fe2, "factor and interaction", dbreg_args = list(vcov = "iid"), feols_args = list(vcov = "iid"))
check(y ~ x1 + fe3 | fe1 + fe2, "cluster identifier also a regressor",
      dbreg_args = list(vcov = ~fe3), feols_args = list(vcov = ~fe3))

# FE identifier also a regressor: absorbed (collinear), not an SQL error
fit = dbreg(y ~ x1 + fe1 | fe1 + fe2, data = dat, strategy = "demean")
ref = suppressMessages(feols(y ~ x1 + fe1 | fe1 + fe2, dat, fixef.rm = "none", ssc = ssc_full, vcov = "iid"))
expect_equal(coef(fit)[["x1"]], coef(ref)[["x1"]], tolerance = tol, info = "FE var in RHS")

# A column named like an internal one is not confused with it
dat$`__z0` = dat$cl2
dat$dbreg_fes_z0 = dat$cl2
fit = dbreg(y ~ x1 + x2 | fe1 + fe2, data = dat, strategy = "demean", vcov = ~dbreg_fes_z0)
ref = feols(y ~ x1 + x2 | fe1 + fe2, dat, vcov = ~cl2, fixef.rm = "none", ssc = ssc_full)
expect_equal(coef(fit), coef(ref), tolerance = tol, info = "cluster column named like an internal one")
expect_equal(c(vcov(fit)), c(vcov(ref)), tolerance = tol)

# A regressor constant within the eliminated FE: absorbed (collinear), not a
# failed solve (its reduced right-hand side is rounding noise)
dat$zi = rnorm(200)[dat$fe1 %% 200 + 1]
fit = dbreg(y ~ x1 + x2 + zi | fe1 + fe2, data = dat, strategy = "demean")
ref = feols(y ~ x1 + x2 | fe1 + fe2, dat, fixef.rm = "none", ssc = ssc_full, vcov = "iid")
expect_equal(coef(fit)[c("x1", "x2")], coef(ref), tolerance = tol, info = "regressor absorbed by FE 1")
expect_equal(fit$collin.var, "zi", info = "regressor absorbed by FE 1 is dropped")

# A regressor absorbed by a combination of the FE: demeaned to rounding noise,
# dropped by absorbed_regressors() (the solver frame reports ap_tol = 0)
dat$zc = rnorm(150)[dat$fe1] + rnorm(40)[dat$fe2]
fit = dbreg(y ~ x1 + x2 + zc | fe1 + fe2, data = dat, strategy = "demean")
expect_equal(fit$collin.var, "zc", info = "regressor absorbed by two FE is dropped")
expect_equal(coef(fit)[c("x1", "x2")], coef(ref), tolerance = tol, info = "regressor absorbed by two FE (coef)")

# Invariant to large constant offsets (FE absorb them): without centering, the
# offset swamps the residual scale and the solve stops early (rel. error 6e-7
# here). The offset stays below ~4e9 x the within sd of x1, above which
# absorbed_regressors() judges x1 absorbed.
off = dat
off$y = off$y + 2e9
off$x1 = off$x1 + 2e9
fml = y ~ x1 | fe1 + fe2 + fe3
expect_equal(
  coef(dbreg(fml, data = off, strategy = "demean")), coef(dbreg(fml, data = dat, strategy = "demean")),
  tolerance = 1e-7, info = "offset invariance"
)

## Hard graphs ----
# Weak mobility: workers who rarely change firms, plus years (3 FE). fixest's
# default fixef.tol = 1e-6 leaves errors near 1e-7 in its robust SEs on such
# graphs: the reference is tightened.
tight = list(fixef.tol = 1e-11, fixef.iter = 1e5)
set.seed(11)
nw = 800L
panel = data.frame(worker = rep(seq_len(nw), each = 8L), year = rep(1:8, nw))
firm = sample.int(60, nw, TRUE)
panel$firm = NA_integer_
for (t in 1:8) {
  if (t > 1) {
    mv = runif(nw) < 0.03
    firm[mv] = sample.int(60, sum(mv), TRUE)
  }
  panel$firm[panel$year == t] = firm
}
panel$x1 = rnorm(nrow(panel))
panel$y = panel$x1 + rnorm(nw)[panel$worker] + rnorm(60)[panel$firm] + panel$year / 10 + rnorm(nrow(panel))
panel = panel[-sample.int(nrow(panel), 500), ]
check(y ~ x1 | worker + firm, "weak mobility", data = panel, dbreg_args = list(vcov = ~firm), feols_args = c(list(vcov = ~firm), tight))
check(y ~ x1 | worker + firm + year, "weak mobility, 3 FE", data = panel,
      dbreg_args = list(vcov = "hc1"), feols_args = c(list(vcov = "hetero"), tight))

# Nested FE (fe_n within fe1) and FE assigned round robin: singular systems
dat$fe_n = dat$fe1 %/% 3
check(y ~ x1 + x2 | fe1 + fe_n + fe2, "nested FE", dbreg_args = list(vcov = "iid"), feols_args = list(vcov = "iid"))
rr = data.frame(id = rep(1:300, each = 6), t = rep(1:6, 300))
rr$grade = (rr$id + rr$t) %% 6 # round robin: grade determined by id and t
rr$x1 = rnorm(nrow(rr))
rr$y = rr$x1 + rnorm(300)[rr$id] + rr$t / 5 + rr$grade / 3 + rnorm(nrow(rr))
check(y ~ x1 | id + t + grade, "round robin", data = rr, dbreg_args = list(vcov = "iid"), feols_args = list(vcov = "iid"))

# Zero weights: rows kept (as in the other strategies) but without weight
dat$w0 = dat$w
dat$w0[1:50] = 0
fit = dbreg(y ~ x1 + x2 | fe1 + fe2, data = dat, weights = "w0", strategy = "demean")
ref = feols(y ~ x1 + x2 | fe1 + fe2, dat, weights = ~w0, fixef.rm = "none", vcov = "iid")
expect_equal(coef(fit), coef(ref), tolerance = tol, info = "zero weights (coef)")

## Same results as alternating projections ----
old = options(dbreg.ap_tol = 1e-13, dbreg.ap_max_iter = 5000L)
for (v in list("iid", "hc1", ~cl2)) {
  a = dbreg(y ~ x1 + x2 | fe1 + fe2 + fe3, data = dat, weights = "w", strategy = "demean", vcov = v)
  options(dbreg.ap_solver = "iterative")
  b = dbreg(y ~ x1 + x2 | fe1 + fe2 + fe3, data = dat, weights = "w", strategy = "demean", vcov = v)
  options(dbreg.ap_solver = "moments")
  expect_equal(a$coeftable, b$coeftable, tolerance = 1e-7, info = paste("direct = AP:", format(v)))
  expect_equal(a$df_residual, b$df_residual)
  expect_equal(attr(a$vcov, "rss"), attr(b$vcov, "rss"), tolerance = 1e-9)
  expect_equal(attr(a$vcov, "tss"), attr(b$vcov, "tss"), tolerance = 1e-9)
}
options(old)

## IV (dbivreg uses the same frame) ----
dat$z = dat$x1 + rnorm(nrow(dat))
dat$d = 0.5 * dat$z + rnorm(nrow(dat))
dat$y2 = dat$y + dat$d
fit = dbivreg(y2 ~ x2 | fe1 + fe2 | d ~ z, data = dat, vcov = ~cl2)
ref = feols(y2 ~ x2 | fe1 + fe2 | d ~ z, dat, vcov = ~cl2, fixef.rm = "none", ssc = ssc_full)
# (fixest names the instrumented coefficient fit_d)
expect_equal(unname(coef(fit)[c("d", "x2")]), unname(coef(ref)[c("fit_d", "x2")]), tolerance = tol, info = "IV (coef)")
expect_equal(unname(sqrt(diag(vcov(fit)))[c("d", "x2")]), unname(se(ref)[c("fit_d", "x2")]), tolerance = 1e-6,
             info = "IV (se)")

## Options, fallback and cleanup ----
old = options(dbreg.ap_solver = "iterative")
expect_message(dbreg(y ~ x1 | fe1 + fe2, data = dat, strategy = "demean", verbose = TRUE),
               "alternating projections", info = "iterative forces AP")
options(dbreg.ap_solver = "newton")
expect_error(dbreg(y ~ x1 | fe1 + fe2, data = dat, strategy = "demean"), "dbreg.ap_solver must be")
options(dbreg.ap_solver = "moments")

con = DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "dat", dat)
fit = dbreg(y ~ x1 + x2 | fe1 + fe2 + fe3, conn = con, table = "dat", strategy = "demean", vcov = "hc1")
expect_equal(DBI::dbListTables(con), "dat", info = "solver tables dropped")

# Cap on the crosstab rows read into R (remote backends under "auto",
# dbreg.fe_max_crosstab): bound before any crosstab, then the counted crosstabs
cap_inputs = list(conn = con, fe = c("fe1", "fe2", "fe3"), yvar = "y", weights = NULL, cluster_var = NULL,
                  verbose = FALSE, from_statement = "FROM dat")
for (cap in c(100, 1000)) {
  expect_error(
    dbreg:::build_fe_solver_frame(cap_inputs, "x1", "x1", max_collect = cap),
    "dbreg.fe_max_crosstab", class = "dbreg_fe_unsolved", info = paste("cap", cap)
  )
  expect_equal(DBI::dbListTables(con), "dat", info = paste("tables dropped after the cap", cap))
}
frame = dbreg:::build_fe_solver_frame(cap_inputs, "x1", "x1", max_collect = 1e6)
expect_true(is.function(frame[["cleanup"]]), info = "under the cap: solved")
frame[["cleanup"]]()

# The cap counts the rows read, not the product of the level counts: fb and
# fc move together, so their crosstab has 12 rows where the product is 144
set.seed(3)
fb = sample.int(12, 300, TRUE)
sparse = data.frame(fa = sample.int(15, 300, TRUE), fb = fb, fc = (fb %% 12L) + 1L, fd = sample.int(3, 300, TRUE), x1 = rnorm(300))
sparse$y = sparse$x1 + rnorm(300)
DBI::dbWriteTable(con, "sparse", sparse)
fes = c("fa", "fb", "fc", "fd")
n_read = sum(apply(utils::combn(fes, 2), 2, function(pair) nrow(unique(sparse[pair]))))
cap_inputs[["fe"]] = fes
cap_inputs[["from_statement"]] = "FROM sparse"
for (cap in n_read + c(0, 100)) {
  frame = dbreg:::build_fe_solver_frame(cap_inputs, "x1", "x1", max_collect = cap)
  expect_true(is.function(frame[["cleanup"]]), info = paste("sparse crosstab under the cap: solved,", cap - n_read, "rows to spare"))
  frame[["cleanup"]]()
}
expect_error(
  dbreg:::build_fe_solver_frame(cap_inputs, "x1", "x1", max_collect = n_read - 1),
  "dbreg.fe_max_crosstab", class = "dbreg_fe_unsolved", info = "sparse crosstab one row above the cap"
)

# The uploaded FE values: one row per dbreg_idx = 1, ..., m
DBI::dbExecute(con, "CREATE TEMPORARY TABLE g_sent AS SELECT * FROM (VALUES (1), (2), (3), (4)) t(dbreg_idx)")
DBI::dbExecute(con, "CREATE TEMPORARY TABLE g_repeated AS SELECT * FROM (VALUES (1), (1), (3), (3)) t(dbreg_idx)")
expect_true(dbreg:::fe_values_stored(con, "g_sent", 4), info = "stored as sent")
expect_false(dbreg:::fe_values_stored(con, "g_repeated", 4), info = "repeated rows (the Databricks ODBC driver, batched inserts)")
expect_false(dbreg:::fe_values_stored(con, "g_sent", 5), info = "missing rows")
DBI::dbDisconnect(con, shutdown = TRUE)

# An error on an untested backend: "auto" warns with a report and falls back
# to AP, "moments" errors with the report, a tested backend re-raises it.
# (DuckDB stands in for an untested backend, with a failing solver)
ns = asNamespace("dbreg")
swap = function(name, value) {
  old = get(name, envir = ns)
  unlockBinding(name, ns)
  assign(name, value, envir = ns)
  lockBinding(name, ns)
  old
}
old_tested = swap("fe_solver_tested_backends", character(0))
old_frame = swap("build_fe_solver_frame", function(...) stop("syntax error at or near \"TEMPORARY\""))
options(dbreg.ap_solver = "auto")
expect_warning(
  fit <- dbreg(y ~ x1 | fe1 + fe2 + fe3, data = dat, strategy = "demean"),
  "github.com/grantmcdermott/dbreg/issues", info = "untested backend: report"
)
ref = feols(y ~ x1 | fe1 + fe2 + fe3, dat, fixef.rm = "none", vcov = "iid")
expect_equal(coef(fit), coef(ref), tolerance = 1e-6, info = "untested backend: AP fallback")
options(dbreg.ap_solver = "moments")
expect_error(dbreg(y ~ x1 | fe1 + fe2 + fe3, data = dat, strategy = "demean"), "not yet tested on",
             info = "untested backend, moments: error with the report")
swap("fe_solver_tested_backends", old_tested)
options(dbreg.ap_solver = "auto")
expect_error(dbreg(y ~ x1 | fe1 + fe2 + fe3, data = dat, strategy = "demean"), "^syntax error",
             info = "tested backend: re-raised as is")
swap("build_fe_solver_frame", old_frame)

# A driver that stores other rows than the ones sent: caught before the rows
# are joined to the data ("auto" falls back to AP, "moments" errors)
old_write = swap("dialect_write_temp_table", function(backend, conn, name, data, ...) {
  data[["dbreg_idx"]][2L] = 1L
  DBI::dbWriteTable(conn, name, data, temporary = TRUE)
})
expect_message(
  fit <- dbreg(y ~ x1 | fe1 + fe2 + fe3, data = dat, strategy = "demean"),
  "did not store the solved FE values", info = "miswritten upload: reported"
)
expect_equal(coef(fit), coef(ref), tolerance = 1e-6, info = "miswritten upload: AP fallback")
options(dbreg.ap_solver = "moments")
expect_error(dbreg(y ~ x1 | fe1 + fe2 + fe3, data = dat, strategy = "demean"), "did not store the solved FE values",
             info = "miswritten upload, moments: error")
swap("dialect_write_temp_table", old_write)

# The reduced solve: a tiny two-way design, matrix-free and with S formed
# (cost_form reached at once when there are few rows), against the full
# system's residual
N1 = Matrix::sparseMatrix(i = c(1, 1, 2, 2, 3), j = c(1, 2, 2, 3, 3), x = c(2, 1, 1, 3, 2), dims = c(3, 3))
n1 = Matrix::rowSums(N1)
d = Matrix::colSums(N1)
O = Matrix::sparseMatrix(i = integer(0), j = integer(0), x = numeric(0), dims = c(3, 3))
r = matrix(c(1, -2, 1.5), 3)
r = r - mean(r) # (consistent: orthogonal to the constant)
diagS = d - Matrix::colSums(N1^2 / n1)
sol = dbreg:::fe_solve_reduced(N1, n1, O, d, diagS, keep = 2:3, r = r)
expect_equal(sol$x[1, 1], 0, info = "reference level set to 0")
expect_true(max(abs(dbreg:::fe_apply_s(N1, n1, O, d, sol$x) - r)) < 1e-12, info = "reduced solve, reference level")

options(old_solver)
