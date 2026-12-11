

<!-- README.md is generated from README.qmd. Please edit that file -->

# dbreg

<!-- badges: start -->

<a href="https://CRAN.R-project.org/package=dbreg"><img src="https://www.r-pkg.org/badges/version/dbreg" class="img-fluid" alt="CRAN version"></a>
<a href="https://grantmcdermott.r-universe.dev"><img src="https://grantmcdermott.r-universe.dev/badges/dbreg" class="img-fluid" alt="R-universe version"></a>
<a href="https://github.com/grantmcdermott/dbreg/actions/workflows/R-CMD-check.yaml"><img src="https://github.com/grantmcdermott/dbreg/actions/workflows/R-CMD-check.yaml/badge.svg" class="img-fluid" alt="GitHub Actions"></a>
<a href="https://grantmcdermott.com/dbreg/index.html"><img src="https://img.shields.io/badge/docs-homepage-blue.svg" class="img-fluid" alt="Docs"></a>
<!-- badges: end -->

Fast regressions on database backends.

## What

**dbreg** is an R package that leverages the power of databases to run
regressions on very large datasets, which may not fit into R’s memory.
Various acceleration strategies allow for highly efficient computation,
while robust standard errors are computed from sufficient statistics.
Our default [DuckDB](https://duckdb.org/) backend provides a powerful,
embedded analytics engine to get users up and running with minimal
effort. Users can also specify alternative database backends, depending
on their computing needs and setup.

The **dbreg** R package is inspired by, and has similar aims to, the
[duckreg](https://github.com/py-econometrics/duckreg) Python package.
This implementation is backend agnostic and also offers some idiomatic,
R-focused features like a formula interface and “pretty” print methods.
But our long-term goal is that two packages should be aligned in terms
of core feature parity. We support various estimation strategies and
models, including OLS, IV/2SLS, GLMs, DiD, binsreg, etc.

## Install

**dbreg** can be installed from
[R-universe](https://grantmcdermott.r-universe.dev/).

``` r
install.packages(
   "dbreg",
   repos = c("https://grantmcdermott.r-universe.dev", getOption("repos"))
)
```

We plan to submit **dbreg** to CRAN in 2026Q4. See our
[TO-DO](https://github.com/grantmcdermott/dbreg/issues/5) list for an
idea of what still needs to be completed. Until then, please help us by
kicking the tyres and creating GitHub issues for both bug reports and
feature requests.

## Quickstart

### Small dataset

To get ourselves situated, we’ll first demonstrate by using an in-memory
R dataset.

``` r
library(dbreg)
library(fixest) # for data and comparison

data("trade", package = "fixest")

dbreg(Euros ~ dist_km | Destination + Origin, data = trade, vcov = 'hc1')
#> Compressed OLS estimation, Dep. Var.: Euros 
#> Observations.: 38,325 (original) | 210 (compressed) 
#> Standard Errors: Heteroskedasticity-robust 
#>         Estimate Std. Error t value  Pr(>|t|)    
#> dist_km -45709.8    1195.84 -38.224 < 2.2e-16 ***
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> RMSE: 124,221,786.3         Adj. R2: 0.215289
```

Behind the scenes, **dbreg** has compressed the original dataset down
from nearly 40,000 observations to only 210, before running the final
(weighted) regression on this much smaller data object. This compression
procedure trick follows [Wong *et al.*
(2021)](https://doi.org/10.48550/arXiv.2102.11297) and effectively
allows us to compute on a much lighter object, saving time and memory.
We can confirm that it still gives the same result as running
`fixest::feols` on the full dataset:

``` r
feols(Euros ~ dist_km | Destination + Origin, data = trade, vcov = 'hc1')
#> OLS estimation, Dep. Var.: Euros
#> Observations: 38,325
#> Fixed-effects: Destination: 15,  Origin: 15
#> Standard-errors: Heteroskedasticity-robust 
#>         Estimate Std. Error t value  Pr(>|t|)    
#> dist_km -45709.8    1195.84 -38.224 < 2.2e-16 ***
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> RMSE: 124,221,786.3     Adj. R2: 0.215289
#>                       Within R2: 0.025914
```

### Big dataset

For a more appropriate **dbreg** use-case, let’s run a regression on
some NYC taxi data. The dataset is about 180 million rows deep and takes
up 8.5 GB on disk, as a set of Parquet files. Rather than loading it
into R, we use the `path` argument to have DuckDB read the files
directly from disk.

``` r
dbreg(
   tip_amount ~ fare_amount + passenger_count | month + vendor_name,
   path = "read_parquet('nyc-taxi/**/*.parquet')", ## path to hive-partitioned dataset
   vcov = "hc1",
   verbose = TRUE ## optional (print info about the estimation strategy)
)
#> [dbreg] Auto strategy:
#>         - data has 178,544,324 rows with 2 FE (24 unique groups)
#>         - compression ratio (0.00) satisfies threshold (0.6)
#>         - decision: compress
#> [dbreg] Executing compress strategy SQL
#> Compressed OLS estimation, Dep. Var.: tip_amount 
#> Observations.: 178,544,324 (original) | 70,782 (compressed) 
#> Standard Errors: Heteroskedasticity-robust 
#>                  Estimate Std. Error  t value  Pr(>|t|)    
#> fare_amount      0.106744   0.000068 1564.742 < 2.2e-16 ***
#> passenger_count -0.029086   0.000106 -273.866 < 2.2e-16 ***
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> RMSE: 1.7                 Adj. R2: 0.243549
```

Note the size of the original dataset, which is nearly 180 million rows,
versus the compressed dataset, which is down to only 70k. On my laptop
(M4 MacBook Pro) this regression completes in **\<2 seconds**… and that
includes the time it took to determine an optimal estimation strategy,
as well as read the data from disk!

## Learn more

The [website](https://grantmcdermott.com/dbreg/) has a series of
vignettes:

- [Get started](https://grantmcdermott.com/dbreg/vignettes/intro.html):
  the shortcuts behind **dbreg**, from the normal equations to
  compression, and the full NYC taxi example with persistent databases
  and supported backends.
- [Panel models](https://grantmcdermott.com/dbreg/vignettes/panel.html):
  fixed effects, acceleration strategies, standard errors, and event
  studies with **fixest**-style `i()` terms.
- [Generalized linear
  models](https://grantmcdermott.com/dbreg/vignettes/glm.html): logit
  and Poisson, with fixed effects.
- [Instrumental
  variables](https://grantmcdermott.com/dbreg/vignettes/iv.html):
  two-stage least squares with `dbivreg()`.
- [Binned scatter
  plots](https://grantmcdermott.com/dbreg/vignettes/binscatter.html):
  binscatters on database backends with `dbbinsreg()`.
- [Regression tables and
  plots](https://grantmcdermott.com/dbreg/vignettes/tables.html):
  presenting results with `tidy()`, `glance()` and **modelsummary**.
- [Databases &
  backends](https://grantmcdermott.com/dbreg/vignettes/backends.html):
  connecting to database servers, Spark/Databricks, Athena and BigQuery,
  and using **dbplyr**.
- [Benchmarks](https://grantmcdermott.com/dbreg/vignettes/benchmarks.html):
  the acceleration strategies against each other and against **fixest**.

## Acknowledgements

**dbreg** is indebted to the following open-source projects:

- [duckreg](https://github.com/py-econometrics/duckreg) ([Lal *et al.*,
  2024](https://arxiv.org/abs/2410.09952)). The original Python package
  that inspired this R implementation.
- [etwfe](https://grantmcdermott.com/etwfe/) (McDermott). A prior R
  implementation that employs compression-based estimation (albeit in a
  narrower context).
- [fixest](https://lrberge.github.io/fixest/) ([Bergé *et al*,
  2026](https://doi.org/10.48550/arXiv.2601.21749)). For its elegant
  formula syntax and user API, which we deliberately try to emulate
  alongside its performance philosophy.
- [DBI](https://dbi.r-dbi.org/) (R-SIG-DB, Wickham & Müller). The R
  database interface layer, which handles all of our SQL parsing and
  backend connectivity under the hood.
- [DuckDB](https://duckdb.org/) (Mühleisen & Raasveldt). The amazingly
  powerful embedded analytics engine, which powers all of our default
  operations.

We also build on the following theory papers:

- [Arkhangelsky & Imbens (2024)](https://doi.org/10.1093/restud/rdad089)
- [Mundlak (1978)](https://doi.org/10.2307/1913646)
- [Wong *et al.* (2021)](https://doi.org/10.48550/arXiv.2102.11297)
