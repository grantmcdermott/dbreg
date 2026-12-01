# Cross-backend tests

`compose.yml` starts one container per database dbreg supports, plus an R
runner image with the client drivers (RPostgres, RMariaDB, odbc with the
Microsoft SQL Server and Simba Spark drivers, RSQLite, duckdb).
`inst/tinytest/test_backends.R` fits the same models on each backend and
checks them against fixest.

| Backend    | Container                         | R driver                         |
|------------|-----------------------------------|----------------------------------|
| DuckDB     | (in process)                      | duckdb                           |
| SQLite     | (in process)                      | RSQLite                          |
| PostgreSQL | `postgres:17`                     | RPostgres                        |
| MySQL      | `mysql:8.4`                       | RMariaDB                         |
| MariaDB    | `mariadb:11`                      | RMariaDB                         |
| SQL Server | `mssql/server:2022` (x86_64 only) | odbc + ODBC Driver 18            |
| Spark      | `apache/spark:4.0.1` Thrift server | odbc + Simba Spark (as Databricks) |

Databricks itself can't run locally. The Spark container talks through the
same ODBC driver that `odbc::databricks()` uses, but open-source Spark lacks
some Databricks SQL (e.g. `CREATE TEMPORARY TABLE ... AS`), so test against a
real workspace before you rely on a Spark result.

## Usage

```bash
make test-backends                                   # everything, inside Docker
DBREG_TEST_BACKENDS=postgres,spark make test-backends  # a subset
make backends-down
```

Or run R on the host against the published ports (you need the drivers
installed locally):

```bash
make backends-up
DBREG_TEST_BACKENDS=postgres,mysql Rscript -e 'pkgload::load_all(); tinytest::run_test_file("inst/tinytest/test_backends.R")'
```

To debug interactively:

```r
pkgload::load_all()
source("inst/tinytest/backends.R")
con = backend_connect("postgres")
```

`test_backends.R` exits early unless `DBREG_TEST_BACKENDS` is set, so CI and
`make test` skip it.
