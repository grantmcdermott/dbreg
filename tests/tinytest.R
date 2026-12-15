
if ( requireNamespace("tinytest", quietly=TRUE) ){
  # (two threads, as CRAN's check machines allow, and DuckDB's files in the
  # temporary directory, not the home directory)
  op = options(dbreg.verbose = FALSE, dbreg.threads = 2, duckdb.home = tempdir())
  tinytest::test_package("dbreg")
  options(op)
}

