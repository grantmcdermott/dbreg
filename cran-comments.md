## Submission

This is the first CRAN submission of **dbreg**.

## Test environments

- Local: Arch Linux, R 4.6.2 (`R CMD check --as-cran`, and with
  `_R_CHECK_DEPENDS_ONLY_=true`)
- GitHub Actions: Ubuntu and Windows (R release)

## R CMD check results

0 errors | 0 warnings | 1 note

- New submission.

## Notes

- Tests limit DuckDB to two threads (`options(dbreg.threads = 2)` in
  `tests/tinytest.R`) and keep its files in `tempdir()`.
- Tests comparing against **fixest** and other suggested packages are
  skipped when those are not installed.
