## Submission

This is the first CRAN submission of **dbreg**.

## Test environments

- Local: Arch Linux, R 4.6.2
- GitHub Actions: Ubuntu, macOS and Windows (R release)
- win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 1 note

- New submission.

## Notes

- Tests and examples use DuckDB, limited to two threads under
  `_R_CHECK_LIMIT_CORES_`.
- Comparisons against **fixest** in the tests are skipped when it is not
  installed.
