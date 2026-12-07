## Submission

This is an update of rtrees (2.0.2 -> 2.1.0): faster grafting and
`add_root_info()`, corrected family basal nodes, an updated classification
table, and several bug fixes (see NEWS.md). It requires megatrees >= 1.0.4,
which is now on CRAN.

## Test environments

- macOS 27.0.1 (local, aarch64), R 4.6.0

## R CMD check results

0 errors | 0 warnings | 0 notes

Tests that download mega-trees from GitHub are skipped on CRAN.

## Reverse dependencies

megatrees (Suggests: rtrees). Its tests that use rtrees were run against this
version and pass; they are skipped on CRAN.
