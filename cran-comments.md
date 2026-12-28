## Release summary

This update corrects errors in version 0.2.1 that could lead to wrong test results (see NEWS.md) and adds a function to test standard deviations against scale limits.

## Test environments

- local macOS 26.7 (arm64), R 4.6.1, `R CMD check --as-cran`
- GitHub Actions ubuntu-latest, R-devel (2026-12-25 r91158)
- GitHub Actions ubuntu-latest, R 4.6.2 and R 4.5.3
- GitHub Actions windows-latest, R-devel (2026-12-26 r91163 ucrt) and R 4.6.2
- GitHub Actions macos-latest, R 4.6.2

## R CMD check results

0 errors | 0 warnings | 0 notes on GitHub Actions

The local check gives one note because HTML validation is skipped (the installed 'tidy' is too old).

## Reverse dependencies

There are no reverse dependencies on CRAN.
