## Resubmission
This is a resubmission. The incoming pre-tests failed on Debian because one
test assumed the spherical form of `+proj=eqc`, which PROJ >= 9.8 computes on
the ellipsoid. The test now uses the spherical form explicitly, and we checked
the values against PROJ 9.9.0; the package code is unchanged.

## Submission
This is an update of crstools (currently 1.0.0 on CRAN) to version 1.2.0. It
adds new functions to georeference points and assess transformations, and
fixes several bugs (see NEWS.md).

## Test environments
- local: Ubuntu, R 4.6.1
- Github Actions R-CMD-check (ubuntu-latest): r-devel, r-release, r-oldrel
- Github Actions R-CMD-check (windows-latest): r-release
- Github Actions R-CMD-check (macOS-latest): r-release
- R-hub r-devel: linux, m1-san, macos-arm64, windows

## R CMD check results
0 errors | 0 warnings | 0 notes

## Reverse dependencies
There are currently no reverse dependencies.
