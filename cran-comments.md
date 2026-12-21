## Changes from last version

* Update ctxR version and api recordings

## Test environments

* local Windows 10 install, R 4.4.0
* GitHub Actions

  * MacOS latest, R 4.5.0
  * Windows latest, R 4.5.0
  * Ubuntu latest, R devel
  * Ubuntu latest, R 4.5.0
  * Ubuntu latest, R 4.4.3
* R Under development (unstable) (2026-12-18 r91115 ucrt)

## Local R CMD check results

0 errors | 0 warnings | 2 notes

* checking CRAN incoming feasibility ... \[188s] NOTE

&#x20; Maintainer: 'Madison Feshuk <feshuk.madison@epa.gov>'

&#x20; Version contains large components (3.3.1.9000)

* checking for future file timestamps ... NOTE unable to verify current time

We believe the unable to verify current time is a false positive unrelated to package.

## winbuilder check results

* Installation time in seconds: 3
Check time in seconds: 29
Status: 1 ERROR, 1 NOTE
R Under development (unstable) (2026-12-17 r91109 ucrt)
* checking CRAN incoming feasibility ... \[16s] NOTE
* Maintainer: 'Madison Feshuk [feshuk.madison@epa.gov](mailto:feshuk.madison@epa.gov)'
* Version contains large components (3.3.1.9000)
* checking package dependencies ... ERROR
* Package required and available but unsuitable version: 'ctxR'

This is an artifact as ctxR v1.2 was released on 12/17/2026

## Downstream dependencies

* There are 3 downstream dependencies for this package.

## revdepcheck results

* We checked 3 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.
* We saw 0 new problems
* We failed to check 1 packages: Rcurvep (NA)

