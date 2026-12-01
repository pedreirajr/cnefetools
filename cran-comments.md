## Submission (v0.4.0)

This is a feature release. The full list of changes is in NEWS.md. The main
ones are:

* The functions now accept several municipality codes in one call.
* A new `scope` argument controls whether the addresses of neighboring
  municipalities are read for cells and polygons on the edge of the requested
  area.
* Before downloading, the functions report the download size and the number of
  addresses to process, and warn when a request is large enough to strain
  memory.
* Municipal boundaries and census tracts are now read by municipality from
  files published with the package on GitHub, with `geobr` as the fallback.

There are no new package dependencies.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* Local: Windows 11 x64, R 4.6.0, `devtools::check(remote = TRUE, manual = TRUE)`
* GitHub Actions: macos-latest (R release)
* GitHub Actions: windows-latest (R release)
* GitHub Actions: ubuntu-latest (R release and R oldrel-1)

## Reverse dependencies

There are no reverse dependencies on CRAN.
