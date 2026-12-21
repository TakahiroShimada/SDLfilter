## Test environments
* Local: R CMD check
* R-hub: Fedora Linux 44, R-devel (gcc16)
* R-hub: Fedora Linux 44, R-devel (atlas)

## R CMD check results

Both R-hub checks completed with OK status, with no ERRORs, WARNINGs or NOTEs.

## Changes in this release

* Fixed a compatibility issue with distance calculations in dupfilter_time() that caused errors on Fedora CRAN check environments.