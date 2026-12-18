## Release summary

This is an update from 0.12.0 (on CRAN since 2026-10-02) to 0.12.1. It contains
bug fixes, clearer error and warning messages for malformed requests, an
opt-in `validate` argument for `sc_get_data()`, and a refresh of the package
citation and documentation. See NEWS.md for details. No functions were removed.

## Test environments

* Local: Windows 11 x64, R 4.6.2 (`R CMD check --as-cran`)
* TODO: win-builder (R-devel and R-release)
* TODO: macOS builder (R-release)
* TODO: R-hub / GitHub Actions (ubuntu, R-release and R-devel)

## R CMD check results

TODO: paste final results from the environments above, e.g.
0 errors | 0 warnings | 0 notes

## Notes for CRAN

* The package wraps the EPA StreamCat and LakeCat web services
  (<https://api.epa.gov/StreamCat/streams/metrics>). Tests that call the
  services use `testthat::skip_on_cran()` and skip when the service returns no
  data; examples that call the services are wrapped in `\dontrun{}` or
  `\donttest{}`. If the service is temporarily down while URLs are checked, the
  URL check may report a transient 503 for this address.
* Reverse dependencies: hydrogeofetch and nhdplusTools list StreamCatTools in
  Suggests. The changes in this release are backwards compatible for their use
  of the package. TODO: confirm with `revdepcheck` or `tools::check_packages_in_dir()`.
