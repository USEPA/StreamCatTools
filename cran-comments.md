## Resubmission

This is a resubmission of 0.12.1. Thank you for the automatic pretest feedback. I have addressed both items:

* ERROR (tests): `lc_get_data()` validated COMIDs by downloading a reference
  file before checking its arguments, so the test for rejecting
  `showPctFull` with `metric = 'all'` failed when the download failed in the
  pretest environment. Argument checks now run before any network access,
  and the test is now also skipped on CRAN. In addition, the
  downloaded file is now cached in `tempdir()` instead of a user-level
  directory.
* NOTE (invalid file URI): the link to `LICENSE.md` in README.md has been
  removed (the file is excluded from the built package via .Rbuildignore).

## Release summary

This is an update from 0.12.0 to 0.12.1, primarily addressing bug fixes,
request validation, and reliability when interacting with the EPA
StreamCat and LakeCat web services.

Changes include:
* Case-insensitive state abbreviations and clearer diagnostics for invalid
  selectors, empty responses, and missing COMIDs.
* Optional NLDI validation in sc_get_data(), disabled by default to avoid
  an additional external-service dependency during routine retrieval.
* An updated ArcGIS endpoint and improved error handling in sc_get_comid().
* Corrections to NLCD year validation, NNI request construction and
  catalog diagnostics, and nutrient-budget plot labels and hatching.
* Additional regression tests, service-availability handling in tests,
  and updated citation and package metadata.

See NEWS.md for details.

## Test environments

* Local: Windows 11 x64, R 4.6.2 (`R CMD check --as-cran`)

## R CMD check results

Here is the output from devtools::check(manual = TRUE) on R Version 4.6.0, devtools version 2.5.2, and Windows 11 x64 operating system

0 errors | 0 warnings | 0 notes


## External services

The package accesses the EPA StreamCat and LakeCat web services.
Network-dependent tests use skip_on_cran(); additional availability
checks skip applicable tests when the required service is unavailable.

## Reverse dependencies

Checked both reverse dependencies using revdepcheck:
* hydrogeofetch 2.0.5
* nhdplusTools 1.5.2

Both checks completed with 0 errors, 0 warnings, and 0 notes.
No new problems were found.