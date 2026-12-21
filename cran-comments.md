This is a corrective update from 0.12.1 to 0.12.2.

CRAN's oldrel macOS checks reported an undefined-function NOTE and test
errors because messageCondition() is unavailable in those R versions.
The metric-name diagnostic helper now uses simpleMessage(), preserving
its custom condition class and metadata without requiring a newer R
version.

This release also adds throttling, a request timeout, and retries to the
StreamCat and LakeCat parameter-catalog requests. Requests retry connection
failures and HTTP 429, 502, 503, and 504 responses up to three total attempts,
using backoff and Retry-After when supplied. These changes address
intermittent failures observed through the public EPA API endpoint.

The StreamCat metric-name integration test now uses the existing
service-availability skip helper when the API returns no data, while
retaining its assertions for successful responses.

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