# StreamCatTools <img src="man/figures/logo.png" align="right" alt="" width="150" />

<!-- badges: start -->
[![Project Status: Active – The project has reached a stable, usable state and is being actively developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![CRAN](http://www.r-pkg.org/badges/version/StreamCatTools)](https://cran.r-project.org/package=StreamCatTools)
[![cran checks](https://badges.cranchecks.info/worst/StreamCatTools.svg)](https://cran.r-project.org/web/checks/check_results_StreamCatTools.html)
[![R-CMD-check](https://github.com/USEPA/StreamCatTools/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/USEPA/StreamCatTools/actions/workflows/R-CMD-check.yaml)
[![Downloads](https://cranlogs.r-pkg.org/badges/grand-total/StreamCatTools)](https://cran.r-project.org/package=StreamCatTools)
[![CodeCov](https://img.shields.io/badge/test%20coverage-82.62%25-388600.svg)](https://img.shields.io/badge/test%20coverage-82.62%25-388600.svg)
<!-- badges: end -->

## StreamCatTools: Tools to work with the [StreamCat](https://www.epa.gov/national-aquatic-resource-surveys/streamcat-dataset) API within R and access the full suite of StreamCat and [LakeCat](https://www.epa.gov/national-aquatic-resource-surveys/lakecat-dataset) metrics.


`StreamCatTools` is an R package for accessing [StreamCat](https://www.epa.gov/national-aquatic-resource-surveys/streamcat-dataset) and [LakeCat](https://www.epa.gov/national-aquatic-resource-surveys/lakecat-dataset) data via the [StreamCat API](https://usepa.github.io/StreamCatWebServices_Public/#/) and for working with site data in conjunction with StreamCat and NHDPlus. 

### Installation

You can install and load the most recent approved version from CRAN by running

```r
# install the most recent approved version from CRAN
install.packages("StreamCatTools")
# load the most recent approved version from CRAN
library(StreamCatTools)
```
You can install and load the most recent development version from GitHub by running:

```r
library(remotes)
install_github("USEPA/StreamCatTools", build_vignettes=TRUE)
library(StreamCatTools)
```

To view the vignette in RStudio, run
```r
vignette("StartHere", "StreamCatTools")
```

### Usage example

What percentage of the watershed upstream of a stream reach was cropland in 2019? This query uses the reach's NHDPlus identifier (`comid`) and requests the full watershed (`aoi = "ws"`):

```r
StreamCatTools::sc_get_data(comid = "179", metric = "pctcrop2019", aoi = "ws")
```

The result is a data frame with the reach identifier (`comid`) and the percentage of watershed area classified as cultivated crops (`pctcrop2019ws`). The query requires an internet connection.

### Getting help

For tutorials and worked examples, start with the [StreamCatTools articles](https://usepa.github.io/StreamCatTools/articles/index.html). To report a bug, use the [GitHub issue tracker](https://github.com/USEPA/StreamCatTools/issues) and include the R call, the error message, and your package version.

### Contributing
Contributions to development of the package are welcome and encouraged. Please consider the following guidelines for contributing to `StreamCatTools`:

- We encourage package users to submit bugs and enhancement requests by submitting issues - see the [Quickstart for GitHub Issues](https://docs.github.com/en/issues/tracking-your-work-with-issues/quickstart) page if you are new to GitHub issues
- Contributions should use the standard GitHub [fork - pull-request workflow](https://gist.github.com/Chaser324/ce0505fbed06b947d962)
- We encourage use of the [tidyverse style guide](https://style.tidyverse.org/) for contributions
- Contributions should ideally be tested using [testthat](https://testthat.r-lib.org/)
- Make sure you use roxygen and run Check before contributing
- If you contribute to documentation, running `devtools::document()` and then `pkgdown::build_site()` will refresh the help docs and pkgdown pages (but do not push these packagedown changes - they are to verify changes locally)

### Python Implementation of StreamCat API
[PyNHD](https://github.com/hyriver/pynhd), part of the [HyRiver](https://github.com/hyriver) suite of Python packages, also provides access to StreamCat data via the API in Python, along with other NHDPlus value-added attributes for catchments and catchment and network accumulated values for catchments available via [USGS ScienceBase](https://www.usgs.gov/tools/sciencebase)

### Recommended Citation:
```r
citation(package = "StreamCatTools"")
```

```
To cite package ‘StreamCatTools’ in publications use:

  Weber M, Hill R, Markley S, Hudson T, Brookes A (2026). _StreamCatTools:
  StreamCatTools: Tools for Working with StreamCat and LakeCat Data_. R package
  version 0.11.0, <https://usepa.github.io/StreamCatTools/>.

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {StreamCatTools: StreamCatTools: Tools for Working with StreamCat and LakeCat Data},
    author = {Marc Weber and Ryan Hill and Selia Markley and Travis Hudson and Allen Brookes},
    year = {2026},
    note = {R package version 0.11.0},
    url = {https://usepa.github.io/StreamCatTools/},
  }
```
### Disclaimer
The United States Environmental Protection Agency (EPA) GitHub project code is provided on an "as is" basis and the user assumes responsibility for its use.  EPA has relinquished control of the information and no longer has responsibility to protect the integrity , confidentiality, or availability of the information.  Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by EPA.  The EPA seal and logo shall not be used in any manner to imply endorsement of any commercial product or activity by EPA or the United States Government.

## License

This package is released under the MIT License. See [LICENSE.md](LICENSE.md) for the full text.