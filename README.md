
<!-- README.md is generated from README.Rmd. Please edit that file -->

# kelpbioshiny <img src="man/figures/logo.png" align="right" height="139" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/HakaiInstitute/kelpbioshiny/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/HakaiInstitute/kelpbioshiny/actions/workflows/R-CMD-check.yaml)
[![R-universe
version](https://hakaiinstitute.r-universe.dev/kelpbioshiny/badges/version)](https://hakaiinstitute.r-universe.dev/kelpbioshiny)
[![R-universe
status](https://hakaiinstitute.r-universe.dev/kelpbioshiny/badges/checks)](https://hakaiinstitute.r-universe.dev/kelpbioshiny)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

kelpbioshiny is a Shiny app for estimating kelp biomass. The models are
provided by the [kelpbio](https://github.com/HakaiInstitute/kelpbio)
package; see its documentation for details.

## Installation

Install from the Hakai R-universe:

``` r
install.packages(
  "kelpbioshiny",
  repos = c("https://hakaiinstitute.r-universe.dev", getOption("repos"))
)
```

This also installs kelpbio and kelpbiodata from the Hakai R-universe. On
macOS and Windows kelpbio is a pre-built binary; on Linux it builds from
source, which requires a C++ toolchain
(`sudo apt install build-essential`).

Or install from GitHub:

``` r
# install.packages("pak")
pak::pak("HakaiInstitute/kelpbioshiny")
```

## Usage

The app is hosted at <https://kelpbio.poissonconsulting.io>.

Or run it locally:

``` r
kelpbioshiny::run_app()
```

## Licensing

Copyright 2026 Tula Foundation.

The code is released under the [MIT License](LICENSE.md). The pre-fit
models and the Hakai Institute reference data the app offers come from
[kelpbiodata](https://github.com/HakaiInstitute/kelpbiodata), under the
CC BY 4.0 licence; any outputs that use them should carry its
attribution statement (`kelpbiodata::kelpbiodata_attribution()`).
