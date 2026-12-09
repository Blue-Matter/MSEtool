
<!-- README.md is generated from README.Rmd. Please edit that file -->

# MSEtool <img src='man/figures/logo.svg' align="right" height="139" />

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/MSEtool)](https://CRAN.R-project.org/package=MSEtool)
[![R-CMD-check](https://github.com/Blue-Matter/MSEtool/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Blue-Matter/MSEtool/actions/workflows/R-CMD-check.yaml)
[![devel
version](https://img.shields.io/github/r-package/v/Blue-Matter/MSEtool/dev?label=devel%20version&color=blue)](https://github.com/Blue-Matter/MSEtool/tree/dev)
[![Codecov test
coverage](https://codecov.io/gh/Blue-Matter/MSEtool/graph/badge.svg)](https://app.codecov.io/gh/Blue-Matter/MSEtool)
[![part of openMSE](man/figures/openMSE-badge.svg)](https://openMSE.com)
<!-- badges: end -->

`MSEtool` is the core package in the [openMSE](https://openMSE.com)
collection of R packages for fisheries management strategy evaluation
(MSE). It provides a complete framework for building operating models,
simulating fishery dynamics, and testing the performance of alternative
management procedures using closed-loop simulation.

## Key Features

- **Modular operating model structure**: stock biology, fleet dynamics,
  observation error, and implementation error are each defined as
  independent S4 objects, making it easy to mix, match, and reuse
  components across operating models
- **Stochastic simulation**: all parameters support uncertainty through
  distributions and inter-annual variability, propagated across
  user-defined simulation replicates
- **Multi-stock and multi-fleet support**: operating models can
  represent complex fishery systems with multiple interacting stocks and
  fleets, including spatial structure and seasonal dynamics
- **Flexible management advice**: management procedures can return any
  combination of output controls, input controls, spatial controls, and
  gear regulations
- **User-defined management procedures**: MPs are plain R functions that
  accept a `data` object and return an `advice` object
- **Real and simulated data**: operating models can be conditioned on
  real fishery data, and the same `data` object structure is used for
  both observed and simulated data. MPs developed and tested in MSE work
  directly in applied management
- **Import from stock assessments**: populate operating models directly
  from stock assessment output (e.g., Stock Synthesis 3 (SS3) & Beaufort
  Assessment Model (BAM))
- **Closed-loop MSE**: management procedures are applied to simulated
  fishery data, with the resulting advice fed back into the population
  dynamics each year over a multi-year projection period
- **Slick integration**: export MSE results to
  [Slick](https://slick.bluematterscience.com/) for interactive
  exploration of management procedure performance across operating
  models and performance metrics

## Installation

Install the released version from [CRAN](https://CRAN.R-project.org):

``` r
install.packages("MSEtool")
```

`MSEtool` is also installed with the other core
[openMSE](https://openMSE.com) packages:

``` r
install.packages("openMSE")
```

Or the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("Blue-Matter/MSEtool")
```

## Documentation

- **[openMSE.com](https://openMSE.com)**: general information about the
  openMSE framework
- **[docs.openMSE.com](https://docs.openMSE.com)**: technical manual
  with worked examples covering operating model construction,
  simulation, and MSE analysis
- **[msetool.openmse.com](https://msetool.openmse.com)**: full function
  reference for `MSEtool`

## About

<a href="https://www.bluematterscience.com/"><img src="man/figures/bluematter.png" align="right" height="70" alt="Blue Matter Science" /></a>
`MSEtool` is developed and maintained by [Blue Matter
Science](https://www.bluematterscience.com/), a consultancy that provides
quantitative fisheries science, stock assessment and management strategy
evaluation (MSE) services. Blue Matter also develops the other
[openMSE](https://openMSE.com) packages and
[Slick](https://slick.bluematterscience.com/).
