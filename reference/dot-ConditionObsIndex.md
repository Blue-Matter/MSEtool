# Condition Observed Index for a Stock or Stock Complex

Internal function to condition observation error from provided indices
(CPUE or Survey) including residuals and autocorrelated errors.

## Usage

``` r
.ConditionObsIndex(
  Hist,
  FisheryData,
  HistYears,
  ProjYears,
  stocks,
  i,
  type = c("CPUE", "Survey"),
  EstimateBeta = FALSE,
  silent = FALSE
)
```

## Arguments

- Hist:

  A [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object
  populated with historical fishery dynamics.

- FisheryData:

  A [`Data()`](https://msetool.openmse.com/reference/Data.md) object
  with real fishery data

- HistYears:

  Numeric vector of historical years

- ProjYears:

  Numeric vector of projection years

- stocks:

  Integer vector of stock indices in the complex

- i:

  Integer index of observed data set

- type:

  Character, either `CPUE` or `Survey`

- EstimateBeta:

  Logical. Estimate the hyperstability/hyperdepletion parameter `Beta`
  by regression? If `FALSE` (default), `Beta` is fixed at `1` unless the
  user has already supplied a value on the `Obs` object.

- silent:

  Logical. Suppress the console message for indices skipped because of
  unsupported `Units`? The skip is always recorded in the log.
