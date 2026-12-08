# Condition Observation Error for Fishery Data

Internal wrapper to condition all observed fishery data associated with
an operating model `Hist` object.

## Usage

``` r
.ConditionObs(
  Hist,
  silent = FALSE,
  EstimateBeta = FALSE,
  CompRecentYears = 10,
  CompShift = "AR1"
)
```

## Arguments

- Hist:

  Operating model history object

- silent:

  Logical; if `TRUE`, suppress progress bars and status messages

- EstimateBeta:

  Logical. Estimate the index hyperstability/ hyperdepletion parameter
  `Beta` by regression? If `FALSE` (default), `Beta` is fixed at `1` for
  indices without a user-supplied `Beta`.

- CompRecentYears:

  Number of most recent years with composition data used for the
  composition `Shift` and projection `ESS`; see
  [`SimControl()`](https://msetool.openmse.com/reference/SimControl.md).

- CompShift:

  `"AR1"` or `"constant"`; see
  [`SimControl()`](https://msetool.openmse.com/reference/SimControl.md).

## Details

Iterates over stock complexes and observed data sets, conditioning life
history, exploitation, landings, discards, CPUE, and survey indices for
historical years and generating observation error for projection years.
