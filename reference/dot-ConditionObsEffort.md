# Condition Observed Effort for a Stock Complex

Internal function to condition observation error from observed fishing
effort.

## Usage

``` r
.ConditionObsEffort(Hist, FisheryData, HistYears, ProjYears, stocks, i)
```

## Arguments

- Hist:

  A [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object
  populated with historical fishery dynamics.

- FisheryData:

  A [`Data()`](https://msetool.openmse.com/reference/Data.md) object
  with real fishery data.

- HistYears:

  Numeric vector of historical years.

- ProjYears:

  Numeric vector of projection years.

- stocks:

  Integer vector of stock indices in the complex (unused for effort,
  which is fleet-level; retained for API consistency).

- i:

  Integer index of the observed data set.

## Details

Computes simulated effort per fleet, derives fleet-specific bias and
lognormal observation error from the ratio of simulated to observed
effort, and generates lognormal observation error for projection years.
