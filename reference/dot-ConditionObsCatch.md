# Condition Observed Catch for a Stock or Stock Complex

Internal function to condition observation error from observed catch
(landings or discards).

## Usage

``` r
.ConditionObsCatch(
  Hist,
  FisheryData,
  HistYears,
  ProjYears,
  stocks,
  i,
  type = c("Landings", "Discards")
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

  Character, either `Landings` or `Discards`

## Details

Computes simulated catch in number or biomass across stocks and fleets,
derives fleet-specific bias and observation error, and generates
lognormal observation error for projection years.
