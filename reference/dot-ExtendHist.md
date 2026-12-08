# Extend Hist Object Years

Extend all components of a `Hist` object to include additional years.
This function expands stock-, fleet-, observation-, implementation-, and
time-series components along the year dimension while preserving
existing values.

## Usage

``` r
.ExtendHist(Hist, Years, silent = FALSE, id = NULL)
```

## Arguments

- Hist:

  A [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object.

- Years:

  Numeric vector of years to extend the historical object to.

## Value

A modified `Hist` object with all relevant components extended to
include the specified years.

## Details

Years in the `OM` object are only extended if the `Years` dimensions for
a particular array is greater than one.

Simulations are not extended in the `OM` object.
