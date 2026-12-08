# Extend OM Object Years

Extend all components of a `OM` object to include additional years. This
function expands stock-, fleet-, observation-, implementation-, and
time-series components along the year dimension while preserving
existing values.

## Usage

``` r
.ExtendOM(OM, Years = NULL, nSim = NULL, silent = FALSE, id = NULL)
```

## Arguments

- OM:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) object.

## Value

A modified `Hist` object with all relevant components extended to
include the specified years.

## Details

Years in the `OM` object are only extended if the `Years` dimensions for
a particular array is greater than one.

Simulations are not extended in the `OM` object.
