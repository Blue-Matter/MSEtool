# Populate `Frac` for Length-Based `om@Herm` Transitions

Converts `FracAtLength` to `Frac` for each
[stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
object in `OM@Herm` that has `FracAtLength` set, replacing any existing
`Frac`. Requires populated stocks.

## Usage

``` r
.PopulateHerm(OM, silent = FALSE)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object with
  populated stocks.

- silent:

  Logical. If `TRUE`, suppress warnings about increasing `Frac`.

## Value

`OM` with `Frac` populated.
