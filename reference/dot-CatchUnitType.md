# Catch quantity type from catch units

Classifies catch units as `"Biomass"` or `"Number"`. `units` may be the
generic `"Biomass"` or `"Number"`, a mass unit (a name of
`.mass_units_g`), or a count unit (`.count_units`). Matching is
case-insensitive. Values are never rescaled.

## Usage

``` r
.CatchUnitType(units, default = "Biomass", arg = "Units")
```

## Arguments

- units:

  `character` vector of catch units, or `NULL`.

- default:

  Type returned for `NA` elements of `units`.

- arg:

  Argument name used in the error message.

## Value

`character` vector of `"Biomass"`/`"Number"` the same length as `units`,
or `NULL` if `units` is `NULL`. Errors on an unrecognized unit.
