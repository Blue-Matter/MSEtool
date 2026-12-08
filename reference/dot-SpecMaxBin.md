# Upper Size Bound from the Parameter Specification

Calculates the upper bound for default size classes from the parameter
specification rather than the values sampled for each simulation, so the
classes are the same for any `nSim`. Each parameter given as a range or
vector contributes its minimum and maximum, arrays are used as supplied,
and the model is evaluated at every combination. Random-walk (`*SD`)
parameters are not included; sizes above the bound fall in the final,
open-ended class.

## Usage

``` r
.SpecMaxBin(object, Pars, CVatAge, Ages, Years, Length = NULL)
```

## Arguments

- object:

  A partly populated
  [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object,
  with `Model`, `TruncSD`, and `Dist` set.

- Pars:

  The unpopulated `Pars` list.

- CVatAge:

  The unpopulated `CVatAge`.

- Ages, Years:

  Ages and years of the OM.

- Length:

  Optional [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object for models of size at length.

## Value

The upper bound, or `NULL` if `Pars` is empty.
