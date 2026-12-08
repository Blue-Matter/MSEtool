# Populate the `MeanAtWeight` Slot from a Model and Weight Object

Generates `object@MeanAtWeight` by calling`GenMeanAtWeight` with
`object@Model`, `object@Pars`, and the size classes from `Weight`.
Assigns named `Sim × Class × Year` (or `Sim × Class × Year × Area`)
dimnames to the result.

## Usage

``` r
.PopulateMeanAtWeight(
  object,
  Weight = NULL,
  Years = NULL,
  Ages = NULL,
  seed = NULL,
  silent = FALSE
)
```

## Arguments

- object:

  An S4 object with slots `MeanAtWeight`, `Model`, `Pars`, and
  `Classes`.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  supplying `Classes` (lower bounds of weight bins) used as size class
  labels. The model is evaluated at bin midpoints derived from these
  lower bounds.

- Years:

  Numeric vector of year labels used to assign the `Year` dimension of
  the output array.

- Ages:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object.
  Not used directly but checked to determine whether the model is
  age-based, in which case the function returns early.

- seed:

  Integer or `NULL`. Random seed for stochastic models. Reserved for
  future use.

- silent:

  Logical. If `TRUE`, suppresses messages. Reserved for future use.
  Default `FALSE`.

## Value

`object` with `object@MeanAtWeight` and `object@Classes` populated, or
`object` unchanged if the early-exit conditions are met.

## Details

Returns `object` unchanged if `object@Model` is `NULL`, `object@Pars` is
empty, or if the model function expects `Ages` rather than weight-based
inputs (indicating this is an age-based rather than size-based object).
