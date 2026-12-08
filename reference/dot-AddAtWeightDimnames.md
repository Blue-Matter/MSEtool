# Add dimension names to a `MeanAtWeight` array

Validates and assigns `Sim`, `Class`, and optionally `Year` and `Area`
dimnames to the `MeanAtWeight` slot of an object. Returns `object`
unchanged if `MeanAtWeight` is `NULL` or dimnames are already present.

## Usage

``` r
.AddAtWeightDimnames(object, Years, name = class(object))
```

## Arguments

- object:

  An S4 object with `MeanAtWeight` and `Classes` slots.

- Years:

  A vector of year values.

- name:

  A string naming the object, used in error messages.

## Value

`object` with named dimensions on `MeanAtWeight`.
