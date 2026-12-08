# Add dimension names to a `MeanAtLength` array

Validates and assigns `Sim`, `Class`, and optionally `Year` and `Area`
dimnames to the `MeanAtLength` slot of an object. Returns `object`
unchanged if `MeanAtLength` is `NULL` or dimnames are already present.

## Usage

``` r
.AddAtLengthDimnames(object, Years, name = class(object))
```

## Arguments

- object:

  An S4 object with `MeanAtLength` and `Classes` slots.

- Years:

  A vector of year values.

- name:

  A string naming the object, used in error messages.

## Value

`object` with named dimensions on `MeanAtLength`.
