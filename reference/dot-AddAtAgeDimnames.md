# Add dimension names to a `MeanAtAge` array

Validates and assigns `Sim`, `Age`, `Year`, and optionally `Area`
dimnames to the `MeanAtAge` slot of an object. If `MeanAtAge` is a plain
numeric vector, it is first expanded to a 3D array. `Year` dimnames are
preserved if already present.

## Usage

``` r
.AddAtAgeDimnames(object, Ages, Years, name = class(object))
```

## Arguments

- object:

  An S4 object with a `MeanAtAge` slot.

- Ages:

  An S4 object with a `Classes` slot giving the age classes.

- Years:

  A vector of year values.

- name:

  A string naming the object, used in error messages.

## Value

`object` with named dimensions on `MeanAtAge`.
