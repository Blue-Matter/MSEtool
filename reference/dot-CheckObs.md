# Check Obs Objects in an Operating Model

Checks that all [`Obs()`](https://msetool.openmse.com/reference/Obs.md)
objects are present and non-empty for each stock-fleet combination in
the `OM` object. Issues warnings for any missing or empty
[`Obs()`](https://msetool.openmse.com/reference/Obs.md) objects. No data
will be generated for stock-fleet combinations without a populated
[`Obs()`](https://msetool.openmse.com/reference/Obs.md) object.

## Usage

``` r
.CheckObs(OM, Proj = FALSE)
```

## Arguments

- OM:

  An operating model object containing an `@Obs` slot.

## Value

Logical; `TRUE` if all
[`Obs()`](https://msetool.openmse.com/reference/Obs.md) objects are
present and non-empty, `FALSE` if any are missing or empty.
