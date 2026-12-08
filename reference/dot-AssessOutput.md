# Assessment output structure

`.AssessOutput()` builds the list that framework importers pass to
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md)
and that is stored in `OM@Misc$Assessment`. Elements not supplied take
their defaults. Per-stock elements are named lists by stock of arrays
with dimensions `Sim`, `Age`, `Year` (and `Fleet`); dimensions of length
1 broadcast. Reported time series (`Reported`) are kept apart from
values recalculated from the inputs (`Derived`) and the inputs before
any process-error adjustment (`Original`).

## Usage

``` r
.AssessOutput(...)
```

## Arguments

- ...:

  Named elements of the structure.

## Value

A list of class `AssessOutput`.
