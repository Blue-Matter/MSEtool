# Reorder Stocks and Fleets in an OM

Reorders stocks and/or fleets throughout an operating model (OM) object,
updating all list elements and array dimension orders recursively across
S4 slots.

## Usage

``` r
Reorder(object, Stocks = NULL, Fleets = NULL)
```

## Arguments

- object:

  An object of class `om`.

- Stocks:

  Optional character vector of all stock names in the desired order.
  Must contain exactly the same names as currently in `OM`. If `NULL`,
  stock order is unchanged.

- Fleets:

  Optional character vector of all fleet names in the desired order.
  Must contain exactly the same names as currently in `OM`. If `NULL`,
  fleet order is unchanged.

## Value

The input `om` object with stocks and/or fleets reordered throughout.

## Details

Reordering is applied recursively: list element names, S4 slot names,
and the `Stock` and `Fleet` dimensions of arrays are all reordered
wherever a match is found. The full set of names must be provided —
partial reordering is not supported.

## See also

[`Rename()`](https://msetool.openmse.com/reference/Rename.md)

## Examples

``` r
OM <- AddFleet(SingleStockOM, 'DummyFleet')
FleetNames(OM)
#> [1] "AsympExFleet" "DummyFleet"  

OM2 <- Reorder(OM, Fleets = rev(FleetNames(OM)))
FleetNames(OM2)
#> [1] "DummyFleet"   "AsympExFleet"
```
