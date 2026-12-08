# Rename Stocks and Fleets in an OM

Renames stocks and/or fleets throughout an operating model (OM) object,
updating all names recursively across S4 slots, lists, and array
dimension names.

## Usage

``` r
Rename(object, Stocks = NULL, Fleets = NULL)
```

## Arguments

- object:

  An object of class `om`.

- Stocks:

  Optional stock names. Either an unnamed character vector of new names
  with length `nStock(object)`, matched to the current names in order,
  or a named character vector mapping new stock names to current names
  (e.g. `c('new_name' = 'old_name')`). If `NULL`, stock names are
  unchanged.

- Fleets:

  Optional fleet names, in the same form as `Stocks`. An unnamed vector
  must have length `nFleet(object)`. If `NULL`, fleet names are
  unchanged.

## Value

The input `OM` object with stock and/or fleet names updated throughout.

## Details

Renaming is applied recursively: list element names, S4 slot names, and
the `Stock` and `Fleet` dimensions of arrays are all updated wherever a
match is found. A named lookup can cover a subset of the names; names
not included are left unchanged.

A named lookup uses the convention `NewName = OldName`, e.g.:
`Fleets = c(NewFleet = 'OldFleet')`.

An error is raised if any new or old name is empty or `NA`, if new or
old names are duplicated, if an old name is not found in the OM, or if
the renaming would leave two stocks (or fleets) with the same name.

## See also

[`Reorder()`](https://msetool.openmse.com/reference/Reorder.md)

## Examples

``` r
OM <- SingleStockOM
StockNames(OM)
#> [1] "Example Albacore Stock"
FleetNames(OM)
#> [1] "AsympExFleet"

OM2 <- Rename(OM, 
              Stocks = c('New Stock Name' = 'Example Albacore Stock'),
              Fleets = c('New Fleet Name' = 'AsympExFleet')
)

StockNames(OM2)
#> [1] "New Stock Name"
FleetNames(OM2)
#> [1] "New Fleet Name"

OM3 <- Rename(OM, Stocks = 'New Stock Name', Fleets = 'New Fleet Name')
StockNames(OM3)
#> [1] "New Stock Name"
FleetNames(OM3)
#> [1] "New Fleet Name"
```
