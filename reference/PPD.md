# Extract and Reconstruct Posterior Predicted Data (PPD)

Extracts the projected data objects from an
[mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Usage

``` r
PPD(MSE)
```

## Arguments

- MSE:

  An object of class
  [mse](https://msetool.openmse.com/reference/mse-class.md).

## Value

A named list of PPD
([data](https://msetool.openmse.com/reference/data-class.md) objects)
for each simulation, MP, and stock/complex.

## Details

To avoid duplication, historical data are stored only for the first MP.
`PPD()` extracts the historical data from the first MP, and then
prepends those data to the other (projection only) data objects stored
in `MSE@PPD`

## See also

[`JoinYear()`](https://msetool.openmse.com/reference/JoinYear.md),
[`Years()`](https://msetool.openmse.com/reference/Years.md),
[mse](https://msetool.openmse.com/reference/mse-class.md)
