# Reduce the number of simulations

Subsets an [`OM()`](https://msetool.openmse.com/reference/OM.md) or
[`Hist()`](https://msetool.openmse.com/reference/Hist.md) object by
reducing number of simulations to `nSim`

## Usage

``` r
ReduceNSim(object, nSim = NULL)
```

## Arguments

- object:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) or
  [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object

- nSim:

  Integer. The maximum number of simulations

## Value

The [`OM()`](https://msetool.openmse.com/reference/OM.md) or
[`Hist()`](https://msetool.openmse.com/reference/Hist.md) with reduced
`nSim`

## See also

[`Reduce()`](https://rdrr.io/r/base/funprog.html)

## Examples

``` r

OM <- Populate(SingleStockOM)
#> ✔ Populated OM [778ms]
nSim(OM)
#> [1] 8
OM |> Stock(1) |> Length() |> MeanAtAge() |> Dim()
#>  Sim  Age Year 
#>    8   21    1 

OM_reduced <- ReduceNSim(OM, 2)
nSim(OM_reduced)
#> [1] 2
OM_reduced |> Stock(1) |> Length() |> MeanAtAge() |> Dim()
#>  Sim  Age Year 
#>    2   21    1 
```
