# Check OM object is complete

For an [om](https://msetool.openmse.com/reference/om-class.md) object,
reports which `Stock`, `Fleet`, `Obs`, and `Imp` components are missing
or incomplete, as a nested list matching the
`[[stock/complex]][[fleet]]` structure of `OM@Fleet`/`OM@Obs`/`OM@Imp`.
`Stock`/`Fleet` list required slots that
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)
cannot fill on its own; `Obs`/`Imp` have no such required slots (every
unset slot legitimately means "no observation"/"perfect
implementation").

## Usage

``` r
CheckOM(OM, msg = TRUE, stop_if_missing = TRUE)
```

## Arguments

- OM:

  An object of class `OM`

- msg:

  Logical. Display messages?

- stop_if_missing:

  Logical. Stop with error is values are missing and there is no
  default?

## Value

For an [om](https://msetool.openmse.com/reference/om-class.md) `OM`: a
list with elements `MissingStock`, `MissingFleet`, `MissingObs`,
`MissingImp` (each `NULL` if nothing is missing).

## See also

openMSE Technical Manual: [Checking Simulations and MSE
Results](https://docs.openmse.com/concept-diagnostics.html)

## Examples

``` r
CheckOM(SingleStockOM)
#> $MissingStock
#> $MissingStock$`Example Albacore Stock`
#> character(0)
#> 
#> 
#> $MissingFleet
#> $MissingFleet$`Example Albacore Stock`
#> $MissingFleet$`Example Albacore Stock`$AsympExFleet
#> character(0)
#> 
#> 
#> 
#> $MissingObs
#> $MissingObs$`Example Albacore Stock`
#> $MissingObs$`Example Albacore Stock`$AsympExFleet
#> character(0)
#> 
#> 
#> 
#> $MissingImp
#> $MissingImp$`Example Albacore Stock`
#> $MissingImp$`Example Albacore Stock`$AsympExFleet
#> character(0)
#> 
#> 
#> 
```
