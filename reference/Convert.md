# Convert legacy S4 objects to new S4 object classes

Converts legacy openMSE S4 objects to their equivalent new S4 class
representations. Dispatches to the appropriate conversion function based
on the class of `x`.

## Usage

``` r
Convert(x, ...)
```

## Arguments

- x:

  A legacy S4 object of class
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md),
  [MOM-legacy](https://msetool.openmse.com/reference/MOM-legacy-class.md),
  [Stock-legacy](https://msetool.openmse.com/reference/Stock-legacy-class.md),
  [Fleet-legacy](https://msetool.openmse.com/reference/Fleet-legacy-class.md),
  [Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md),
  [Imp-legacy](https://msetool.openmse.com/reference/Imp-legacy-class.md),
  or
  [Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md).

- ...:

  Additional named arguments passed to the underlying conversion
  function
  ([`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
  [`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
  [`ConvertStock()`](https://msetool.openmse.com/reference/ConvertStock.md),
  [`ConvertFleet()`](https://msetool.openmse.com/reference/ConvertFleet.md),
  [`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md),
  [`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md),
  or
  [`ConvertData()`](https://msetool.openmse.com/reference/ConvertData.md)).

## Value

A new S4 object of the corresponding updated class:

- [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  → [om](https://msetool.openmse.com/reference/om-class.md)

- [MOM-legacy](https://msetool.openmse.com/reference/MOM-legacy-class.md)
  → [om](https://msetool.openmse.com/reference/om-class.md)

- [Stock-legacy](https://msetool.openmse.com/reference/Stock-legacy-class.md)
  → [stock](https://msetool.openmse.com/reference/stock-class.md)

- [Fleet-legacy](https://msetool.openmse.com/reference/Fleet-legacy-class.md)
  → [fleet](https://msetool.openmse.com/reference/fleet-class.md)

- [Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md)
  → [obs](https://msetool.openmse.com/reference/obs-class.md)

- [Imp-legacy](https://msetool.openmse.com/reference/Imp-legacy-class.md)
  → [imp](https://msetool.openmse.com/reference/imp-class.md)

- [Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
  → [data](https://msetool.openmse.com/reference/data-class.md)

## Details

Not all slots from
[Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md)
objects exist in the new
[obs](https://msetool.openmse.com/reference/obs-class.md) objects. Slots
without a direct equivalent are silently dropped.

Legacy `Data` objects do not contain discard data. It is assumed that
`Data@Cat` represents landings only, with no discards. If `Data@Cat`
represents total removals, the resulting
[data](https://msetool.openmse.com/reference/data-class.md) object must
be updated manually after conversion.

## See also

[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`ConvertStock()`](https://msetool.openmse.com/reference/ConvertStock.md),
[`ConvertFleet()`](https://msetool.openmse.com/reference/ConvertFleet.md),
[`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md),
[`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md),
[`ConvertData()`](https://msetool.openmse.com/reference/ConvertData.md)

openMSE Technical Manual: [Overview of Major
Changes](https://docs.openmse.com/z-app-changes_overview.html)

## Examples

``` r

# Stock
stock <- Convert(Herring)
#> → Converting object of class <Stock> to class <stock>

# Fleet
fleet <- Convert(Generic_Fleet)
#> → Converting object of class <Fleet> to class <fleet>

# Obs
obs <- Convert(Generic_Obs)
#> → Converting object of class <Obs> to class <obs>

# Imp
imp <- Convert(Perfect_Imp)
#> → Converting object of class <Imp> to class <imp>

# Data
data <- Convert(China_rockfish)
#> → Converting object of class <Data> (Simulation 1) to class <data>.

# OM and MOM objects: see ConvertOM() and ConvertMOM()
```
