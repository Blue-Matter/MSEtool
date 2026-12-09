# CatchData Constructor

Construct a
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
object storing observed landed catch or dead discards and associated
uncertainty.

## Usage

``` r
CatchData(
  Name = NULL,
  Value = NULL,
  CV = NULL,
  Units = NULL,
  Ref = NULL,
  RefCV = NULL
)
```

## Arguments

- Name:

  `character` or `NULL`. Fleet names, length `nFleet`. Default `NULL`.

- Value:

  `array` or `NULL`. Observed catch values with dimensions
  `[nYear x nFleet]`. Default `NULL`.

- CV:

  `array` or `NULL`. Coefficients of variation for the catch
  observations, matching the dimensions of `Value`. Default `NULL`.

- Units:

  `character` or `NULL`. Units of catch measurement, one element per
  fleet: `"Biomass"`, `"Number"`, or a mass or count unit (e.g. `"t"`,
  `"kg"`, `"n"`). Values are not rescaled, so catch in biomass must be
  in the OM's `Weight` units. Default `NULL`. See
  [`CheckCatch()`](https://msetool.openmse.com/reference/CheckCatch.md)
  for the consequences of `Landings` and `Discards` having mismatched
  units.

- Ref:

  `array` or `NULL`. Reference catch values (e.g., a historical
  baseline), matching the dimensions of `Value`. Default `NULL`.

- RefCV:

  `array` or `NULL`. Coefficients of variation for the reference values,
  matching the dimensions of `Ref`. Default `NULL`.

## Value

A [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
object.

## Details

`Discards` always means dead discards. If discards were recorded as
total discards (dead and alive), multiply them by the discard mortality
assumed in the operating model (see
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md))
before adding them to a
[data](https://msetool.openmse.com/reference/data-class.md) object.

### Usage

All arguments are optional; an empty object is valid and slots are
populated later (e.g., when
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
generates historical data).

### Attaching to a Data Object

    Landings(data) <- CatchData(Value = myArray, CV = myCVArray)
    Discards(data) <- CatchData(Value = myArray, CV = myCVArray)

## See also

- [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  for the class definition.

- [data](https://msetool.openmse.com/reference/data-class.md) and
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for the
  enclosing data object.

- [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) for
  the observation error structure that generates
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  objects during simulation.

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html)

Other data:
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md),
[`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md),
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)

## Examples

``` r
# Empty object
cd <- CatchData()

# With values
yrs <- 2000:2020
fleets <- c("Trawl", "Longline")
val <- array(runif(length(yrs) * length(fleets)),
             dim = c(length(yrs), length(fleets)),
             dimnames = list(Year = yrs, Fleet = fleets))
cd <- CatchData(Name  = fleets,
                Value = val,
                CV    = array(0.1, dim = dim(val), dimnames = dimnames(val)),
                Units = c("Biomass", "Biomass"))
```
