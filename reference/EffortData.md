# EffortData Constructor and Accessors

Construct an
[effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
object storing observed fishing effort and uncertainty, or access and
replace individual slots.

## Usage

``` r
EffortData(Name = NULL, Value = NULL, CV = NULL, Units = NULL)
```

## Arguments

- Name:

  `character` or `NULL`. Name of the dataset. Default `NULL`.

- Value:

  `array` or `NULL`. Observed effort values with dimensions
  `[nYear x nFleet]`. Default `NULL`.

- CV:

  `array` or `NULL`. Coefficients of variation for the effort
  observations, matching the dimensions of `Value`. Default `NULL`.

- Units:

  `character` or `NULL`. Units of effort measurement, one element per
  fleet (e.g., `"days"`, `"trips"`, `"unitless"`). Default `NULL`.

## Value

- `EffortData()` returns an
  [effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
  object.

- [`Effort()`](https://msetool.openmse.com/reference/Effort.md) returns
  the `Effort` slot from a
  [data](https://msetool.openmse.com/reference/data-class.md) object
  `x`.

- `Effort<-` returns `x` with the `Effort` slot replaced.

## Details

### Usage

`EffortData()` is the standard constructor. All arguments are optional;
an empty object is valid and slots are populated later (e.g., when
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
generates historical data).

### Attaching to a Data Object

    Effort(data) <- EffortData(Value = myArray, CV = myCVArray)

## See also

- [effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
  for the class definition.

- [data](https://msetool.openmse.com/reference/data-class.md) and
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for the
  enclosing data object.

- [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
  for the observation error structure that generates
  [effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
  objects during simulation.

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html)

Other data:
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md),
[`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md),
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)

## Examples

``` r
# Empty object
ed <- EffortData()

# With values
yrs <- 2000:2020
nFleet <- 2
val <- array(runif(length(yrs) * nFleet),
             dim = c(length(yrs), nFleet),
             dimnames = list(Year = yrs, Fleet = c("Trawl", "Longline")))
ed <- EffortData(Value = val,
                 CV    = array(0.2, dim = dim(val), dimnames = dimnames(val)),
                 Units = c("hours", "hooks"))
```
