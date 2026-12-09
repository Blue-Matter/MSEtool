# IndicesData Constructor

Construct an
[indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
object storing an abundance or biomass index and associated uncertainty.

## Usage

``` r
IndicesData(
  Name = NULL,
  Value = NULL,
  CV = NULL,
  Units = NULL,
  Ref = NULL,
  RefCV = NULL,
  Timing = 0,
  Misc = list()
)
```

## Arguments

- Name:

  `character` or `NULL`. Name of the index. Default `NULL`.

- Value:

  `array` or `NULL`. Observed index values with dimensions
  `[nYear x nIndex]`. Default `NULL`.

- CV:

  `array` or `NULL`. Coefficients of variation for the index
  observations, matching the dimensions of `Value`. Default `NULL`.

- Units:

  `character` or `NULL`. Units of the index: `"Biomass"`, `"Number"`, or
  `"Recruitment"`. Default `NULL`.

- Ref:

  `numeric` or `NULL`. Reference value for each index (e.g., a
  historical mean or target level), length `nIndex`. Default `NULL`.

- RefCV:

  `array` or `NULL`. Coefficients of variation for the reference values,
  matching the dimensions of `Ref`. Default `NULL`.

- Timing:

  `numeric`. Timing of each observation as a fraction of the time step
  (0-1), length `nIndex`. Simulated indices are decayed by the mortality
  accrued up to that point. Default `0`, the start of the time step.

- Misc:

  `list`. Named list for additional metadata. Default
  [`list()`](https://rdrr.io/r/base/list.html).

## Value

An
[indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
object.

## Details

### Usage

All arguments are optional; an empty object is valid and slots are
populated later (e.g., when
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
generates historical data).

### Attaching to a Data Object

    CPUE(data)   <- IndicesData(Value = myArray, CV = myCVArray)
    Survey(data) <- IndicesData(Value = myArray, CV = myCVArray)

The selectivity of an index is set on its observation model
([`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)).
Use [`AddIndex()`](https://msetool.openmse.com/reference/AddIndex.md) to
add an index and its selectivity to an operating model in one step.

## See also

- [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  for the class definition.

- [data](https://msetool.openmse.com/reference/data-class.md) and
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for the
  enclosing data object.

- [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
  for the observation error structure that generates
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  objects during simulation.

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html)

Other data:
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md),
[`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md),
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)

## Examples

``` r
# Empty object
id <- IndicesData()

# With values
yrs <- 2000:2020
val <- array(runif(length(yrs)),
             dim = c(length(yrs), 1),
             dimnames = list(Year = yrs, Index = "Survey1"))
id <- IndicesData(Name  = "Survey1",
                  Value = val,
                  CV    = array(0.2, dim = dim(val), dimnames = dimnames(val)),
                  Units = "Biomass")
```
