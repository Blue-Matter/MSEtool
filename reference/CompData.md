# CompData Constructor

Construct a
[compdata](https://msetool.openmse.com/reference/compdata-class.md)
object storing age or size composition observations of catch samples.

## Usage

``` r
CompData(
  Name = NULL,
  Value = NULL,
  Classes = NULL,
  Units = NULL,
  Joint = NULL,
  Log = list(),
  Misc = list()
)
```

## Arguments

- Name:

  `character` or `NULL`. Fleet names, length `nFleet`. Default `NULL`.

- Value:

  `array` or `NULL`. Composition counts with dimensions
  `[nYear x nFleet x nClass]`: the number of fish sampled in each class,
  not proportions. The total of each year and fleet is the observed
  sample size; see
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) for
  the simulation model. Default `NULL`.

- Classes:

  `numeric`, `list`, or `NULL`. The bins of the data, given by their
  lower bounds. For age compositions, a numeric vector shared by every
  fleet, length matching `dim(Value)[3]`. For size compositions, a
  `list` of numeric vectors, one per fleet (named to match `Name`),
  since fleets are not required to share a size-class grid – see
  [compdata](https://msetool.openmse.com/reference/compdata-class.md).
  The bins need not match the age or length classes of the operating
  model: the first bin also holds the classes below it and the last bin
  those above it (see Details). Default `NULL`.

- Units:

  `character` or `NULL`. Units of the class variable (e.g., `"years"`,
  `"cm"`, `"mm"`). Default `NULL`.

- Joint:

  `logical` named by fleet, or `NULL`. Fleets whose compositions in the
  stock-specific objects of a slot are one sample per year (e.g. female
  and male compositions with a shared sample size); see
  [compdata](https://msetool.openmse.com/reference/compdata-class.md).
  Default `NULL` (no fleet joint).

- Log:

  `list`. Named list for diagnostic and audit logging. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Misc:

  `list`. Named list for additional metadata. Default
  [`list()`](https://rdrr.io/r/base/list.html).

## Value

A [compdata](https://msetool.openmse.com/reference/compdata-class.md)
object.

## Details

### Usage

All arguments are optional; an empty object is valid and slots are
populated later (e.g., when
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
generates historical data).

### Value Dimensions and Units

`Value` stores counts, compositions are normalised to sum to
`SampleSize` within each year-fleet combination. The simulation model
that generates `Value` is defined in
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

### Bins

Observed compositions are conditioned on, and projected compositions
generated in, the bins given by `Classes`. The operating model's
composition (on its age classes, or the length classes of the fleet's
selectivity or of the stock) is summed into these bins: bin `k` holds
the classes from `Classes[k]` up to `Classes[k+1]`, the first bin also
holds the classes below `Classes[1]`, and the last bin all classes from
its lower bound up. A length class that spans two bins is split between
them in proportion to its overlap with each. For example, age bins
`c(1:15, 20, 25)` hold ages 0 and 1 in bin `1`, single ages 2 to 14 in
their own bins, ages 15 to 19 in bin `15`, ages 20 to 24 in bin `20`,
and ages 25 and older in bin `25`.

Age classes must be ages of the stock (`Ages@Classes`), though they need
not cover every age.

In each year, the first and last bins with observations (non-`NA`) hold
the tails: the classes below the first are added to it and those above
the last to it, so the reported range can differ by year and fleet (e.g.
SS3 compositions with accumulated tails). `NA` bins between them have no
fish. Projected compositions are generated over the bins reported in the
last year with observations.

### Attaching to a Data Object

    LandingsAtAge(data)  <- CompData(Value = myArray, Classes = ages)
    DiscardsAtAge(data)  <- CompData(Value = myArray, Classes = ages)

    # Size compositions: Classes is a list, one vector per fleet, since
    # fleets need not share a size-class grid.
    LandingsAtSize(data) <- CompData(Value = myPaddedArray,
                                     Classes = list(Trawl = bins1, Longline = bins2))
    DiscardsAtSize(data) <- CompData(Value = myPaddedArray,
                                     Classes = list(Trawl = bins1, Longline = bins2))

## See also

- [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for the class definition.

- [data](https://msetool.openmse.com/reference/data-class.md) and
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for the
  enclosing data object.

- [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) for
  the observation error structure that generates
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  objects during simulation.

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html)

Other data:
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md),
[`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md),
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)

## Examples

``` r
# Empty object
cd <- CompData()

# With values
yrs    <- 2000:2020
ages   <- 1:10
fleets <- c("Trawl", "Longline")
val <- array(0L,
             dim = c(length(yrs), length(fleets), length(ages)),
             dimnames = list(Year = yrs, Fleet = fleets, Age = ages))
cd <- CompData(Name    = fleets,
               Value   = val,
               Classes = ages,
               Units   = "years")
```
