# Object Dimensions

Return the number of simulations, stocks, fleets, areas, ages, length
classes, complexes, management procedures, or advice replicates in an
object, and its age and length classes.

## Usage

``` r
nSim(x)

nSim(x) <- value

nArea(x, st = 1)

nArea(x) <- value

nAge(x, st = NULL)

nLength(x, st = NULL)

AgeClasses(x, st = NULL)

LengthClasses(x, st = NULL)

nComplex(x)

nMP(x)

nStock(x)

nFleet(x)

nReps(x)

nReps(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  component object or list as described under Value.

- value:

  Integer. The number of simulations (`nSim<-`), areas (`nArea<-`), or
  replicates (`nReps<-`) to assign.

- st:

  Integer or character. Stock index or name used when `x` contains
  multiple stocks. Default `1` for `nArea()` and `NULL` for `nAge()`,
  `nLength()`, `AgeClasses()`, and `LengthClasses()` (returns all stocks
  as a list when `NULL` and `x` has more than one stock).

## Value

- `nSim()` returns the number of simulations in an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [stock](https://msetool.openmse.com/reference/stock-class.md), or
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) object
  (or the `OM` of a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object), or
  the length of the `Sim` dimension of an array. A
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  a list of them (one per stock), holds one simulation, so `nSim()`
  returns `1`; for a list by simulation such as `Hist@Data` it returns
  the length of the list. `nSim<-` returns `x` with the `nSim` slot
  replaced.

- `nStock()` and `nFleet()` return the number of stocks and fleets in an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, a
  [stock](https://msetool.openmse.com/reference/stock-class.md) or
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) object,
  or a list of these objects, and `0` when none are specified. For a
  [data](https://msetool.openmse.com/reference/data-class.md) object,
  `nStock()` returns `1` and `nFleet()` returns the number of fleets
  given by
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md).

- `nArea()` returns the number of areas implied by the populated slots
  of the
  [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object (from a `spatial`, `stock`, `om`, `hist`, or `mse` object), or
  `1` when no spatial structure is specified. It gives an error if the
  populated slots imply different numbers of areas. For a
  [data](https://msetool.openmse.com/reference/data-class.md) object it
  returns the `nArea` slot, and for a list of them the `nArea` slot of
  stock `st`. `nArea<-` replaces the `nArea` slot of a
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  of every object in a list of them; the number of areas of an operating
  model is set by its
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)
  objects.

- `AgeClasses()` and `LengthClasses()` return the age classes and the
  lower bounds of the length bins, and `nAge()` and `nLength()` return
  their number. They accept an
  [ages](https://msetool.openmse.com/reference/ages-class.md) or
  [length](https://msetool.openmse.com/reference/length-class.md) object
  respectively, a
  [stock](https://msetool.openmse.com/reference/stock-class.md) or
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object or
  list of stock or data objects, for which the result is a list with one
  element per stock when there is more than one stock and `st` is
  `NULL`. For a
  [data](https://msetool.openmse.com/reference/data-class.md) object the
  classes are taken from the age or size composition data, or else from
  `LifeHistory`. When the size compositions of different fleets use
  different bins, `LengthClasses()` returns a list and `nLength()` an
  integer vector, with one element per fleet.

- `nComplex()` returns the number of stock complexes in an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object (see
  [`ComplexNames()`](https://msetool.openmse.com/reference/Names.md)).

- `nMP()` returns the number of management procedures in an
  [mse](https://msetool.openmse.com/reference/mse-class.md) or
  [pm](https://msetool.openmse.com/reference/pm-class.md) object.

- `nReps()` returns the number of stochastic replicates used to generate
  management advice in an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.
  `nReps<-` returns `x` with the `nReps` slot replaced; it can be
  replaced in [om](https://msetool.openmse.com/reference/om-class.md)
  and [hist](https://msetool.openmse.com/reference/hist-class.md)
  objects.

## See also

[Names](https://msetool.openmse.com/reference/Names.md) for the names of
the stocks, fleets, indices, complexes, and management procedures;
[Years](https://msetool.openmse.com/reference/Years.md) for the number
of historical and projection years and seasons;
[`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md)
for the `Classes` slot of a single model component.

openMSE Technical Manual: [Simulation
Dimensions](https://docs.openmse.com/tech-populate-om.html#sec-tech-dimensions)

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)

## Examples

``` r
nSim(SingleStockOM)
#> [1] 8
nStock(SingleStockOM)
#> [1] 1
nFleet(SingleStockOM)
#> [1] 1
nAge(SingleStockOM)
#> [1] 21
AgeClasses(SingleStockOM)
#>  [1]  0  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20
```
