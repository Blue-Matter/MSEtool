# Stock, Fleet, Index, Complex, and MP Names

Return the names of the stocks, fleets, indices, stock complexes, and
management procedures in an object.

## Usage

``` r
StockNames(object)

FleetNames(object, IncSurvey = FALSE)

IndexNames(x, Type = c("CPUE", "Survey"))

ComplexNames(x)

MPNames(x)
```

## Arguments

- object:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [mse](https://msetool.openmse.com/reference/mse-class.md),
  [stock](https://msetool.openmse.com/reference/stock-class.md),
  [fleet](https://msetool.openmse.com/reference/fleet-class.md), or
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  a list of these objects.

- IncSurvey:

  Logical. Include the names of the `CPUE` and `Survey` indices? Default
  `FALSE`.

- x:

  For `IndexNames()`, an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [mse](https://msetool.openmse.com/reference/mse-class.md), or
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  a list of [data](https://msetool.openmse.com/reference/data-class.md)
  objects. For `ComplexNames()`, an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object. For
  `MPNames()`, an
  [mse](https://msetool.openmse.com/reference/mse-class.md) or
  [pm](https://msetool.openmse.com/reference/pm-class.md) object.

- Type:

  Character. The index types returned by `IndexNames()`: `"CPUE"`,
  `"Survey"`, or both (default).

## Value

- `StockNames()` returns a character vector of stock names.

- `FleetNames()` returns a character vector of fleet names, taken from
  the first stock. For a
  [data](https://msetool.openmse.com/reference/data-class.md) object (or
  a list of them) the names are taken from the catch, effort, and
  composition data, and `IncSurvey = TRUE` adds the names of the `CPUE`
  and `Survey` indices.

- `IndexNames()` returns the names of the `CPUE` and/or `Survey`
  indices. For a
  [data](https://msetool.openmse.com/reference/data-class.md) object (or
  a list of them) these are the indices in the data. For an
  [om](https://msetool.openmse.com/reference/om-class.md) object they
  are the indices in `Data`, and for a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object also
  the indices simulated from `Obs`.

- `ComplexNames()` returns the names of the stock complexes. When
  `Complexes` is not specified, these are the complexes created by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) (see
  [`Complexes()`](https://msetool.openmse.com/reference/Complexes.md)).

- `MPNames()` returns the names of the management procedures.

## See also

[Dimensions](https://msetool.openmse.com/reference/Dimensions.md) for
the number of stocks, fleets, complexes, and management procedures;
[`Name()`](https://msetool.openmse.com/reference/Metadata.md) for the
`Name` slot of an object.

openMSE Technical Manual: [Simulation
Dimensions](https://docs.openmse.com/tech-populate-om.html#sec-tech-dimensions)

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)

## Examples

``` r
StockNames(SingleStockOM)
#> [1] "Example Albacore Stock"
FleetNames(SingleStockOM)
#> [1] "AsympExFleet"
```
