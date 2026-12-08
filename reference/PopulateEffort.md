# Populate an Effort Object

Populate an `Effort` object by generating historical effort, and
populating distribution and targeting across areas and simulation
replicates.

## Usage

``` r
PopulateEffort(
  Effort,
  HistYears,
  ProjYears = NULL,
  nArea = 1,
  nSim = 5,
  seed = NULL
)
```

## Arguments

- Effort:

  An [effort](https://msetool.openmse.com/reference/effort-class.md)
  object to populate.

- HistYears:

  Numeric vector of historical years to populate effort for.

- ProjYears:

  Numeric vector of projected years. Used to extend
  `Maximum`/`TripsScalar`/`AnglerPerTrip`/`Theta` (if supplied) to cover
  the full model time series; not used for `Effort@Effort` itself.

- nArea:

  Integer. Number of spatial areas.

- nSim:

  Integer. Number of simulation replicates.

- seed:

  Integer. Random number seed used for stochastic generation.

## Value

A populated
[`Effort()`](https://msetool.openmse.com/reference/Effort.md) object.

## Details

`PopulateEffort()` performs the following steps:

- Generates historical effort if the `Effort` slot is a data frame.

- Ensures the effort matrix has correct dimensions and names.

- Validates the fleet's effort `Distribution` across areas.

- Resolves `Targeting` (default `1`) and `ReleaseValue` (default `0`) to
  `Sim x Year` arrays. Each accepts a scalar, length-2 uniform bounds
  sampled per simulation, a length-`nSim` vector, or a `Sim x Year`
  array; negative or non-finite values are an error.

- If supplied, extends `Maximum`/`TripsScalar`/`AnglerPerTrip`/`Theta`
  to cover historical and projected years (a bare scalar, length-2
  uniform bounds, or length-`nSim` vector for `Theta` is first resolved
  to a single-year `Sim x Year` array, then replicated across all
  years).

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Spatial
Distribution of
Effort](https://docs.openmse.com/tech-historical.html#sec-tech-historical-effort)

## Examples

``` r
Eff <- Effort()
Eff_pop <- PopulateEffort(
  Effort = Eff,
  HistYears = 2000:2025,
  nArea = 3,
  nSim = 50,
  seed = 123
)
```
