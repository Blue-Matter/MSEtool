# Populate a Catchability Object

Populate a `Catchability` object by setting fleet/gear efficiency values
for historical and projected years, and applying optional stochastic or
increasing catchability parameters.

## Usage

``` r
PopulateCatchability(
  Catchability,
  nSim = 5,
  HistYears = NULL,
  ProjYears = NULL,
  seed = NULL,
  silent = FALSE
)
```

## Arguments

- Catchability:

  A
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  object to populate.

- nSim:

  Integer. Number of simulation replicates.

- HistYears:

  Numeric vector of historical years.

- ProjYears:

  Numeric vector of projected years.

- seed:

  Integer. Random number seed used for stochastic generation.

- silent:

  Logical; if `TRUE`, suppresses messages.

## Value

A populated
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
object.

## Details

`PopulateCatchability()` performs the following steps:

- Initializes `Efficiency` to 1 if not provided.

- Checks that `Efficiency` has correct dimensions (rows = 1 or `nSim`).

- Adds dimension names if missing.

- Applies `qInc` (annual increase in catchability) if provided.

- Applies `qCV` (coefficient of variation) to introduce stochasticity.

After population, `qInc` and `qCV` hold the per-simulation values used,
and the multipliers applied to the projection years of `Efficiency` are
stored in `Misc$qAdjust`. Re-populating leaves `Efficiency` unchanged
while `qInc` and `qCV` are unchanged. If either is modified, its
previous multiplier is divided out of `Efficiency` before the new one is
applied.

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Fishing
Mortality](https://docs.openmse.com/tech-historical.html#sec-tech-historical-f)

## Examples

``` r
Catch <- Catchability()
Catch_pop <- PopulateCatchability(
  Catchability = Catch,
  nSim = 50,
  HistYears = 2000:2020,
  ProjYears = 2021:2025,
  seed = 123
)
```
