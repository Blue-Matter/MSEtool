# Calculate Cumulative Survival-at-Age

Computes cumulative survival from recruitment to each age class,
accounting for natural mortality, optional fishing mortality, spawn
timing within a time step, and optional semelparous mortality. The
calculation follows:

## Usage

``` r
CalcSurvival(
  NaturalMortality,
  FishingMortality = NULL,
  PlusGroup = TRUE,
  SpawnTimeFrac = 0,
  Semelparous = FALSE
)
```

## Arguments

- NaturalMortality:

  Numeric array of natural mortality-at-age. Either a 2D array
  (`Age × Year`) or 3D array (`Sim × Age × Year`), with named
  dimensions.

- FishingMortality:

  Optional numeric array of fishing mortality-at-age, matching the
  dimensions of `NaturalMortality`. If `NULL` (default), only natural
  mortality is used.

- PlusGroup:

  Logical. If `TRUE` (default), the plus-group survival is adjusted for
  ongoing mortality beyond the maximum age class.

- SpawnTimeFrac:

  Numeric. Fractional position of spawning within a time step, between 0
  (start; default) and 1 (end). Either length 1 (applied to all
  simulations) or length `nSim`.

- Semelparous:

  Either `FALSE` (default) to ignore semelparous mortality, or a numeric
  array of semelparous mortality-at-age matching the dimensions of
  `NaturalMortality`.

## Value

A numeric array of cumulative survival-at-age with the same dimensions
and dimnames as `NaturalMortality`. Each value represents the
probability of surviving from recruitment to that age class in that
year.

## Details

- **Age 1**: `S[1] = exp(-Z[1] * SpawnTimeFrac)`

- **Age a**:
  `S[a] = S[a-1] * exp(-(Z[a-1] * (1 - f) + Z[a] * f)) * (1 - Semelparous[a-1])`

where `Z = M + F` and `f = SpawnTimeFrac`.

If `PlusGroup = TRUE`, the plus-group age class is adjusted to account
for ongoing mortality: `S[nAge] = S[nAge] / (1 - exp(-Z[nAge]))`.

## See also

openMSE Technical Manual:
[Survival-at-Age](https://docs.openmse.com/tech-unfished.html#sec-tech-unfished-survival)
