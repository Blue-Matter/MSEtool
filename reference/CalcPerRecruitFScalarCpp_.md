# Internal C++ per-recruit calculation (annual/non-seasonal, parallel implementation)

Computes the apicalF-dependent per-recruit quantities for one sim/year,
mirroring `.CalcPerRecruitFScalar()` (`R/calc-per-recruit.R`).

## Usage

``` r
CalcPerRecruitFScalarCpp_(
  apicalF,
  StockFleetAllocation,
  NaturalMortalityList,
  PlusGroupVec,
  MaturityList,
  SemelparousList,
  WeightList,
  SpawnTimeFracVec,
  FecundityList,
  WeightFleetRetainedList,
  WeightFleetSelectedList,
  SelectivityFleetList,
  RetentionFleetList,
  DiscardMortalityFleetList,
  NPR0List,
  NPR0_SPList,
  IsSpawnTimeFrac
)
```

## Arguments

- apicalF:

  Scalar apical fishing mortality.

- StockFleetAllocation:

  nStock x nFleet matrix – fraction of apicalF allocated to each fleet,
  per stock (constant across age).

- NaturalMortalityList, MaturityList, SemelparousList, WeightList,
  FecundityList, NPR0List, NPR0_SPList:

  Named lists (one element per stock) of per-age `NumericVector`s.

- PlusGroupVec, SpawnTimeFracVec:

  Per-stock scalars (length nStock).

- WeightFleetRetainedList, WeightFleetSelectedList,
  SelectivityFleetList, RetentionFleetList, DiscardMortalityFleetList:

  Named lists (one element per stock) of nAge x nFleet `NumericMatrix`.

- IsSpawnTimeFrac:

  Logical. Whether any stock has a non-zero spawn-time fraction.

## Value

A named `List` of per-stock (length nStock) `NumericVector`s: NPR0,
NPRF, NPR0_SP, NPRF_SP (all summed-over-age, matching what
`.CalcPerRecruitFScalar()` stores in the `perrecruit` slots of the same
name), SPRF, Biomass, SBiomass, SProduction, Landings, Discards,
Removals.
