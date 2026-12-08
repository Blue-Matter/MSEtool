# Internal C++ per-recruit calculation (seasonal, parallel implementation)

Computes the apicalF-dependent seasonal per-recruit quantities for one
sim/calendar-year, mirroring `.CalcPerRecruitFScalarSeasonal()`
(`R/calc-per-recruit.R`). NPR0/NPR0_SP and RefSeasonWeights (both
F-invariant) are precomputed in R and passed in.

## Usage

``` r
CalcPerRecruitFScalarSeasonalCpp_(
  apicalF,
  StockFleetAllocationList,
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
  SeasonalWeightsList,
  NPR0_noList,
  NPR0_spList,
  RefSeasonWeights,
  SPFromToStock,
  SPFromFromStock,
  SPFromWeight,
  IsSpawnTimeFrac,
  nSeason
)
```

## Arguments

- apicalF:

  Scalar apical fishing mortality.

- StockFleetAllocationList:

  Named list (one per stock) of nSeason x nFleet `NumericMatrix` –
  fraction of apicalF allocated to each fleet in each season, per stock.

- NaturalMortalityList, MaturityList, SemelparousList, WeightList,
  FecundityList, NPR0_noList, NPR0_spList:

  Named lists (one per stock) of nAge x nSeason `NumericMatrix`.

- PlusGroupVec, SpawnTimeFracVec:

  Per-stock scalars (length nStock).

- WeightFleetRetainedList, WeightFleetSelectedList,
  SelectivityFleetList, RetentionFleetList, DiscardMortalityFleetList:

  Named lists (one per stock) of nAge x (nSeason\*nFleet)
  `NumericMatrix` (column index `season + nSeason*fleet`, 0-indexed).

- SeasonalWeightsList:

  Named list (one per stock) of length-nSeason `NumericVector` (`pi_s`,
  seasonal recruitment weights).

- RefSeasonWeights:

  Length-nSeason `NumericVector` (search-invariant, precomputed once per
  calendar year).

- SPFromToStock, SPFromFromStock:

  Integer, 1-based stock index, one entry per (to, from) source pair –
  which stock(s)' spawning production each stock's SPR is computed from
  (parallel to `SPFromWeight`).

- SPFromWeight:

  Numeric, one entry per pair – weight applied to the `from` stock's SPR
  contribution to the `to` stock.

- IsSpawnTimeFrac:

  Logical. Whether any stock has a non-zero spawn-time fraction.

- nSeason:

  Integer number of seasons per calendar year.

## Value

A named `List`: per-stock (length nStock) `NumericVector`s NPR0, NPRF,
NPR0_SP, NPRF_SP, SPR0f (unfished SP-per-recruit), SPRFf (fished
SP-per-recruit), Biomass, SBiomass, SProduction, Landings, Discards,
Removals, plus a scalar `F_annual_apical`.
