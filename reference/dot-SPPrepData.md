# Prepare Annual Catch and Index Data for a Surplus Production Model

Prepare Annual Catch and Index Data for a Surplus Production Model

## Usage

``` r
.SPPrepData(
  Data,
  Indices,
  IndexSource,
  IndexFreq,
  IndexWeight,
  IndexSeasons,
  IndexUnits,
  CatchType,
  FitYears
)
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- Indices, IndexSource, IndexFreq, IndexWeight, IndexSeasons:

  Index selection, as in
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).
  `IndexWeight` is normalised to a mean of `1`.

- IndexUnits:

  Character vector of index `Units` to use: one or both of `'Biomass'`
  and `'Number'`. Indices with other units (including `'Recruitment'`)
  are excluded. Indices with no units are assumed to be in biomass.

- CatchType:

  Character. The catch the model is fitted to: `'Removals'` (landings
  plus discards, default) or `'Landings'`.

- FitYears:

  `NULL` (default) fits from the first year with catch data to the last
  data year. Otherwise a single number (fit to that many most recent
  years) or a vector of consecutive years. Missing catch after the first
  fitted year is set to `0`.

## Value

A list with `Years` (fitted years), `Catch` (fitted catch), `Landings`,
`Discards` (annual totals over all years), `AllYears`, `Index`, `CV`
(`[nFitYear x nIndex]`), `Timing`, `Weight`, `Name`, `Source`
(`'Survey'` or `'CPUE'`), `Units`, `YearLH`, `LastDataYear`, and `Log`
(character vector of assumptions).
