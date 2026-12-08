# Apply index unit conversion to selectivity-weighted numbers

Apply index unit conversion to selectivity-weighted numbers

## Usage

``` r
.ApplyIndexUnits(
  SimNumberSelectedList,
  object,
  stocks,
  Units,
  Years,
  sim = NULL,
  nSeasons = 1,
  recruitment_years = NULL
)
```

## Arguments

- SimNumberSelectedList:

  List of `[Sim x Age x Year x Area]` or `[Age x Year x Area]` arrays
  (one per stock).

- object:

  A `hist`-like object with an `@OM` slot.

- stocks:

  Integer vector of stock indices.

- Units:

  One of `"Biomass"`, `"Number"`, or `"Recruitment"`.

- Years:

  Calendar years.

- sim:

  Optional simulation index.

- nSeasons:

  Number of seasons per year.

- recruitment_years:

  Optional calendar years (names or values) with observed recruitment
  index values. When supplied with `nSeasons > 1`, the first non-zero
  age class is matched separately in each of these years (conditioning
  behaviour). When `NULL` and `nSeasons > 1`, the first non-zero age
  class is taken across all years (plot behaviour). When `nSeasons == 1`
  or `sim` is set without `recruitment_years`, the minimum age class is
  used (historical / projection generation behaviour).

## Value

List of arrays in the same format as the input list.
