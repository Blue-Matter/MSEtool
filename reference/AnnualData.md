# Aggregate Seasonal Data to Annual Time Steps

Converts a seasonal
[data](https://msetool.openmse.com/reference/data-class.md) object
(`Seasons > 1`, one row per time step) to one row per calendar year.
Data with `Seasons = 1` is returned unchanged.

## Usage

``` r
AnnualData(Data, IndexSeasons = NULL, CompleteYears = TRUE)
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- IndexSeasons:

  Seasons (integers in `1:Data@Seasons`) averaged to form each annual
  index value. `NULL` (default) uses every season. Either an integer
  vector applied to every index, or a list with elements `Survey` and/or
  `CPUE`, each either an integer vector applied to every index in that
  slot or a list with one element (integer vector, or `NULL` for every
  season) per index. Ignored when `Seasons = 1`.

- CompleteYears:

  Logical. If `TRUE` (default), calendar years with fewer than `Seasons`
  time steps in `Data@Years` (e.g. a partially observed final year) are
  dropped, so a partial year's catch is not read as a low annual catch.

## Value

A [data](https://msetool.openmse.com/reference/data-class.md) object
with `Seasons = 1` and whole-number `Years`. Every aggregated slot has
one row per element of the returned `Years`.

## Details

- `Landings`, `Discards`, `Effort`, and the composition slots
  (`LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`)
  are summed over the seasons of each calendar year. A cell with no
  non-`NA` value in a year stays `NA`. The `CV` of summed catch and
  effort assumes independent errors among seasons.

- `CPUE` and `Survey` values and `CV`s are averaged (simple mean,
  ignoring `NA` and negative values) over the seasons in `IndexSeasons`.
  Index `Ref` values are not modified, and so are assumed to be in the
  units of the aggregated annual index.

The `Advice`, `LifeHistory`, `Exploitation`, and `Reference` slots are
not modified.

## See also

[DataHelpers](https://msetool.openmse.com/reference/DataHelpers.md),
[IndexMPs](https://msetool.openmse.com/reference/IndexMPs.md)
