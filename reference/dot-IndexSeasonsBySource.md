# Map a Per-Selected-Index `IndexSeasons` List to [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)'s Per-Slot Form

Map a Per-Selected-Index `IndexSeasons` List to
[`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)'s
Per-Slot Form

## Usage

``` r
.IndexSeasonsBySource(Data, IndexSource, Indices, IndexSeasons)
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object
  (before aggregation).

- IndexSource, Indices:

  See
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

- IndexSeasons:

  `NULL`, an integer vector, or a list with one element per selected
  index; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

`IndexSeasons` unchanged unless it is a list, in which case a list with
one element per `IndexSource` slot, each a list with one element per
index in that slot (`NULL` for unselected indices).
