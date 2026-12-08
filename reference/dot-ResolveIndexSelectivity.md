# Resolve selectivity-at-age arrays for a nominal index

Builds a named list of selectivity arrays (one per stock in the complex)
for use by
[`.CalcNomIndex()`](https://msetool.openmse.com/reference/dot-CalcNomIndex.md)
from `IndexObs@Selectivity`. See
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
for the accepted forms.

## Usage

``` r
.ResolveIndexSelectivity(
  object,
  stocks,
  fleet,
  IndexObs,
  Years,
  sim = NULL,
  nArea = NULL,
  StockNames = NULL
)
```

## Arguments

- object:

  A `hist`-like object with an `@OM` slot.

- stocks:

  Integer vector of stock indices in the complex.

- fleet:

  Character fleet / index name.

- IndexObs:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object.

- Years:

  Calendar years spanned by the selectivity arrays.

- sim:

  Optional simulation index. When set, arrays are sliced to that
  replicate and returned without a `Sim` dimension.

- nArea:

  Number of spatial areas. Defaults to
  [`nArea()`](https://msetool.openmse.com/reference/Dimensions.md) of
  `object`.

- StockNames:

  Optional character vector of stock names (defaults to
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md) for
  `stocks`).

## Value

A list of selectivity arrays, one element per stock in `stocks`.
