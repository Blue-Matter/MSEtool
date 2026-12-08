# The `advicedata` S4 Class

Stores management advice outputs generated during a model run or
provided as input. Used in the `Advice` slot of a
[data](https://msetool.openmse.com/reference/data-class.md) object and
accessed by
[`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md) when
retrieving the most recent catch limit.

## Usage

``` r
AdviceData()
```

## Value

`AdviceData()` returns a `advicedata` object.

## Slots

- `TAC`:

  A numeric vector, array, or list of Total Allowable Catch (TAC)
  values. When a vector, elements correspond to successive advice years.

- `Effort`:

  A numeric vector, array, or list of advised fishing effort values.
  Structured analogously to `TAC`.

- `Misc`:

  A named list for any additional advice-level metadata (e.g., harvest
  control rule outputs, reference point comparisons).

  `AdviceData()` creates a new `advicedata` object.

## See also

[data](https://msetool.openmse.com/reference/data-class.md),
[`Data()`](https://msetool.openmse.com/reference/Data.md),
[`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md)
