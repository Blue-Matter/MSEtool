# Performance Metric Accessors

Access and replace the slots of
[pm](https://msetool.openmse.com/reference/pm-class.md) objects.

## Usage

``` r
Caption(x)

Caption(x) <- value

Mean(x)

Mean(x) <- value

MPs(x)

MPs(x) <- value

Prob(x)

Prob(x) <- value

Stat(x)

Stat(x) <- value
```

## Arguments

- x:

  A [pm](https://msetool.openmse.com/reference/pm-class.md) object, or
  another S4 object with the corresponding slot. `Mean()` also applies
  to [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  and
  [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
  objects, and `MPs()` to
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects.

- value:

  The value to assign to the slot.

## Value

- `Stat()`, `Prob()`, and `Mean()` on a
  [pm](https://msetool.openmse.com/reference/pm-class.md) object convert
  the named `Sim x Stock x MP` (or `Stock x MP`) array to a tidy data
  frame via
  [`Array2DF()`](https://msetool.openmse.com/reference/array_df_conversion.md).
  On other objects they return the slot value.

- `Caption()` and `MPs()` return the value stored in the named slot of
  `x`.

- Replacement functions return `x` with the named slot updated to
  `value`.

## See also

[`PM()`](https://msetool.openmse.com/reference/PM.md),
[`PerformanceMetric()`](https://msetool.openmse.com/reference/PerformanceMetric.md)

openMSE Technical Manual: [The pm
Object](https://docs.openmse.com/results-performance-metrics.html#sec-performance-pm)

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
