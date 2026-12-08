# Convert Mean-at-Size to Mean-at-Age, Weighted by Selectivity

Like
[`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md),
but weights the age-length key by a second object's at-size schedule
(typically selectivity) before collapsing to age, i.e.
`object(age) = sum_L[ P(L|age) Weighting(L) object(L) ] / sum_L[ P(L|age) Weighting(L) ]`.
This avoids biasing the at-age result toward the unconditional
population length distribution at age when `object` (e.g. retention) is
only meaningful conditional on capture, and capture is itself
size-selective. Falls back to the unweighted
[`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md)
result wherever the weighted ratio is non-finite (e.g. no weight in that
age class) or `Weighting`'s at-size schedule is unavailable.

## Usage

``` r
.WeightedAtSize2AtAge(object, Weighting, Length, Fallback = NULL)
```

## Arguments

- object:

  An S4 object with `MeanAtLength`/`MeanAtWeight` and `MeanAtAge` slots
  (e.g. a
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  or [weight](https://msetool.openmse.com/reference/weight-class.md)
  object).

- Weighting:

  An S4 object supplying the weighting at-size schedule (e.g. a
  populated
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object).

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  supplying the ALK/AWK.

## Value

`object` with `object@MeanAtAge` populated.
