# Calculate Fleet-Specific Weight-at-Age from Selectivity- (and Retention-) at-Length

Derives a fleet's weight-at-age schedule by weighting weight-at-length
by selectivity-at-length (and, if `Retention` is supplied,
retention-at-length too) over the age-length distribution, i.e.
`W_fleet(a) = sum_L[ P(L|a) sel(L) ret(L) W(L) ] / sum_L[ P(L|a) sel(L) ret(L) ]`
(`ret(L) = 1` everywhere if `Retention` is not supplied). This mirrors
how Stock Synthesis derives its internal `SelWt`/`RetWt`
weight-at-age-by-fleet quantities, so that catch biomass matches between
the two models – see
[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
for how the two calls (with and without `Retention`) populate
`WeightFleetSelected` and `WeightFleetRetained` respectively. Falls back
to `Weight@MeanAtAge` wherever the selectivity- or weight-at-length
schedules, or the age-length key, are unavailable.

## Usage

``` r
.CalcFleetWeightAtAge(
  Selectivity,
  Weight,
  Length,
  Retention = NULL,
  Fallback = NULL
)
```

## Arguments

- Selectivity:

  A populated
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object.

- Weight:

  A populated
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object.

- Length:

  A populated
  [length](https://msetool.openmse.com/reference/length-class.md) object
  supplying the age-length key (`Length@ALK`).

- Retention:

  A populated
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object, or `NULL` (default) to weight by selectivity only.

- Fallback:

  Optional precomputed
  `.AtSize2AtAge(Weight, Length, allow_shortcut=FALSE)` result, reused
  as-is instead of recomputed.

## Value

`array`. `Sim x Age x Year` fleet weight-at-age.
