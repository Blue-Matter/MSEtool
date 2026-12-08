# Default Performance Metrics for `MSE2Slick()`

The default `PMs` list used by
[`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md)
(and, unless overridden, by every one of its
`BoxplotPMs`/`QuiltPMs`/`SpiderPMs`/`TradeoffPMs` panel-specific
arguments) when none is supplied: four metrics, chosen to give a
reasonably complete first look at a set of MPs without the caller having
to assemble a `PMs` list themselves.

## Usage

``` r
DefaultSlickPMs()
```

## Value

A list of performance-metrics, in the shape
[`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md)'s
`PMs` argument expects.

## Details

- [`PM_Yield()`](https://msetool.openmse.com/reference/PM.md): mean
  projected catch, on its natural (biomass) scale; in the `Spider` it is
  relative to the highest value among the MPs.

- [`PM_AAVY()`](https://msetool.openmse.com/reference/PM.md): average
  annual variability in the TAC, i.e. how much the TAC changes between
  management cycles; also natural-scale.

- [`PM_Status()`](https://msetool.openmse.com/reference/PM.md): the
  joint probability that a stock/complex is neither overfished nor
  experiencing overfishing (`P(SB > SBMSY & F < FMSY)`).

- [`PM_Safety()`](https://msetool.openmse.com/reference/PM.md) with
  `Lim = 0.4`: the probability that `SB/SBMSY` never drops below 40% at
  any point in the projection.

Pass your own list to `MSE2Slick(PMs = ...)` to override this entirely,
or start from `DefaultSlickPMs()` and append/replace entries (see
[`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md)'s
Details section).

## See also

[`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md),
[PM](https://msetool.openmse.com/reference/PM.md)

openMSE Technical Manual: [Visualizing Performance with
Slick](https://docs.openmse.com/performance.html#sec-performance-slick)
