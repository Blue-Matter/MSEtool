# Plot the Stock-Recruit Relationship

`PlotSRR()` plots stock-recruit curve (`PlotSRRCurve()`) and the
recruitment deviations
([`PlotRecDevs()`](https://msetool.openmse.com/reference/PlotRecDevs.md).

## Usage

``` r
PlotSRR(
  object,
  Sim = NULL,
  byStock = FALSE,
  Stocks = NULL,
  nPoints = 50,
  probs = c(0.05, 0.95)
)

PlotSRRCurve(
  object,
  Sim = NULL,
  byStock = FALSE,
  Stocks = NULL,
  nPoints = 50,
  probs = c(0.05, 0.95)
)
```

## Arguments

- object:

  A
  [stock](https://msetool.openmse.com/reference/stock-class.md)/[om](https://msetool.openmse.com/reference/om-class.md)/[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations and adds a `probs`
  quantile ribbon (unless `nSim == 1`).

- byStock:

  Logical. `FALSE` (default) draws each stock as its own colored line;
  `TRUE` facets by `Stock`. Ignored for a bare `Stock` (always a single
  curve).

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks). Ignored for a bare `Stock`.

- nPoints:

  Integer. Number of spawning-production values to evaluate the curve
  at. Default `50`.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`.

## Value

`PlotSRRCurve()` returns a `ggplot` object; `PlotSRR()` returns a
`patchwork` object.

## Details

`PlotSRRCurve()` plots recruitment against spawning production,
evaluating each stock's `SRR` model (`[SRR()]`) at the last available
calendar year. When `object` has more than one simulation, the median
curve is drawn with a `probs` quantile ribbon.

A bare [stock](https://msetool.openmse.com/reference/stock-class.md)
`object` plots relative recruitment (`R/R0`) against relative spawning
production using the stock's SRR model function (`SRR@Model`, e.g.
[`BevertonHolt()`](https://msetool.openmse.com/reference/SRRModels.md))
evaluated at `S0 = R0 = 1`.

An [om](https://msetool.openmse.com/reference/om-class.md),
[hist](https://msetool.openmse.com/reference/hist-class.md), or
[mse](https://msetool.openmse.com/reference/mse-class.md) `object`
instead plots the absolute curve (real recruitment against real spawning
production, using `SP0` and `R0`).

## See also

[`SRR()`](https://msetool.openmse.com/reference/SRR.md),
[PlotRecDevs](https://msetool.openmse.com/reference/PlotRecDevs.md),
[`PlotDepletion()`](https://msetool.openmse.com/reference/PlotDepletion.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md)
