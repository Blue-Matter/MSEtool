# Plot Initial/Final Depletion

Histogram of each stock's sampled depletion values (relative to
`Depletion@Reference`, e.g. `"B0"` or `"SB0"`) across simulation
replicates; the `Initial`/`Final` slots of `[Depletion()]`. Both are
shown, side by side, when a stock has both populated.

## Usage

``` r
PlotDepletion(object, byStock = NULL, Stocks = NULL, bins = 15, tol = 0.1)
```

## Arguments

- object:

  [stock](https://msetool.openmse.com/reference/stock-class.md),
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- byStock:

  Logical. Facet by stock? Default `NULL` facets automatically when
  `object` has more than one stock.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- bins:

  Integer. Number of histogram bins. Default `15`.

- tol:

  Numeric. Relative tolerance for flagging a simulation as having missed
  its `Depletion@Initial`/`Final` target – a simulation is flagged when
  `abs(log(achieved / target)) > log(1 + tol)`. Default `0.1` (10%).
  Ignored for
  [stock](https://msetool.openmse.com/reference/stock-class.md)/[om](https://msetool.openmse.com/reference/om-class.md)
  `object` (nothing yet simulated to check against).

## Value

A `ggplot` object, or (for
[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
`object`) a `patchwork` object combining the histogram and trajectory
panels.

## Details

For a [hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) `object`, a
second panel is added below: the actual historical relative-biomass
trajectory (`[B_B0()]` or `[SB_SB0()]`, matching `Depletion@Reference`)
for every simulation, so the sampled targets above can be checked
against what was actually achieved. Where `Depletion@Initial`/`Final`
are specified, the target value for each simulation is overlaid as a
point on its own trajectory at the first/last historical year; a
simulation whose achieved value misses its target by more than `tol`
(relative) is colored red rather than grey, and listed in a warning (via
[`cli::cli_warn()`](https://cli.r-lib.org/reference/cli_abort.html)).
This can legitimately happen – e.g. a low target depletion combined with
selectivity maturing well before maturity, or a `Final` target above the
unfished trajectory (`Unfished@Dynamic`) after a run of poor
recruitment, which no catchability can reach; the warning lists these
separately.
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
performs the same check itself, recording any misses to `Hist@Log` (see
[`Log()`](https://msetool.openmse.com/reference/Log.md)) rather than
printing them.

For stocks linked by `SRR@SPFrom`, the `Final` target of the source
stock applies to the linked group, and is shown in its own panel
labelled by the group's stocks: with `Reference = "B0"` the trajectory
is the total biomass of the group relative to its total B0, and with
`Reference = "SB0"` it is the spawning biomass of the source stock(s)
relative to their SB0. `Initial` targets are shown and checked for each
stock.

## See also

[`Depletion()`](https://msetool.openmse.com/reference/Depletion.md),
[`B_B0()`](https://msetool.openmse.com/reference/relative_ref.md),
[`SB_SB0()`](https://msetool.openmse.com/reference/relative_ref.md),
[`PlotSRR()`](https://msetool.openmse.com/reference/PlotSRR.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md)
