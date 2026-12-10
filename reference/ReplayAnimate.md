# Animate the Plots of an MP Replay

Writes the
[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md) of
each management year to a GIF, so the panels stay in step.

## Usage

``` r
ReplayAnimate(
  Replay,
  Panels = NULL,
  ncol = NULL,
  fps = 2,
  width = NULL,
  height = NULL,
  res = 96,
  file = NULL,
  ...
)
```

## Arguments

- Replay:

  An object returned by
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md).

- Panels:

  Names of the panels to include (`names(Replay$Animations)`), in order.
  `NULL` (default) includes all of them.

- ncol:

  Number of columns. `NULL` (default) puts up to three plots in one row,
  and more in two rows.

- fps:

  Frames (management years) per second.

- width, height:

  Size of each frame in pixels. `NULL` (default) gives 520 x 450 pixels
  per plot, plus room for the timeline and text.

- res:

  Resolution in pixels per inch.

- file:

  Path of the GIF. `NULL` (default) writes a temporary file.

- ...:

  Arguments passed to
  [`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md):
  `Title`, `Subtitle`, `Caption`, `Timeline`, `IndexLabels`, and
  `Modify`.

## Value

A `gif_image` object (see
[`gganimate::gif_file()`](https://gganimate.com/reference/gif_file.html)):
printing it shows the GIF in the viewer, and
[`gganimate::anim_save()`](https://gganimate.com/reference/anim_save.html)
saves it.

## See also

[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md),
[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md),
[`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [792ms]
#> ✔ Initialized hist object [633ms]
#> ✔ Calculated equilibrium unfished conditions [539ms]
#> ✔ Calculated dynamic unfished conditions [44ms]
#> ✔ Optimized catchability (q) for final depletion [72ms]
#> ✔ Calculated MSY reference points [114ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [637ms]
#> ✔ Generated historical data [49ms]
#> ✔ `Simulate()` completed [3.2s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'IndexRate')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [132ms]
#> ✔ [1/1] IndexRate [2.0s]
#> ✔ `Project()` completed [2.2s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
if (requireNamespace('gganimate', quietly = TRUE) && requireNamespace('gifski', quietly = TRUE)) {
  R <- ReplayMP(MSE, 'IndexRate', Sim = 1)
  ReplayAnimate(R, fps = 1)
}
#> Drawing frames ■■■                                7% | ETA: 29s
#> Drawing frames ■■■■                              10% | ETA: 32s
#> Drawing frames ■■■■■■                            17% | ETA: 33s
#> Drawing frames ■■■■■■■■                          23% | ETA: 32s
#> Drawing frames ■■■■■■■■■■                        30% | ETA: 30s
#> Drawing frames ■■■■■■■■■■■■                      37% | ETA: 28s
#> Drawing frames ■■■■■■■■■■■■■■                    43% | ETA: 25s
#> Drawing frames ■■■■■■■■■■■■■■■■                  50% | ETA: 23s
#> Drawing frames ■■■■■■■■■■■■■■■■■                 53% | ETA: 21s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■               60% | ETA: 18s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■             67% | ETA: 16s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■           73% | ETA: 13s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■         80% | ETA:  9s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■        83% | ETA:  8s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% | ETA:  5s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■    97% | ETA:  2s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
# }
```
