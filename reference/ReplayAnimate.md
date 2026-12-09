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
#> ✔ Populated OM [726ms]
#> ✔ Initialized hist object [556ms]
#> ✔ Calculated equilibrium unfished conditions [503ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [58ms]
#> ✔ Calculated MSY reference points [147ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [496ms]
#> ✔ Generated historical data [89ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'IndexRate')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [83ms]
#> ✔ [1/1] IndexRate [1.9s]
#> ✔ `Project()` completed [2.1s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
if (requireNamespace('gganimate', quietly = TRUE) && requireNamespace('gifski', quietly = TRUE)) {
  R <- ReplayMP(MSE, 'IndexRate', Sim = 1)
  ReplayAnimate(R, fps = 1)
}
#> Drawing frames ■■■                                7% | ETA: 21s
#> Drawing frames ■■■■                              10% | ETA: 28s
#> Drawing frames ■■■■■■                            17% | ETA: 31s
#> Drawing frames ■■■■■■■■                          23% | ETA: 31s
#> Drawing frames ■■■■■■■■■■                        30% | ETA: 30s
#> Drawing frames ■■■■■■■■■■■                       33% | ETA: 29s
#> Drawing frames ■■■■■■■■■■■■■                     40% | ETA: 27s
#> Drawing frames ■■■■■■■■■■■■■■■                   47% | ETA: 24s
#> Drawing frames ■■■■■■■■■■■■■■■■                  50% | ETA: 24s
#> Drawing frames ■■■■■■■■■■■■■■■■■■                57% | ETA: 20s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■              63% | ETA: 17s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA: 14s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■          77% | ETA: 11s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■        83% | ETA:  8s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% | ETA:  5s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■    97% | ETA:  2s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
# }
```
