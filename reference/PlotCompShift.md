# Validate `Shift` for Composition Data

Diagnostic plot comparing three catch-at-age or catch-at-size
proportions-at-bin curves: the true (OM-predicted) composition, the
composition expected once
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)'s
`Shift` slot is applied to the true composition, and the simulated
observed composition actually drawn by the Dirichlet-Multinomial
sampler. Useful for confirming that a configured `Shift` tilts the
sampled composition in the expected direction (e.g. towards larger sizes
or older ages) before running a full MSE.

## Usage

``` r
PlotCompShift(
  Hist,
  sim = 1,
  i = 1,
  type = c("LandingsAtSize", "DiscardsAtSize", "LandingsAtAge", "DiscardsAtAge"),
  fleets = NULL,
  years = NULL,
  nYears = 4
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object,
  i.e. the output of
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- sim:

  Integer. Simulation replicate to plot.

- i:

  Integer or character. Stock complex index or name (as in
  `names(Hist@OM@Complexes)`). Default `1`.

- type:

  Character. One of `"LandingsAtSize"`, `"DiscardsAtSize"`,
  `"LandingsAtAge"`, or `"DiscardsAtAge"`.

- fleets:

  Character vector of fleet names to include, or `NULL` (default) to
  include all fleets with non-empty `Shift`.

- years:

  Numeric vector of calendar years to include, or `NULL` (default) to
  use the last `nYears` historical years.

- nYears:

  Integer. Number of most recent historical years to plot when
  `years = NULL`. Default `4`. Ignored if `years` is supplied.

## Value

A `ggplot` object (invisibly plotted), faceted by `Fleet` and `Year`,
with the true, expected-shifted, and observed proportions overlaid as
lines.

## Details

The true composition q is `Hist@LandingsAtSize`/`@LandingsAtAge` (or the
`Discards` equivalent), summed over stocks and areas within complex `i`,
and normalised to proportions within each fleet and year.

The expected shifted composition is computed directly from `Shift`
(`Hist@OM@Obs[[i]][[fleet]]@<type>@Shift`) as \\q_b' = q_b
\exp(\mathrm{Shift}\_b) / \sum_b q_b \exp(\mathrm{Shift}\_b)\\. This is
the expected composition of the observed draw (`ESS` and `Theta` set its
variance, not its mean).

The observed composition is the corresponding slot of
`Hist@Data[[sim]][[i]]`, i.e. the actual noisy Dirichlet-Multinomial
draw, also normalised to proportions. All three series are drawn from
the same replicate `sim`.
