# Compare an Imported Operating Model with the Assessment

`CompareImport()` checks that the historical dynamics of an operating
model imported from a stock assessment (with
[`Import()`](https://msetool.openmse.com/reference/Import.md) or a
framework importer such as
[`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md),
[`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md),
[`ImportJJM()`](https://msetool.openmse.com/reference/ImportJJM.md),
[`ImportFRASAM()`](https://msetool.openmse.com/reference/ImportFRASAM.md),
[`ImportWHAM()`](https://msetool.openmse.com/reference/ImportWHAM.md),
or
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md))
reproduce the assessment. It simulates the historical period and
compares the OM with the assessment stored in `OM@Misc$Assessment`.

## Usage

``` r
CompareImport(
  x,
  sim = 1,
  plot = FALSE,
  thresh = 1,
  save_plots = FALSE,
  outdir = "figures/diagnostics",
  width = NULL,
  height = NULL,
  silent = FALSE
)
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object
  returned by an assessment importer, or the
  [hist](https://msetool.openmse.com/reference/hist-class.md) object
  from `Simulate(OM)`.

- sim:

  Integer. Simulation to compare. Default `1`.

- plot:

  Logical. Print all plots? If `FALSE` (default), plots are only printed
  when an error exceeds `thresh`.

- thresh:

  Numeric. Absolute relative error threshold (%) above which a
  comparison is flagged and plotted. Default `1`.

- save_plots:

  Logical. Save plots as PNG files in `outdir`?

- outdir:

  Character. Directory for saved plots. Plots are saved in a
  sub-directory for each stock.

- width, height:

  Numeric. Passed to
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

- silent:

  Logical. Suppress messages?

## Value

Invisibly, the
[hist](https://msetool.openmse.com/reference/hist-class.md) object, so
the OM does not need to be simulated again. The comparison is in
`Hist@Misc$Compare`: a list by stock, each with an element for each
compared quantity (`df`, the OM and assessment values; `MARE`, the
absolute relative error (%) by year) and `Summary`, the maximum absolute
relative error (%) of each quantity.

## Details

Each quantity available in the stored assessment is compared, by stock
and fleet:

- `Number`: numbers-at-age. For seasonal OMs, the numbers in the OM age
  classes (one per time step) are summed into the assessment's annual
  ages.

- `SBiomass`: spawning biomass, if reported.

- `Recruits`: recruitment (numbers at the first age class).

- `SProduction`: spawning production (e.g., egg production) reported by
  the assessment, or, if not reported, calculated from the assessment
  numbers-at-age and fecundity-at-age.

- `Biomass`: total biomass, if reported.

- `Landings`, `Discards`: by fleet, if reported, in biomass or numbers.
  If landings are not reported, the predicted catch-at-age multiplied by
  the fleet weight-at-age is used.

- `F`: total apical fishing mortality (after any process error
  adjustment; see `ProcError` in
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md)).

Catch reported for all stocks combined (e.g. both sexes of an SS3 model)
is compared with the OM catch summed over stocks. Differences within the
rounding of the reported values have no error (e.g. SS3 discards, the
difference of the dead and retained catch printed to six significant
digits).

The absolute relative error (%) is calculated for each year, and plots
are printed for any quantity with errors above `thresh`. Values set by
recruitment deviations the OM generated for historical years (years
whose recruitment the assessment did not estimate) have no error (`NA`):
recruitment in those years, numbers-at-age of the cohorts recruited in
them (and the plus group once one of these cohorts enters it), and
spawning output, spawning production, biomass and catch from the first
of those years on. The plots show the OM values in all years.

## See also

[`Import()`](https://msetool.openmse.com/reference/Import.md),
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md)

openMSE Technical Manual: [Checking the
Import](https://docs.openmse.com/om-import.html#sec-om-import-compare)
