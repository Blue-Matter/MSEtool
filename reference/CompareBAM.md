# Compare BAM and OM Output

Compares key population time series between BAM output and a simulated
operating model (OM), reporting the mean absolute relative error (MARE)
for recruits, total numbers, total biomass, and landings and discards by
fleet.

## Usage

``` r
CompareBAM(
  Stock,
  OM = NULL,
  plot = FALSE,
  thresh = 1,
  save_plots = FALSE,
  outdir = "figures/diagnostics/BAM",
  width = NULL,
  height = NULL
)
```

## Arguments

- Stock:

  Character string matching a stock in `bamExtras`, a list of BAM output
  objects containing elements `rdat` and `dat`, or an object of class
  `BAMdata` as returned by
  [`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md).

- OM:

  Optional OM or `hist` object. If `NULL` (default), one is constructed
  internally via
  [`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md).

- plot:

  Logical. Plot the timeseries for the `OM` and `BAM` output? If
  `plot=FALSE` (default) the plots will only be printed if `MARE>thresh`
  in some years.

- thresh:

  Numeric. MARE threshold (as a percentage) above which a comparison is
  flagged, printed, and plotted. Default `1%`.

- save_plots:

  Logical. If `TRUE`, diagnostic plots are written as PNG files to
  `file.path(outdir, Stock)`, independently of whether they are also
  printed to the active device (see `plot`). Default `FALSE`.

- outdir:

  Character. Base directory for saved plots. Defaults to
  `"figures/diagnostics/BAM"`.

- width, height:

  Numeric. Width/height (inches) passed to
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).
  If `NULL` (default), each plot is sized automatically from its number
  of facet panels: `Recruits`, `Number`, and `Biomass` (single-panel)
  use 6 x 4; `Landings`/`Discards`, which facet by fleet, scale up
  accordingly. Set either to a number to use that fixed size for every
  saved plot instead.

## Value

Invisibly returns a named list with elements `Stock`, `Recruits`,
`Number`, `Biomass`, `Landings`, and `Discards`. Each of these (other
than `Stock`) is a list with elements `df` (long-format data.frame of OM
and BAM values by year), `MARE` (absolute relative error by year), and
`plot` (the `ggplot` diagnostic plot, if generated - see `plot`,
`thresh`, and `save_plots`).

## Details

Series with MARE exceeding `thresh` are plotted automatically.

## See also

[`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md),
[`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md)

openMSE Technical Manual: [Importing
BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)
