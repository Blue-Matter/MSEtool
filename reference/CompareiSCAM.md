# Compare iSCAM and OM Output

`CompareiSCAM()` is not currently available. The iSCAM importer is not
yet implemented, and calling this function returns an error. Please
contact Blue Matter support (<adrian@bluematterscience.com>) for help
building an operating model from an iSCAM assessment.

## Usage

``` r
CompareiSCAM(
  iSCAMdir,
  OM = NULL,
  sim = 1,
  plot = FALSE,
  thresh = 1,
  save_plots = FALSE,
  outdir = "figures/diagnostics/iSCAM",
  width = NULL,
  height = NULL,
  silent = FALSE
)
```

## Arguments

- iSCAMdir:

  Character string giving the path to a directory containing iSCAM
  output files, or a list already returned by
  [`load.iscam.files()`](https://msetool.openmse.com/reference/iSCAM.md).

- OM:

  Optional [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- sim:

  Integer. Simulation index used to select the OM simulation row.
  Default `1`.

- plot:

  Logical. Plot the timeseries for the `OM` and `iSCAM` output? If
  `FALSE` (default) plots are only printed if MARE exceeds `thresh`.

- thresh:

  Numeric. MARE threshold (percentage) above which a comparison is
  flagged and plotted. Default `1`.

- save_plots:

  Logical. If `TRUE`, diagnostic plots are written as PNG files to
  `file.path(outdir, Stock)`. Default `FALSE`.

- outdir:

  Character. Base directory for saved plots. Defaults to
  `"figures/diagnostics/iSCAM"`.

- width, height:

  Numeric. Passed to
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html);
  `NULL` (default) sizes automatically.

- silent:

  Logical; suppress informational output. Default `FALSE`.

## Value

None. The function stops with an error.

## See also

[`ImportiSCAM()`](https://msetool.openmse.com/reference/ImportiSCAM.md)
