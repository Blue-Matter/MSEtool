# Draw the Figures of an MP Called with `plot`

Draw the Figures of an MP Called with `plot`

## Usage

``` r
.MPPlot(plot, Build)
```

## Arguments

- plot:

  The MP's `plot` argument: `TRUE`, `FALSE`, or the names of the figures
  to draw.

- Build:

  A function with no arguments returning a named list of `ggplot`
  objects, with the calculation steps (character vector) in its `Steps`
  attribute and a one-line summary in its `Heading` attribute.

## Value

The named list of `ggplot` objects (all figures, including those not
drawn), or `NULL` when no figures were made. The steps are printed to
the console and the selected figures are drawn.
