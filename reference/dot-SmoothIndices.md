# Optionally Smooth Each Row of an Index Matrix

Optionally Smooth Each Row of an Index Matrix

## Usage

``` r
.SmoothIndices(IndexHist, Smooth, ENPMult)
```

## Arguments

- IndexHist:

  `[nSelected x nYear]` matrix of index values.

- Smooth:

  Logical; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

- ENPMult:

  Passed to
  [`SmoothSeries()`](https://msetool.openmse.com/reference/SmoothSeries.md);
  see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

A `[nSelected x nYear]` matrix, smoothed row-wise when `Smooth = TRUE`,
otherwise `IndexHist` unchanged. Rows with fewer than 4 positive values,
or whose loess fit fails, are returned unsmoothed.
