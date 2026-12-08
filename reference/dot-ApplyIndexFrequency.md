# Thin an Index Time Series to a Given Sampling Frequency

Simulates irregular index monitoring in the projection period by setting
observations to `NA` according to `IndexFreq`. The historical period
(`Years <= YearLH`) is always left untouched.

## Usage

``` r
.ApplyIndexFrequency(IndexHist, IndexFreq, YearLH, YearCur, Years)
```

## Arguments

- IndexHist:

  `[nSelected x nYear]` matrix of index values (negative values are
  first set to `NA`).

- IndexFreq:

  Positive integer vector, length `nSelected`; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).
  Indices with `IndexFreq == 0` are dropped from the returned matrix.

- YearLH, YearCur, Years:

  See
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md)/`Data@YearLH`,
  `max(Data@Years)`, `Data@Years`.

## Value

A `[sum(IndexFreq != 0) x nYear]` matrix.
