# Trim Data Object by Final Year

Truncate a `Data` object so that all time-dependent arrays are trimmed
to the specified final year.

## Usage

``` r
DataTrim(Data, Year)
```

## Arguments

- Data:

  A `data` class object containing year-indexed information.

- Year:

  A single numeric value specifying the final year to retain.

  Arrays that are not indexed by `Year` are left unchanged. If the
  supplied year is already the maximum year in the object, the input
  object is returned unchanged. The `Advice` object is preserved from
  the original `Data` object.

  - `Year` must be numeric and of length one.

  - `Year` must be contained in `Years(Data)`.

## Value

A `Data` object where all year-dependent slots include only years less
than or equal to `Year`.

## See also

- [`Years()`](https://msetool.openmse.com/reference/Years.md) for
  extracting available years

openMSE Technical Manual: [Data Passed to the
MP](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-datayear)
