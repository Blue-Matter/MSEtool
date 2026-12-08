# Import Stock Object from Excel file

Imports a Stock Object from a correctly formatted Excel file.

## Usage

``` r
XL2Stock(name = NULL, cpars = NULL, msg = TRUE)
```

## Arguments

- name:

  Name of the OM Excel file. Provide full file path if not in current
  directory.

- cpars:

  An optional list of custom parameters (single parameters are a vector
  nsim long, time series are a matrix nsim rows by nyears columns)

- msg:

  Should messages be printed?

## Value

An object of class Stock

## Details

An error message will alert if any slots are missing values, or if the
Excel file is missing the required tabs.

## Superseded

**\[superseded\]** `XL2Stock()` is superseded as of MSEtool 4.0.0 and
will be removed in a future release.

## Author

A. Hordyk
