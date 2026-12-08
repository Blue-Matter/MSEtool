# Project a Fitted Surplus Production Model

Project a Fitted Surplus Production Model

## Usage

``` r
.ProjectSP(Fit, Value, Type, B0 = utils::tail(Fit$B, 1))
```

## Arguments

- Fit:

  An `spfit` object.

- Value:

  Numeric vector, one per projection year: the catch (`Type = 0`) or
  fishing mortality (`Type = 1`).

- Type:

  Integer vector the same length as `Value`.

- B0:

  Biomass at the start of the first projection year. Default is the
  biomass after the last fitted year.

## Value

A list with `B` (length `length(Value) + 1`), `F`, and `Catch`.
