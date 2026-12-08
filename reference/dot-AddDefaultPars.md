# Add Default Values for Omitted Optional Model Parameters

Appends the model's default value for every optional formal argument of
the matched model that is missing from `object@Pars`.

## Usage

``` r
.AddDefaultPars(
  object,
  ignore = c("Ages", "MeanLength", "Length", "Weight", "nage", "AtAge", "MaxLen", "S0",
    "S", "R0", "RecFrac")
)
```

## Arguments

- object:

  An S4 object with slots `Model` and `Pars`.

- ignore:

  Character vector of formal argument names to exclude.

## Value

The `Pars` list with defaults added.
