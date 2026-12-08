# Identify the Model Function for an Object

Attempts to identify the model function associated with `object` by
matching the names of `object@Pars` against the formal arguments of
candidate model functions returned by the relevant `*Models()` function.
Formals with a default value are optional: a model matches when every
supplied parameter is a formal and every formal without a default is
supplied. If several models match, the one with the fewest omitted
optional formals is chosen; a tie is an error. If `object@Model` is
already a function it is returned directly. Returns `NULL` if `Pars` is
empty or contains `NA`.

## Usage

``` r
.FindModel(
  object,
  ignore = c("Ages", "MeanLength", "Length", "Weight", "nage", "AtAge", "MaxLen", "S0",
    "S", "R0", "RecFrac"),
  doCheck = TRUE
)
```

## Arguments

- object:

  An S4 object with slots `Model` and `Pars`.

- ignore:

  Character vector of formal argument names to exclude from matching.
  Defaults to common auxiliary arguments such as `"Ages"`, `"Length"`,
  `"Weight"`, etc.

- doCheck:

  Logical. If `TRUE` (default), calls
  [`.CheckModel()`](https://msetool.openmse.com/reference/dot-CheckModel.md)
  and throws an informative error when no matching model is found.

## Value

A character string naming the matched model function, a function object
if `object@Model` is already a function, or `NULL` if `Pars` is empty or
`NA`.
