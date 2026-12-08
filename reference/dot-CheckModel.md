# Throw an Informative Error When No Model is Found

Called by
[`.FindModel()`](https://msetool.openmse.com/reference/dot-FindModel.md)
when parameter names in `object@Pars` do not match any candidate model.
Constructs an error message directing the user to the relevant
`*Models()` function or advising them to set `Pars = NULL` or supply a
custom function to `Model`.

## Usage

``` r
.CheckModel(object)
```

## Arguments

- object:

  An S4 object with slots `Model` and `Pars`.

## Value

Does not return. Always throws an error via
[`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html).
