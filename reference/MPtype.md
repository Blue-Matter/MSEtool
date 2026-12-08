# Management Procedure Type

Management Procedure Type

## Usage

``` r
MPtype(MPs = NA)
```

## Arguments

- MPs:

  A vector of MP names. If none are provided function is run on all
  available MPs

## Value

A data.frame with MP names, management type (e.g "Input", "Output") and
management recommendations returned by the MP (e.g, TAC (total allowable
catch), TAE (total allowable effort), SL (size-selectivity), and/or or
Spatial)

## See also

[`Required()`](https://msetool.openmse.com/reference/Required.md)

## Examples

``` r
if (FALSE) { # \dontrun{
library(openMSE)
MPtype(c("AvC", "curE", "matlenlim", "MRreal", "FMSYref"))
} # }

```
