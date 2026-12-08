# Warn When Identical MP Functions are Supplied Under Different Names

Compares each MP function with those before it using
[`identical()`](https://rdrr.io/r/base/identical.html), ignoring
bytecode and source references, and warns once listing each MP that
duplicates an earlier one.

## Usage

``` r
.WarnIdenticalMPs(MPs)
```

## Arguments

- MPs:

  Named list of MP functions.

## Value

`NULL` invisibly.
