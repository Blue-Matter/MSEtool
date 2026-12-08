# Resolve Management Procedures to a Named List of Functions

Accepts a character vector of MP function names, a named list of MP
functions, or a list mixing both. Character elements are looked up with
[`get()`](https://rdrr.io/r/base/get.html) and named by themselves
unless a name is given; function elements must be named. Warns via
[`.WarnIdenticalMPs()`](https://msetool.openmse.com/reference/dot-WarnIdenticalMPs.md)
if the same function is supplied under more than one name, and validates
each with
[`.CheckMPClass()`](https://msetool.openmse.com/reference/dot-CheckMPClass.md).

## Usage

``` r
.ResolveMPs(MPs)
```

## Arguments

- MPs:

  Character vector, or list of character strings and/or functions.

## Value

A named list of MP functions.
