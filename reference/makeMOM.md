# Utility for making multi-OMs

Converts an OM to a single stock, single fleet MOM.

## Usage

``` r
makeMOM(..., silent = FALSE)
```

## Arguments

- ...:

  An `OM`.

- silent:

  Should messages be printed out to the console?

## Value

A class `MOM` object.

## Superseded

**\[superseded\]** `makeMOM()` is superseded as of MSEtool 4.0.0 and
will be removed in a future release.

## Author

Q. Huynh

## Examples

``` r
MOM <- makeMOM(testOM)
```
