# Save an Object to Disk

A wrapper for [`saveRDS()`](https://rdrr.io/r/base/readRDS.html) that
automatically creates the required directory structure and prints a
informational message to the console.

## Usage

``` r
Save(object, path = NULL, overwrite = FALSE, ...)
```

## Arguments

- object:

  Any R object to save.

- path:

  Character. File path including file name and extension (e.g.,
  `"results/my_om.rds"`). If `NULL` (default), a temporary file path is
  generated via [`tempfile()`](https://rdrr.io/r/base/tempfile.html).

- overwrite:

  Logical. If `FALSE` (default), an error is thrown if `path` already
  exists. Set to `TRUE` to overwrite an existing file.

- ...:

  Additional arguments passed to
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html).

## Value

Invisibly returns the full file path of the saved object.

## See also

[`saveRDS()`](https://rdrr.io/r/base/readRDS.html)

## Examples

``` r
x <- list(a = 1, b = 2)
path <- Save(x, path = tempfile(fileext = ".rds"))
#> ℹ Saving "x" of class <list> to "/tmp/RtmpoLWI7K/file23f543ee9c41.rds"
path
#> [1] "/tmp/RtmpoLWI7K/file23f543ee9c41.rds"
```
