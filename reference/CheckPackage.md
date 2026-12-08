# Check that a required package is installed

Checks if a required package and (if applicable) package version are
installed and if not, provides an error with installation instructions

## Usage

``` r
CheckPackage(pkg, version = NULL, pkg.path = NULL)
```

## Arguments

- pkg:

  Character string with the name of the package

- version:

  Optional. Character string specifying required version number

- pkg.path:

  Optional. Character string specifying the install command. See
  `Examples`

## Value

`TRUE` if the package (and version) is installed; otherwise an error.

## Examples

``` r
# Already installed
CheckPackage("MSEtool")
#> [1] TRUE

if (FALSE) { # \dontrun{
# Not installed
CheckPackage("MadeUp")

# Needs updating
CheckPackage("MSEtool", "99")

# Update and specify installation path
CheckPackage("MSEtool", "99", "pak::pgk_install('blue-matter/MSEtool')")
} # }
```
