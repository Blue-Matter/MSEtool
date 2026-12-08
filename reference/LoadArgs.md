# Load Function Arguments into an Environment

Assigns the default argument values of a function to `envir`, skipping
any argument that already exists in that environment as a non-function
object. Useful during interactive development for populating the
workspace with a function's expected inputs without overwriting
variables already set.

## Usage

``` r
LoadArgs(fun = "Simulate", envir = .GlobalEnv, debug = FALSE)
```

## Arguments

- fun:

  Character string naming a function, or a function object. Default
  `"Simulate"`.

- envir:

  Environment to assign default values into. Default `.GlobalEnv`.

- debug:

  Logical. If `TRUE`, emits a message for each argument indicating
  whether it already exists in `envir` and whether it is being assigned.
  Default `FALSE`.

## Value

`NULL` invisibly. Called for its side effect of populating `envir`.

## Examples

``` r
# Populate the global workspace with the default arguments of [CalcSurvival()],
# without overwriting any variables that are already defined:
if (FALSE) { # \dontrun{
NaturalMortality <- array(0.2, c(1, 5, 1),
  dimnames = list(Sim = 1, Age = 0:4, Year = 2025))   # already set; will not be overwritten
LoadArgs("CalcSurvival")
# FishingMortality, PlusGroup, SpawnTimeFrac, and Semelparous are now
# assigned their defaults in .GlobalEnv; NaturalMortality is unchanged.
} # }
```
