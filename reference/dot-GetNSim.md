# Get maximum number of simulations

Recursively searches an object for simulation dimension names and
returns the highest value found, or `nSim` if none are found.

## Usage

``` r
.GetNSim(object, nSim = NULL)
```

## Arguments

- object:

  An S4 object, list, or numeric array with a `Sim` dimname.

- nSim:

  Integer or `NULL`. A baseline value to compare against.

## Value

The maximum number of simulations found, or `nSim` if none.
