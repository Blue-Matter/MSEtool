# Internal OM Initilization

Internal helper that initializes an
[`OM()`](https://msetool.openmse.com/reference/OM.md) object prior to
simulation.

## Usage

``` r
.StartUp(OM, nSim = NULL, silent = FALSE)
```

## Arguments

- OM:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) object.

- nSim:

  Optional integer specifying the maximum number of simulations to set
  in the OM (`nSim` must be \< `OM@nsim` to have any impact). If `NULL`,
  the number of simulations is unchanged.

- silent:

  Logical. Currently unused. Included for future support of suppressed
  messaging.

## Value

An initialized [`OM()`](https://msetool.openmse.com/reference/OM.md)
object.
