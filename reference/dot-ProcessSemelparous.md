# Initialise a Semelparous Mortality Array

Converts the `Semelparous` argument of
[`CalcSurvival()`](https://msetool.openmse.com/reference/CalcSurvival.md)
into a consistently structured array. If `Semelparous` is `FALSE`,
returns a zero array of dimensions `Sim × Age × Year`. Otherwise extends
the supplied array to match `nSim`, `AgeClasses`, and `Years` via
[`Extend()`](https://msetool.openmse.com/reference/Extend.md).

## Usage

``` r
.ProcessSemelparous(Semelparous, nSim = NULL, AgeClasses = NULL, Years = NULL)
```

## Arguments

- Semelparous:

  Either `FALSE` or a numeric array of semelparous mortality-at-age.

- nSim:

  Integer. Number of simulations.

- AgeClasses:

  Numeric vector of age class labels.

- Years:

  Numeric vector of year labels.

## Value

A numeric array with dimensions `Sim × Age × Year` and named dimnames.
