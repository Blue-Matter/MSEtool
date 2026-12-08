# Calculate the Unfished Spatial Distribution

Computes the unfished spatial distribution for each simulation, age
class, and time step from `Spatial@Movement`. The result is stored in
`Spatial@UnfishedDist`.

## Usage

``` r
CalcUnfishedDist(
  Spatial,
  Ages = NULL,
  Years = NULL,
  Number = NULL,
  Survival = NULL
)
```

## Arguments

- Spatial:

  A [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)
  object with a populated `Movement` slot. The `Movement` array must
  have dimensions `Sim × FromArea × ToArea × Age × Year`.

- Ages:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object
  supplying age class labels. If `NULL` (default),
  [`DefaultAges()`](https://msetool.openmse.com/reference/DefaultAges.md)
  is used.

- Years:

  Numeric vector of time steps. If `NULL` (default),
  [`DefaultYears()`](https://msetool.openmse.com/reference/DefaultAges.md)
  is used.

- Number:

  Optional unfished numbers-at-age, `Sim × Age × Year`, summed over
  areas.

- Survival:

  Optional unfished survival-at-age over one time step,
  `Sim × Age × Year`.

## Value

`Spatial` with `Spatial@UnfishedDist` populated as a named
`Sim × Area × Age × Year` array.

## Details

For a single-area model, all values are set to 1. For multi-area models
the distribution is the equilibrium reached when the movement matrices
of a calendar year are repeated indefinitely, following each cohort
through the time steps of the year. Movement is applied as in the
population dynamics: fish of age \\a\\ in time step \\t\\ are
distributed as \$\$\boldsymbol{\pi}\_{a,t} = \boldsymbol{\pi}\_{a-1,t-1}
\mathbf{M}\_{a,t}\$\$ where \\t-1\\ is the previous time step within the
repeated annual cycle.

- **Age-invariant movement** (`Movement` Age dimension = 1): all ages
  share the periodic stationary distribution of the annual cycle of
  movement matrices. For annual models this is the stationary
  distribution of the movement matrix
  ([`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md)).

- **Age-varying movement** (`Movement` Age dimension \> 1): recruits
  take the age-0 distribution in `Spatial@UnfishedDist[, , 1, ]` when it
  is populated, otherwise the periodic stationary distribution of the
  age-0 movement matrices. Older ages follow the cohort recursion above.
  The plus group combines fish entering from the previous age class with
  fish remaining in the plus group. When `Number` and `Survival` are
  supplied, these are weighted by their unfished numbers; otherwise the
  plus group takes the periodic stationary distribution of its own
  movement matrices.

The distribution is calculated for each calendar year in the `Year`
dimension of `Movement` (or of `Number`, when supplied), with all time
steps of that year.

## See also

[`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md),
[`FitMovement()`](https://msetool.openmse.com/reference/FitMovement.md),
[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)

openMSE Technical Manual: [Unfished Spatial
Distribution](https://docs.openmse.com/tech-unfished.html#sec-tech-unfished-spatial)
