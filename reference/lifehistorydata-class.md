# `lifehistorydata` Class

Groups the biological life-history components required to describe
population dynamics. Each slot holds a dedicated sub-object defining the
model and parameters for that process. Used in the `LifeHistory` slot of
a [data](https://msetool.openmse.com/reference/data-class.md) object.

## Usage

``` r
LifeHistoryData()
```

## Value

`LifeHistoryData()` returns a `lifehistorydata` object.

## Details

A `lifehistorydata` object describes the life history of one stock.
`Data@LifeHistory` is an object, or a list of objects named by stock
(see [`Data()`](https://msetool.openmse.com/reference/Data.md)). Each
component is described by `Pars` and `Model`, or by `MeanAtAge` or
`MeanAtLength`. The uncertainty of a parameter is a `Pars` entry named
`<parameter>_CV`, e.g. `Linf_CV`.

In simulated data, the components are the values observed in the last
historical year with the error given by
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md);
`Pars` hold numbers, and components without observation error are empty.
The same values are used in projection years.

`LifeHistoryData()` creates a new `lifehistorydata` object.

## Slots

- `Ages`:

  An object of class
  [ages](https://msetool.openmse.com/reference/ages-class.md) defining
  the age structure of the population (minimum age, maximum age,
  plus-group).

- `Length`:

  An object of class
  [length](https://msetool.openmse.com/reference/length-class.md)
  defining the growth model (e.g., von Bertalanffy) and length-at-age
  parameters.

- `Weight`:

  An object of class
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  defining the weight-at-age or length–weight relationship.

- `NaturalMortality`:

  An object of class
  [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  defining natural mortality rates, which may be age-, size-, or
  time-varying.

- `Maturity`:

  An object of class
  [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  defining maturity-at-age or maturity-at-length schedules.

- `Fecundity`:

  An object of class
  [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  defining fecundity-at-age or fecundity-at-length relationships.

- `SRR`:

  An object of class
  [srr](https://msetool.openmse.com/reference/srr-class.md) defining the
  stock–recruitment relationship (e.g., Beverton–Holt, Ricker) and
  associated parameters.

- `Spatial`:

  An object of class
  [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  defining the spatial structure of the population, including movement
  and area allocation.

- `Depletion`:

  An object of class
  [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  holding the depletion in the final historical year (`Final`) and its
  reference (`Reference`).

- `Misc`:

  A named list for any additional life-history metadata.

## See also

[data](https://msetool.openmse.com/reference/data-class.md),
[`Data()`](https://msetool.openmse.com/reference/Data.md)

openMSE Technical Manual: [The Operating Model:
Data](https://docs.openmse.com/overview-objects.html#sec-primaryobjects-data)
