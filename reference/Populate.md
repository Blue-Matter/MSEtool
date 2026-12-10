# Populate Operating Model Components

Generic dispatcher function to populate operating model objects and
their components.

## Usage

``` r
Populate(object, ...)
```

## Arguments

- object:

  An object to populate. The class of `object` determines which
  class-specific `Populate*()` function is called.

- ...:

  Named arguments passed to the appropriate `Populate*()` function. Only
  arguments relevant to the class of `object` are used.

## Value

The populated object, of the same class as `object`.

## Details

Generally, users will not need to use the `Populate*` functions as they
are called internally.

Depending on the class of `object`, the function calls a class-specific
`Populate*()` function that generates stochastic values, fills derived
slots, and checks object structure and contents.

`Populate()` is a wrapper around class-specific population functions.
The following methods may be called depending on the class of `object`:

- [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)

- [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)

- [`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)

- [`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)

- [`PopulateNaturalMortality()`](https://msetool.openmse.com/reference/PopulateNaturalMortality.md)

- [`PopulateMaturity()`](https://msetool.openmse.com/reference/PopulateMaturity.md)

- [`PopulateFecundity()`](https://msetool.openmse.com/reference/PopulateFecundity.md)

- [`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md)

- [`PopulateSpatial()`](https://msetool.openmse.com/reference/PopulateSpatial.md)

- [`PopulateDepletion()`](https://msetool.openmse.com/reference/PopulateDepletion.md)

- [`PopulateProcessError()`](https://msetool.openmse.com/reference/PopulateProcessError.md)

- [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)

- [`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)

- [`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)

- [`PopulateSelectivity()`](https://msetool.openmse.com/reference/PopulateSelectivity.md)

- [`PopulateRetention()`](https://msetool.openmse.com/reference/PopulateRetention.md)

- [`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md)

- [`PopulateObs()`](https://msetool.openmse.com/reference/PopulateObs.md)

- [`PopulateEffortObs()`](https://msetool.openmse.com/reference/PopulateEffortObs.md)

- [`PopulateCatchObs()`](https://msetool.openmse.com/reference/PopulateCatchObs.md)

- [`PopulateIndexObs()`](https://msetool.openmse.com/reference/PopulateIndexObs.md)

- [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

- [`PopulateImp()`](https://msetool.openmse.com/reference/PopulateImp.md)

Each `Populate*()` function has its own documentation detailing which
named arguments it accepts. Users should consult the specific
`Populate*()` help page for information about required slots, default
behavior, and argument descriptions.

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Populating the
Operating Model
(technical)](https://docs.openmse.com/tech-populate-om.html)

## Examples

``` r
# \donttest{
# Populate a full operating model
OM <- Populate(SingleStockOM)
#> ✔ Populated OM [680ms]

# Populate a stock with specific arguments
Stock <- Populate(AlbacoreExStock, nYear = 40, pYear = 20, nSim = 10)

# Populate a fleet using an already-populated stock
Fleet <- Populate(AsympExFleet, Stock = Stock)
# }
```
