# Populate an Operating Model

Populate a complete operating model (`om` object) by populating all
component objects (stocks, fleets, observation models, and derived
structures), performing internal consistency checks, and initializing
simulation-specific values.

## Usage

``` r
PopulateOM(
  OM,
  silent = FALSE,
  force = FALSE,
  standardize_effort = TRUE,
  adjust_fecundity = TRUE
)
```

## Arguments

- OM:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) object to
  populate.

- silent:

  Logical. If `TRUE`, suppress informational messages and warnings
  during population.

- force:

  Logical. If `TRUE`, force re-population even if the internal object
  digest indicates no changes since the last call.

- standardize_effort:

  Logical. Used internally. Apply
  [`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md)?

- adjust_fecundity:

  Logical. Used internally. Apply
  [`AdjustSeasonalFecundity()`](https://msetool.openmse.com/reference/AdjustSeasonalFecundity.md)?

## Value

An [`OM()`](https://msetool.openmse.com/reference/OM.md) object
populated with simulation- and time-specific values.

## Details

This function is typically called internally, but may also be called
directly.

`PopulateOM()` is the top-level population routine for operating models.
It orchestrates population of all model components, including:

- Stocks via
  [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)

- Fleets via
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)

- Implementation models (`imp`)

- Observation models (`obs`)

- Length-based stock transitions (`Herm`), converting `FracAtLength` to
  `Frac` (see [`Herm()`](https://msetool.openmse.com/reference/Herm.md))

For multi-stock `OM`s, projection recruitment deviations are generated
by
[`GenMultiStockRecDevs()`](https://msetool.openmse.com/reference/GenMultiStockRecDevs.md).
Each stock's deviations have standard deviation `SRR@SD` and
autocorrelation `SRR@AC`, and stocks with identical historical
deviations share one projection series. By default, stocks whose
historical deviations were supplied (e.g. imported from an assessment)
are correlated using the correlation of those deviations, and stocks
with generated historical deviations are independent. See
`CorrelatedRecDevs` in
[OMControl](https://msetool.openmse.com/reference/OMControl.md).

To avoid unnecessary recomputation, a digest of the operating model is
checked before population. If the digest is unchanged and
`force = FALSE`, the input object is returned unchanged.

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Populating the
Operating Model
(technical)](https://docs.openmse.com/tech-populate-om.html)

## Examples

``` r
OM <- PopulateOM(SingleStockOM)
#> ✔ Populated OM [396ms]

```
