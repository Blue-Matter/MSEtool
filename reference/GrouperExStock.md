# Grouper Example Stocks (Female / Male)

A pair of example
[stock](https://msetool.openmse.com/reference/stock-class.md) objects
representing the female and male phases of a monandric protogynous
grouper (*Epinephelus* spp.): every fish is born female, and males arise
only through sex change. Paired via
[HermOM](https://msetool.openmse.com/reference/HermOM.md)'s
[`Herm()`](https://msetool.openmse.com/reference/Herm.md) transition and
the male's `SRR@SPFrom`. Not intended to represent any specific stock;
illustrates [`SRR()`](https://msetool.openmse.com/reference/SRR.md)'s
`SPFrom` cross-stock spawning-production sourcing and
[`Herm()`](https://msetool.openmse.com/reference/Herm.md)'s
age-dependent stock transition together. See
[HermOM](https://msetool.openmse.com/reference/HermOM.md) for the full
worked example.

## Usage

``` r
GrouperFemaleExStock

GrouperMaleExStock
```

## Format

Each is a [stock](https://msetool.openmse.com/reference/stock-class.md)
object with the following slots populated:

- `Name`: `"Example Grouper Female Stock"` /
  `"Example Grouper Male Stock"`.

- `CommonName`: `"Grouper"`.

- `Species`: `"Epinephelus spp."`.

- `Ages`: An [`Ages()`](https://msetool.openmse.com/reference/Ages.md)
  object with `MaxAge = 30`, identical for both stocks - required for
  the [`Herm()`](https://msetool.openmse.com/reference/Herm.md)
  transition, which reclassifies individuals age-for-age between the two
  stocks.

- `Length`: A
  [`Length()`](https://msetool.openmse.com/reference/Length.md) object
  with von Bertalanffy parameters. Males reach a larger asymptotic
  length than females (`Linf` 95-110 cm vs 85-100 cm); `K` (0.10-0.15)
  and `t0` are the same for both.

- `Weight`, `Maturity`, `NaturalMortality`:
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md),
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  (`L50` 45-55 cm), and
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  (`M` 0.12-0.18 yr^-1^) objects, the same for both stocks.

- `SRR`: A [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
  object. The female is self-recruiting with Beverton-Holt steepness `h`
  0.7-0.85, `R0 = 5000`, and log-normal recruitment deviations. The male
  has `R0 = 0` and `SPFrom = "Example Grouper Female Stock"`, so no fish
  are born male; with `ShareSPFrom = TRUE` (default) the male uses the
  female's stock-recruitment parameters and recruitment deviations.

- `Spatial`: matching
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)
  objects for both stocks.

- `Depletion`: the female has a
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  target; the male has none, as its catchability follows the female's
  (see [HermOM](https://msetool.openmse.com/reference/HermOM.md)).

An object of class `stock` of length 1.

## See also

[HermOM](https://msetool.openmse.com/reference/HermOM.md) for the full
worked example (including the
[`Herm()`](https://msetool.openmse.com/reference/Herm.md) transition
curve linking these two stocks),
[`SRR()`](https://msetool.openmse.com/reference/SRR.md) for `SPFrom` and
`ShareSPFrom`,
[stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
for the transition mechanism,
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
for a single-stock example with the full per-slot `Populate*()`
walk-through.

openMSE Technical Manual: [Example Stock
Objects](https://docs.openmse.com/om-built-in.html#sec-examplestocks)

## Examples

``` r
GrouperFemaleExStock
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Example Grouper Female Stock"
#> `CommonName`: "Grouper"
#> `Species`: "Epinephelus spp."
#> 
#> `Ages`: an `?MSEtool::Ages()` Object
#> `Length`: a `?MSEtool::Length()` Object
#> `Weight`: a `?MSEtool::Weight()` Object
#> `NaturalMortality`: a `?MSEtool::NaturalMortality()` Object
#> `Maturity`: a `?MSEtool::Maturity()` Object
#> `Fecundity`: not specified
#> `SRR`: a `?MSEtool::SRR()` Object
#> `Spatial`: a `?MSEtool::Spatial()` Object
#> `Depletion`: a `?MSEtool::Depletion()` Object
#> `ProcessError`: not specified
GrouperMaleExStock
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Example Grouper Male Stock"
#> `CommonName`: "Grouper"
#> `Species`: "Epinephelus spp."
#> 
#> `Ages`: an `?MSEtool::Ages()` Object
#> `Length`: a `?MSEtool::Length()` Object
#> `Weight`: a `?MSEtool::Weight()` Object
#> `NaturalMortality`: a `?MSEtool::NaturalMortality()` Object
#> `Maturity`: a `?MSEtool::Maturity()` Object
#> `Fecundity`: not specified
#> `SRR`: a `?MSEtool::SRR()` Object
#> `Spatial`: a `?MSEtool::Spatial()` Object
#> `Depletion`: not specified
#> `ProcessError`: not specified
```
