# Asymptotic Selectivity Example Fleet

An example [fleet](https://msetool.openmse.com/reference/fleet-class.md)
object demonstrating a fleet with effort that stabilises early in the
historical period and asymptotic length-based selectivity. Intended for
use with
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
or
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md)
to illustrate fleet parameterization in `MSEtool`. See also
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md) for
a contrasting dome-shaped selectivity example.

## Usage

``` r
AsympExFleet
```

## Format

A [fleet](https://msetool.openmse.com/reference/fleet-class.md) object
with the following slots populated:

- `Name`: `"AsympExFleet"`. Unique fleet identifier.

- `Effort`: An
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md) object
  with a piecewise-linear historical effort trajectory defined at four
  relative time points (0, 0.3, 0.6, 1.0), with lower and upper bounds
  of (0, 0.4, 1, 1) and (0, 0.6, 1, 1) respectively, and `CV = 0.1`
  controlling stochastic variation around the trend.

- `Selectivity`: A
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  object with asymptotic length-based selectivity parameters — `L5`
  (0.4–0.5), `LFS` (0.7–0.8), and `Vmaxlen = 1` (fixed) — with
  `isRel = TRUE` indicating that `L5` and `LFS` are expressed relative
  to maturity `L50`.

- `Catchability`: An empty
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  object; efficiency defaults to 1 across all years during population
  (see Details).

- `Retention`: An empty
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  object; full retention is assumed during population (see Details).

- `DiscardMortality`: An empty
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  object.

- `Closure`: `NULL`. No spatial or temporal closures defined.

- `WeightFleetRetained`, `WeightFleetSelected`: `NA`. Computed from
  selectivity, retention, and the stock's weight-at-length during
  population (see Details).

- `Bioeconomic`: An empty
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  object.

- `nYear`, `pYear`, `nSim`, `CurrentYear`, `Years`, `Seasons`: Inherited
  from the paired
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) object by
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `Misc`: Empty list for user-defined information.

## Details

[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
expands the input parameters into `[nSim x nAge x nYear]` arrays using
the age, length, and spatial structure of the paired populated stock.
The sections below describe what each component-level `Populate*()`
function produces.

### Effort

[`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)
interpolates the piecewise-linear effort trajectory across all
historical years for each simulation, then applies log-normal stochastic
deviates scaled by `CV = 0.1`. The trajectory rises from 0 to 40–60% of
maximum effort by 30% of the historical period, then reaches full effort
by 60% of the period and remains stable thereafter. This contrasts with
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md),
where effort continues to rise through to the final historical year.

### Catchability

Because the `Catchability` slot is empty,
[`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)
sets catchability efficiency to 1 across all simulations and years. No
trend (`qInc`) or inter-annual variability (`qCV`) is applied.

### Selectivity

[`PopulateSelectivity()`](https://msetool.openmse.com/reference/PopulateSelectivity.md)
samples `L5` and `LFS` for each simulation from uniform distributions
defined by the prior bounds. Because `isRel = TRUE`, both are scaled by
the maturity `L50` of the paired stock before computing the selectivity
curve. `Vmaxlen = 1` is fixed, so selectivity reaches 1.0 at maximum
length in all simulations, producing a strictly asymptotic curve. The
resulting selectivity-at-length is converted to selectivity-at-age using
the stock age–length key, and an area dimension is added.

### Retention

Because the `Retention` slot is empty,
[`PopulateRetention()`](https://msetool.openmse.com/reference/PopulateRetention.md)
sets full retention (1.0) across all ages, lengths, simulations, and
years.

### Discard Mortality

Because the `DiscardMortality` slot is empty,
[`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md)
applies default discard mortality values. All discarded fish are assumed
to survive (discard mortality = 0) unless overridden.

### Spatial Closures

Because `Closure` is `NULL`,
[`PopulateClosure()`](https://msetool.openmse.com/reference/PopulateClosure.md)
applies no spatial or temporal closures; all areas are open to fishing
in all years.

### Fleet Weight-at-Age

Because `WeightFleetRetained`/`WeightFleetSelected` are `NA`,
[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
computes them from selectivity, retention, and the stock's
weight-at-length, so fleet-level landings/discards biomass calculations
reflect the fleet's own selectivity and retention pattern rather than
the stock's unselected mean weight-at-age.

## See also

[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md),
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md),
[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[fleet](https://msetool.openmse.com/reference/fleet-class.md)

openMSE Technical Manual: [Example Fleet
Objects](https://docs.openmse.com/om-built-in.html#sec-examplefleets)

## Examples

``` r
AsympExFleet
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "AsympExFleet"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified

PopulatedStock <- PopulateStock(AlbacoreExStock, nYear = 50, pYear = 30, nSim = 48)
PopulatedFleet <- PopulateFleet(AsympExFleet, Stock = PopulatedStock, seed = 42)
```
