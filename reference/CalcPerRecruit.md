# Calculate Per-Recruit Quantities

Extracts biological and fishery parameters from a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[om](https://msetool.openmse.com/reference/om-class.md) object and
evaluates per-recruit quantities at a given apical fishing mortality.

## Usage

``` r
CalcPerRecruit(OM, apicalF = 0.1, Years = NULL, Complex = NULL)
```

## Arguments

- OM:

  A [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object. If
  an `om` is supplied it is first converted to a `hist` object.

- apicalF:

  Numeric vector of apical fishing mortality values at which per-recruit
  quantities are evaluated. Default `0.1`.

- Years:

  Integer vector of years for which per-recruit quantities are
  evaluated. Biological and fishery parameters are subset to these years
  If `NULL` (default), the final historical year is used.

- Complex:

  Character vector of complex names to evaluate. If `NULL` (default),
  all complexes are evaluated.

## Value

A
[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)
object containing numbers-per-recruit, spawning-per-recruit,
biomass-per-recruit, removals, and landings evaluated at each value of
`apicalF`, with results reported per stock and apical F defined as the
maximum F across all stocks within each complex.

## Details

### Complexes

Per-recruit quantities are calculated separately for each complex, with
`apicalF` defined as the maximum fishing mortality across all ages and
stocks within the complex. Results are reported per stock and
reassembled into a single
[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)
object spanning all stocks. The `Complex` argument can be used to
restrict calculations to a subset of complexes.

### Fleet allocation

The relative contribution of each fleet to total fishing mortality is
computed as the effort-weighted catchability (i.e.
`Effort × Efficiency`) normalised across fleets. These proportions are
used to distribute `apicalF` across fleets before selectivity is
applied.

### Years

When `Years` contains multiple values, biological and fishery parameters
are subset to those years and the per-recruit calculations are evaluated
for each year independently. When `Years = NULL`, only the final
historical year is used, giving a single set of per-recruit quantities
representative of current conditions.

## See also

[`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md),
[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html), [Per-Recruit
Framework](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-perrecruit)
