# Full-Compliance Implementation Error

An [imp](https://msetool.openmse.com/reference/imp-class.md) object
representing perfect implementation of management advice: TAC and effort
recommendations are realised exactly, and any size-based regulation (a
change to `Advice@Retention` or `Advice@Selectivity`) is adopted
immediately by the entire fleet. This is the
[imp](https://msetool.openmse.com/reference/imp-class.md) object
assigned to every built-in example
[om](https://msetool.openmse.com/reference/om-class.md) object (e.g.
[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md)).

## Usage

``` r
FullComplianceImp
```

## Format

An [imp](https://msetool.openmse.com/reference/imp-class.md) object.
Populated slots:

- **`TAC`**
  ([impslot](https://msetool.openmse.com/reference/impslot-class.md)):
  `Mean = 1`, `SD = 0` – the realised TAC always equals the advised TAC
  exactly, no bias or stochastic error.

- **`Effort`**
  ([impslot](https://msetool.openmse.com/reference/impslot-class.md)):
  `Mean = 1`, `SD = 0` – same, for effort-based advice.

- **`Size`**
  ([impslot](https://msetool.openmse.com/reference/impslot-class.md)):
  `Compliance = 1`. A newly-advised size regulation takes effect for the
  whole fleet in the year it changes.

## Details

An [om](https://msetool.openmse.com/reference/om-class.md) object with
an empty `Imp` slot gives the same results as one with
`FullComplianceImp` for every stock and fleet. See
[OverageImp](https://msetool.openmse.com/reference/OverageImp.md) and
[UnderageImp](https://msetool.openmse.com/reference/UnderageImp.md) for
TAC/effort implementation error examples, and
[PartialSizeComplianceImp](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md)
for an example with `Size@Compliance` below 1.

## See also

[imp](https://msetool.openmse.com/reference/imp-class.md),
[`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[OverageImp](https://msetool.openmse.com/reference/OverageImp.md),
[UnderageImp](https://msetool.openmse.com/reference/UnderageImp.md),
[PartialSizeComplianceImp](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md)

openMSE Technical Manual: [Example Imp
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleimp)

Other imp: [`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md),
[`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md),
[`UnderageImp`](https://msetool.openmse.com/reference/UnderageImp.md),
[`imp-class`](https://msetool.openmse.com/reference/imp-class.md),
[`impslot-class`](https://msetool.openmse.com/reference/impslot-class.md)

## Examples

``` r
FullComplianceImp
#> 
#> ── An `?MSEtool::imp-class()` Object ──
#> 
#> `Name`: "FullComplianceImp"
#> 
#> `TAC`: a `?MSEtool::impslot-class()` Object
#> `Effort`: an `?MSEtool::impslot-class()` Object
#> `Size`: a `?MSEtool::impslot-class()` Object
slot(FullComplianceImp, "TAC")
#> 
#> ── A  `?MSEtool::impslot-class()` Object ──
#> 
#> `Mean`: 1
#> `SD`: 0
#> `Compliance`: not specified
#> `Error`: not specified
slot(FullComplianceImp, "Size")
#> 
#> ── A  `?MSEtool::impslot-class()` Object ──
#> 
#> `Mean`: not specified
#> `SD`: not specified
#> `Compliance`: 1
#> `Error`: not specified
```
