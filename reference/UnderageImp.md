# Underage Implementation Error

An [imp](https://msetool.openmse.com/reference/imp-class.md) object
representing a fleet that consistently realises less catch and effort
than advised – e.g. quota left unfilled because the fishery isn't
profitable enough to fully prosecute, or an effort target that isn't
reached due to weather, capacity, or market constraints.

## Usage

``` r
UnderageImp
```

## Format

An [imp](https://msetool.openmse.com/reference/imp-class.md) object.
Populated slots:

- **`TAC`**
  ([impslot](https://msetool.openmse.com/reference/impslot-class.md)):
  `Mean` in `[0.7, 0.9]`, `SD` in `[0.05, 0.15]` – realised catch is on
  average 10-30% below the advised TAC, with additional
  simulation-to-simulation and year-to-year stochastic variation.

- **`Effort`**
  ([impslot](https://msetool.openmse.com/reference/impslot-class.md)):
  same `Mean`/`SD` ranges, applied to effort-based advice.

Empty slots: `Size` (this example isolates TAC/effort underage; see
[PartialSizeComplianceImp](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md)
for a size-regulation-focused example).

## See also

[imp](https://msetool.openmse.com/reference/imp-class.md),
[`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md),
[OverageImp](https://msetool.openmse.com/reference/OverageImp.md),
[PartialSizeComplianceImp](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md)

openMSE Technical Manual: [Example Imp
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleimp)

Other imp:
[`FullComplianceImp`](https://msetool.openmse.com/reference/FullComplianceImp.md),
[`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md),
[`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md),
[`imp-class`](https://msetool.openmse.com/reference/imp-class.md),
[`impslot-class`](https://msetool.openmse.com/reference/impslot-class.md)

## Examples

``` r
UnderageImp
#> 
#> ── An `?MSEtool::imp-class()` Object ──
#> 
#> `Name`: "UnderageImp"
#> 
#> `TAC`: a `?MSEtool::impslot-class()` Object
#> `Effort`: an `?MSEtool::impslot-class()` Object
#> `Size`: not specified
slot(UnderageImp, "TAC")
#> 
#> ── A  `?MSEtool::impslot-class()` Object ──
#> 
#> `Mean`: 0.7 and 0.9
#> `SD`: 0.05 and 0.15
#> `Compliance`: not specified
#> `Error`: not specified
```
