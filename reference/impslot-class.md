# Implementation Error Slot

Internal class representing implementation uncertainty for a single
management control (TAC, effort, or size regulations) within an
[imp](https://msetool.openmse.com/reference/imp-class.md) object.

## Details

`impslot` objects are not intended to be constructed directly via
[`methods::new()`](https://rdrr.io/r/methods/new.html). Use
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md) to
create a new object, and attach it to an
[imp](https://msetool.openmse.com/reference/imp-class.md) object via
[`TACImp()`](https://msetool.openmse.com/reference/Imp.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md), or
[`Size()`](https://msetool.openmse.com/reference/Imp.md).

## Slots

- `Mean`:

  Numeric array or list of arrays. Mean implemented fraction of the
  management recommendation. See
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- `SD`:

  Numeric array or list of arrays. Standard deviation of implementation
  error around `Mean`. See
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- `Compliance`:

  Numeric array or list of arrays, populated to `[Sim x Year]` by
  [`PopulateImpSlot()`](https://msetool.openmse.com/reference/PopulateImpSlot.md).
  For `TAC` and `Effort`, governs how a fleet combines the controls set
  by several complexes; for `Size`, it is not applied (see
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md)). See
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- `Error`:

  Numeric array or list of arrays. Realised implementation error,
  generated from `Mean` and `SD` during simulation. See
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- `Misc`:

  List. Miscellaneous additional objects.

## See also

- [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md) for
  the constructor and slot-level accessors.

- [imp](https://msetool.openmse.com/reference/imp-class.md) for the
  enclosing implementation error object.

- [`Imp()`](https://msetool.openmse.com/reference/Imp.md) for the
  top-level constructor and accessor.

Other imp:
[`FullComplianceImp`](https://msetool.openmse.com/reference/FullComplianceImp.md),
[`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md),
[`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md),
[`UnderageImp`](https://msetool.openmse.com/reference/UnderageImp.md),
[`imp-class`](https://msetool.openmse.com/reference/imp-class.md)
