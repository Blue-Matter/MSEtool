# Implementation Error

The imp defines implementation error associated with management advice,
controlling how management recommendations (TAC, effort, and size
limits) are imperfectly applied in the operating model.

## Details

`TAC` and `Effort` each use `Mean`/`SD`/`Error`: a multiplicative bias
and its stochastic realisation applied to the advised TAC/effort. `Size`
is currently not applied: size-based regulations (`Advice@Retention` and
`Advice@Selectivity`) are adopted in full by the whole fleet in the year
they change, and `Size@Compliance` is ignored.

An imp object can be attached to an
[om](https://msetool.openmse.com/reference/om-class.md) object and
retrieved with `Imp(om)`.

## Slots

- `Name`:

  `character` or `NULL`. Name of the implementation error model. See
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md).

- `TAC`:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object. Implementation error for total allowable catch
  recommendations, via `Mean`/`SD`/`Error`. See
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md).

- `Effort`:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object. Implementation error for effort-based controls, via
  `Mean`/`SD`/`Error`. See
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md).

- `Size`:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object. Implementation of size-based regulations (minimum legal size
  etc.). Currently not applied; see
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md).

- `Misc`:

  List. Miscellaneous additional objects.

## See also

- [`Imp()`](https://msetool.openmse.com/reference/Imp.md) for the
  constructor and accessor.

- [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md) for
  the sub-object constructor and slot-level accessors.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  advice object connected to implementation.

- [`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md)
  for converting legacy implementation objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html),
[Implementing Management
Advice](https://docs.openmse.com/concept-advice-implementation.html)

Other imp:
[`FullComplianceImp`](https://msetool.openmse.com/reference/FullComplianceImp.md),
[`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md),
[`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md),
[`UnderageImp`](https://msetool.openmse.com/reference/UnderageImp.md),
[`impslot-class`](https://msetool.openmse.com/reference/impslot-class.md)
