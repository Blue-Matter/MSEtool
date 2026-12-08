# ImpSlot Constructor and Accessors

Construct an
[impslot](https://msetool.openmse.com/reference/impslot-class.md) object
representing implementation uncertainty for a single management control,
or access and replace individual slots.

## Usage

``` r
ImpSlot(Mean = NULL, SD = NULL, Compliance = NULL, Error = NULL, Misc = list())

Compliance(x)

Compliance(x) <- value
```

## Arguments

- Mean:

  Numeric array or list of arrays, or `NULL` (default). Mean implemented
  fraction of the management recommendation (e.g. `1` = perfect
  compliance with the TAC). When `NULL`, the slot is left at its class
  default.

- SD:

  Numeric array or list of arrays, or `NULL` (default). Standard
  deviation of implementation error around `Mean`. When `NULL`, the slot
  is left at its class default.

- Compliance:

  Scalar, length-2 uniform bounds `c(lower, upper)` (one draw per
  simulation, used in every year), a `[Sim x Year]` array, or `NULL`
  (default). Meaning depends on which control (`TAC`, `Effort`, or
  `Size`) this `impslot` is attached to (see Details). Values should be
  in \\\[0, 1\]\\.

- Error:

  Numeric array or list of arrays, or `NULL` (default). Realised
  implementation error, a per simulation/year multiplicative factor
  applied to the advised TAC or effort before effort-solving. When
  supplied directly, `Mean` and `SD` are stored but `Error` is not
  re-derived from them during simulation. When `NULL`, `Error` is
  stochastically generated from `Mean` and `SD` at simulation time (see
  [`PopulateImpSlot()`](https://msetool.openmse.com/reference/PopulateImpSlot.md)).

- Misc:

  List. Miscellaneous additional objects. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object.

- value:

  The value to assign to the slot.

## Value

- `ImpSlot()` returns a new
  [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object.

- `Compliance()` returns the `Compliance` slot of an
  [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object `x`, and `Compliance<-` returns `x` with the slot replaced. The
  `Mean`, `SD`, and `Error` slots are accessed with
  [`Mean()`](https://msetool.openmse.com/reference/PM-accessors.md),
  [`SD()`](https://msetool.openmse.com/reference/Model-accessors.md),
  and
  [`Error()`](https://msetool.openmse.com/reference/Obs-accessors.md).

## Details

### Mean, SD, and Error

`Mean` and `SD` together parameterise a lognormal distribution for
`Error`, a general implementation-error multiplier applied to the
advised TAC/effort regardless of how many stocks are in the OM (e.g.
`Mean = 0.9` models a fleet that implements 90% of the recommended TAC
on average). See
[`PopulateImpSlot()`](https://msetool.openmse.com/reference/PopulateImpSlot.md)
for exactly how `Mean`/`SD` expand to `Error`.

### Compliance

For `TAC` and `Effort`, `Compliance` applies to multi-complex OMs, where
it governs how a fleet combines the controls set by different complexes.
A fleet's effort is the lowest of \\\kappa_c E_c + (1 - \kappa_c)
E\_{max}\\ across the complexes that set a control, where \\E_c\\ is the
effort implied by complex `c` (the advised effort, or the effort at
which its TAC is reached), \\\kappa_c\\ is this `Compliance` and
\\E\_{max}\\ is the largest \\E_c\\. `1` makes the complex a hard limit,
`0` removes its influence, and unset is treated as `1`. See
[`Imp()`](https://msetool.openmse.com/reference/Imp.md).

For `Size`, it is not applied: size-based regulations are always adopted
in full.

## See also

- [impslot](https://msetool.openmse.com/reference/impslot-class.md) for
  the class definition.

- [`Imp()`](https://msetool.openmse.com/reference/Imp.md) for the
  enclosing constructor and accessor.

- [`TACImp()`](https://msetool.openmse.com/reference/Imp.md),
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md),
  [`Size()`](https://msetool.openmse.com/reference/Imp.md) for
  slot-level accessors on
  [imp](https://msetool.openmse.com/reference/imp-class.md) objects.

openMSE Technical Manual: [Implementing Management
Advice](https://docs.openmse.com/concept-advice-implementation.html),
[Resolving TAC and Effort
Values](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-resolve)

Other imp:
[`FullComplianceImp`](https://msetool.openmse.com/reference/FullComplianceImp.md),
[`Imp()`](https://msetool.openmse.com/reference/Imp.md),
[`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md),
[`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md),
[`UnderageImp`](https://msetool.openmse.com/reference/UnderageImp.md),
[`imp-class`](https://msetool.openmse.com/reference/imp-class.md),
[`impslot-class`](https://msetool.openmse.com/reference/impslot-class.md)

## Examples

``` r
# Empty impslot
sl <- ImpSlot()

# With Mean and SD specified
sl <- ImpSlot(Mean = 1, SD = 0.1, Compliance = 0.9)

# Supplying Error directly (bypasses stochastic generation)
sl <- ImpSlot(Error = array(rnorm(100, 1, 0.05), dim = c(10, 10)))
```
