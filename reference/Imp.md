# Imp Constructor and Accessor

Construct an [imp](https://msetool.openmse.com/reference/imp-class.md)
object defining implementation error for TAC, effort, and size-based
management controls, or extract the `Imp` slot from an enclosing object.

## Usage

``` r
Imp(Name = NULL, TAC = NULL, Effort = NULL, Size = NULL, Misc = list())

Imp(x) <- value

TACImp(x)

TACImp(x) <- value

Size(x)

Size(x) <- value
```

## Arguments

- Name:

  `character(1)` or an S4 object. Unique identifier for this
  implementation error model. Default `NULL`.

  If `Name` is an
  [om](https://msetool.openmse.com/reference/om-class.md) object, or a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object
  (using its embedded `OM`), `Imp()` returns its `Imp` slot rather than
  constructing a new object. See *Pass-Through Access* in Details.

- TAC:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object, or `NULL` (default). Implementation error for total allowable
  catch recommendations. When `NULL`, an empty
  [impslot](https://msetool.openmse.com/reference/impslot-class.md) is
  created via
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- Effort:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object, or `NULL` (default). Implementation error for effort-based
  controls. When `NULL`, an empty
  [impslot](https://msetool.openmse.com/reference/impslot-class.md) is
  created via
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- Size:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object, or `NULL` (default). Implementation of size-based regulations
  (e.g. minimum landing size). Size-based regulations are always applied
  in full (see Details). When `NULL`, an empty
  [impslot](https://msetool.openmse.com/reference/impslot-class.md) is
  created via
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md).

- Misc:

  List. Miscellaneous additional objects. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object, for
  `Imp<-`; an [imp](https://msetool.openmse.com/reference/imp-class.md)
  object, for `TACImp()`/`TACImp<-` and `Size()`/`Size<-`.

- value:

  For `Imp<-`: a single
  [imp](https://msetool.openmse.com/reference/imp-class.md) object
  (replicated across every complex/fleet), a flat list of
  [imp](https://msetool.openmse.com/reference/imp-class.md) objects of
  length `nFleet` (replicated across every complex), or a nested list
  `[[complex]][[fleet]]` of
  [imp](https://msetool.openmse.com/reference/imp-class.md) objects. For
  `TACImp<-`: an
  [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object to assign to the `TAC` slot. For `Size<-`: an
  [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object to assign to the `Size` slot.

## Value

- `Imp()` returns a new
  [imp](https://msetool.openmse.com/reference/imp-class.md) object when
  `Name` is `NULL` or a character string.

- `Imp()` returns the `Imp` slot when `Name` is an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- `Imp<-` returns `x` with the `Imp` slot replaced.

- `TACImp()`,
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md),
  `Size()` return the corresponding
  [impslot](https://msetool.openmse.com/reference/impslot-class.md) slot
  from an [imp](https://msetool.openmse.com/reference/imp-class.md)
  object `x`. ([`TAC()`](https://msetool.openmse.com/reference/TAC.md)
  is not used for this purpose because it is already defined elsewhere
  in the package as a function for running MPs against a
  [data](https://msetool.openmse.com/reference/data-class.md) object.)

- `TACImp<-`, `Effort<-`, `Size<-` return `x` with the named slot
  replaced.

## Details

### Pass-Through Access

When `Name` is an
[om](https://msetool.openmse.com/reference/om-class.md) object, or a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object (using
its embedded `OM`), `Imp()` acts as an accessor and returns its `Imp`
slot directly. This allows a consistent interface for both construction
and retrieval:

    imp_obj <- Imp(om)          # extract from OM
    Imp(om) <- Imp("MyImp")    # assign to OM

### Sub-object initialisation

When any of `TAC`, `Effort`, or `Size` is `NULL`, an empty
[impslot](https://msetool.openmse.com/reference/impslot-class.md) object
is created automatically so that the returned
[imp](https://msetool.openmse.com/reference/imp-class.md) object is
always fully populated and valid.

### What is consumed during simulation

`TAC@Mean`/`SD`/`Error` and `Effort@Mean`/`SD`/`Error` are applied as a
multiplicative implementation-error factor to the advised TAC/effort
before effort-solving (`Error` is generated from `Mean`/`SD` if not
supplied directly – see
[`PopulateImpSlot()`](https://msetool.openmse.com/reference/PopulateImpSlot.md)).

`TAC@Compliance` and `Effort@Compliance` (`[Sim x Year]` within each
fleet/complex's `impslot`, in `[0, 1]`) govern how a fleet combines the
controls set by several complexes. They apply to OMs with more than one
complex, and are not consulted for a fleet that only one complex
controls.

For each fleet, a complex `c` that sets a control implies an effort
\\E_c\\: the advised effort, or the effort at which the fleet's catch of
that complex reaches its TAC. With compliance \\\kappa_c\\ and
\\E\_{max}\\ the largest \\E_c\\, the fleet fishes at

\$\$E = \min_c \left\[ \kappa_c E_c + (1 - \kappa_c) E\_{max}
\right\]\$\$

- `1` for every complex: the fleet fishes at the lowest \\E_c\\, so it
  stops when the first control is reached.

- `0` for a complex: that complex does not restrain the fleet. If it is
  `0` for every complex the fleet fishes at the highest \\E_c\\.

- Values between `0` and `1` restrain the fleet partially.

Unset compliance is treated as `1`. A complex that sets no control for a
fleet is not included.

`Size@Compliance` is not applied: size-based regulations
(`Advice@Retention` and `Advice@Selectivity`) are always adopted in full
by the whole fleet in the year they change. A value other than `1` is
ignored and recorded in the log. `Size@Mean`/`SD`/`Error` are not used.

## See also

- [imp](https://msetool.openmse.com/reference/imp-class.md) for the
  class definition.

- [impslot](https://msetool.openmse.com/reference/impslot-class.md) and
  [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md) for
  the sub-object constructor and slot-level accessors.

- `TACImp()`,
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md),
  `Size()` for extracting the `TAC`, `Effort`, and `Size` sub-objects
  from an [imp](https://msetool.openmse.com/reference/imp-class.md)
  object.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  advice object connected to implementation.

- [`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md)
  for converting legacy implementation objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html),
[Implementing Management
Advice](https://docs.openmse.com/concept-advice-implementation.html),
[Resolving TAC and Effort
Values](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-resolve)

Other imp:
[`FullComplianceImp`](https://msetool.openmse.com/reference/FullComplianceImp.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md),
[`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md),
[`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md),
[`UnderageImp`](https://msetool.openmse.com/reference/UnderageImp.md),
[`imp-class`](https://msetool.openmse.com/reference/imp-class.md),
[`impslot-class`](https://msetool.openmse.com/reference/impslot-class.md)
