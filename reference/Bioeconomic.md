# Bioeconomic

Construct and manipulate a
[bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
object storing revenue, cost, and investment dynamics for fleet-level or
stock-level bioeconomic analyses.

## Usage

``` r
Bioeconomic(
  Revenue = NULL,
  Cost = NULL,
  Investment = NULL,
  Disinvestment = NULL,
  Depreciation = NULL,
  Discount = NULL,
  Misc = list()
)

Bioeconomic(x) <- value

Revenue(x)

Revenue(x) <- value

Cost(x)

Cost(x) <- value

Investment(x)

Investment(x) <- value

Disinvestment(x)

Disinvestment(x) <- value

Depreciation(x)

Depreciation(x) <- value

Discount(x)

Discount(x) <- value
```

## Arguments

- Revenue:

  Numeric array or `NULL`. Revenue by simulation, fleet, and year.
  Default `NULL`. An object that contains `Bioeconomic` objects returns
  them; see *Pass-Through Access*.

- Cost:

  Numeric or `NULL`. Operating cost per unit of effort. Default `NULL`.

- Investment:

  Numeric or `NULL`. Cost of adding a unit of effort. Default `NULL`.

- Disinvestment:

  Numeric or `NULL`. Cost of removing a unit of effort. Default `NULL`.

- Depreciation:

  Numeric or `NULL`. Depreciation rate of effort units. Default `NULL`.

- Discount:

  Numeric or `NULL`. Discount factor applied to future values. Default
  `NULL`.

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
  object, or an object that contains `Bioeconomic` objects for
  `Bioeconomic<-` (see *Pass-Through Access*).

- value:

  For `Bioeconomic<-`: a
  [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
  object, or a list of them named by fleet or by stock and fleet (see
  *Pass-Through Access*). For slot replacement functions: the new value
  for the corresponding slot.

## Value

- `Bioeconomic()` returns a
  [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
  object. If `Revenue` contains `Bioeconomic` objects, returns them (see
  *Pass-Through Access*).

- `Bioeconomic<-` returns `x` with the `Bioeconomic` slot replaced by
  `value`.

- `Revenue()`, `Cost()`, `Investment()`, `Disinvestment()`,
  `Depreciation()`, `Discount()` return the corresponding slot from `x`.

- Their replacement forms return `x` with the corresponding slot
  updated.

## Details

**Note:**
[bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
objects are not used in simulations; they can hold values for analyses
outside
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
[`Project()`](https://msetool.openmse.com/reference/Project.md).

A
[bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
object stores parameters and outputs for fleet-level bioeconomic
modelling, including revenue, effort costs, and discounting. All slots
are optional and default to `NULL`.

### Attaching to a Fleet

A
[bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
object can be attached to a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) with
`Bioeconomic(Fleet) <- MyBioeconomic` and retrieved with
`Bioeconomic(Fleet)`.

Individual slots may be accessed or modified using `Revenue()`,
`Cost()`, `Investment()`, `Disinvestment()`, `Depreciation()`, and
`Discount()`.

## Pass-Through Access

When `Revenue` is an object that contains `Bioeconomic` objects,
`Bioeconomic()` returns them instead of constructing a new object:

- a [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object: its `Bioeconomic` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object: a
  list by stock of lists by fleet, with the `Bioeconomic` slot of each
  fleet. A list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects,
  or a list of them by stock, returns a list with the same structure.

`Bioeconomic(x) <- value` replaces the slot of a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) or
[om](https://msetool.openmse.com/reference/om-class.md) object or of
each object in a list of them. For an
[om](https://msetool.openmse.com/reference/om-class.md) object, `value`
is a single object when the OM has one stock and one fleet, a list named
by fleet (see
[`FleetNames()`](https://msetool.openmse.com/reference/Names.md)) when
it has one stock and several fleets, and a list named by stock (see
[`StockNames()`](https://msetool.openmse.com/reference/Names.md)) of
lists named by fleet when it has several stocks. The slot cannot be
replaced in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
because it was used to simulate the historical dynamics.

## See also

- [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
  for the class definition and slot-level documentation.

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
  enclosing fleet constructor.

Other fleet:
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)

## Examples

``` r
b <- Bioeconomic(Cost = 100, Discount = 0.05)
Cost(b)
#> [1] 100
Cost(b) <- 200
Discount(b)
#> [1] 0.05

# Attach to a Fleet
f <- Fleet(Name = "Trawl")
Bioeconomic(f) <- Bioeconomic(Cost = 100, Investment = 500, Discount = 0.05)
Cost(Bioeconomic(f))
#> [1] 100
Discount(Bioeconomic(f))
#> [1] 0.05
```
