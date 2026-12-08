# Discard Mortality

Construct and manipulate a
[discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
object defining the proportion of discarded catch that dies, for use in
a [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) object.
Discard mortality is optional; if not specified, all discarded fish are
assumed to survive.

## Usage

``` r
DiscardMortality(
  MeanAtAge = NULL,
  MeanAtLength = NULL,
  Classes = NULL,
  Misc = list()
)

DiscardMortality(x) <- value
```

## Arguments

- MeanAtAge:

  Numeric, numeric vector, or array, or `NULL`. Mean discard mortality
  at age. Values must be between 0 (all discards survive) and 1 (all
  discards die). Accepted forms:

  - `NULL` (default): creates an empty
    [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
    object.
    [`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md)
    sets discard mortality to 0 for all age and length classes.

  - Scalar: constant mortality applied to all ages. Wrapped internally
    to a `1 x nAge x 1` array.

  - Numeric vector of length `nAge`: mortality specified per age class.
    Wrapped internally to a `1 x nAge x 1` array.

  - Numeric array with dimensions `Sim x Age x Year` and named dimnames.

  An object that contains `DiscardMortality` objects returns them; see
  *Pass-Through Access*.

  Unlike
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  and
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md),
  `DiscardMortality` does not support model-based population via `Pars`
  and `Model`. Values must be supplied directly as arrays or derived
  from `MeanAtLength`.

- MeanAtLength:

  Numeric array or `NULL`. Mean discard mortality at length with
  dimensions `Sim x Class x Year`. If provided and `MeanAtAge` is not
  supplied, `MeanAtAge` is derived from it via the age-length key during
  [`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md).
  A numeric vector is also accepted and converted to a `1 x nClass x 1`
  array automatically, using `Classes` if supplied or the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's own `Classes` otherwise; if `Classes` differs from the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's, the `ALK` is recalculated on `Classes`.

- Classes:

  Numeric vector or `NULL`. Lower bounds of the length bins
  corresponding to the second dimension of `MeanAtLength`. Bin `k` spans
  `[Classes[k], Classes[k+1])`; the final bin is open-ended. Default
  `NULL`.

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
  object, or an object that contains `DiscardMortality` objects for
  `DiscardMortality<-` (see *Pass-Through Access*).

- value:

  For `DiscardMortality<-`: a
  [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
  object, or a list of them named by fleet or by stock and fleet (see
  *Pass-Through Access*).

## Value

- `DiscardMortality()` returns a
  [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
  object. If `MeanAtAge` contains `DiscardMortality` objects, returns
  them (see *Pass-Through Access*).

- `DiscardMortality<-` returns `x` with the `DiscardMortality` slot
  replaced by `value`.

## Details

Discard mortality defines the proportion of discarded catch that dies.
Fish that are selected but not retained (as defined by
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)) are
treated as discards; `DiscardMortality` determines how many of those
fish die as a result of the capture-and-release process.

Unlike
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
and [`Retention()`](https://msetool.openmse.com/reference/Retention.md),
discard mortality does not support model-based population via `Pars` and
`Model`. Values must be supplied directly as `MeanAtAge` or
`MeanAtLength` arrays. If neither is supplied,
[`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md)
defaults to 0 (all discards survive) for all age and length classes.

### Array Format

`MeanAtAge` may be a scalar, a vector of length `nAge`, or a full
`Sim x Age x Year` array. Scalars and vectors are wrapped internally to
arrays with a single simulation and year, then extended to cover all
simulations and years during population. If `MeanAtAge` is not supplied,
it is derived from `MeanAtLength` using the age-length key. Values
calculated by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md)
(rather than supplied) are recalculated when the object is populated
again.

### Attaching to a Fleet

A
[discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
object can be attached to a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) with
`DiscardMortality(Fleet) <- MyDiscardMortality` and retrieved with
`DiscardMortality(Fleet)`.

Individual slots may be accessed or modified using
[`MeanAtAge()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtLength()`](https://msetool.openmse.com/reference/Model-accessors.md),
and
[`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md).

## Pass-Through Access

When `MeanAtAge` is an object that contains `DiscardMortality` objects,
`DiscardMortality()` returns them instead of constructing a new object:

- a [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object: its `DiscardMortality` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object: a
  list by stock of lists by fleet, with the `DiscardMortality` slot of
  each fleet. A list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects,
  or a list of them by stock, returns a list with the same structure.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or
  an
  [exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)
  or
  [exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
  object or a list of them: the `DiscardMortality` slot of the
  exploitation information.

- an [advice](https://msetool.openmse.com/reference/advice-class.md)
  object: the discard mortality set by an MP. The slot of these objects
  can also be replaced.

`DiscardMortality(x) <- value` replaces the slot of a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) or
[om](https://msetool.openmse.com/reference/om-class.md) object, a
[data](https://msetool.openmse.com/reference/data-class.md) or
[obs](https://msetool.openmse.com/reference/obs-class.md) object, an
[exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)
or
[exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
object, or of each object in a list of them. For an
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

- [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
  for the class definition and slot-level documentation.

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
  enclosing fleet constructor.

- [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  for related fleet components.

- [`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md)
  for population details.

openMSE Technical Manual: [Discard
Mortality](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-discard-mortality)

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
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
## ---- Default: zero discard mortality ----
# An empty DiscardMortality object causes PopulateDiscardMortality() to set
# discard mortality to 0 for all age and length classes (all discards survive).
# This is the default when no DiscardMortality object is supplied to Fleet().
dm_empty <- DiscardMortality()
dm_empty
#> 
#> ── A  `?MSEtool::discardmortality-class()` Object ──
#> 
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `Classes`: not specified

## ---- Constant discard mortality (scalar) ----
# A scalar is applied to all age classes across all simulations and years.
# Here 30% of discarded fish die regardless of age.
dm_scalar <- DiscardMortality(MeanAtAge = 0.3)

## ---- Age-varying discard mortality (vector) ----
# A vector of length nAge specifies mortality per age class.
# Younger fish (smaller, more vulnerable) may have higher discard mortality.
ages    <- 0:20
dm_vals <- pmax(1 - ages / 10, 0)   # declines from 1 at age 0 to 0 at age 10

dm_vec <- DiscardMortality(MeanAtAge = dm_vals)

## ---- Full array (Sim x Age x Year) ----
# A full array allows discard mortality to vary across simulations and years.
dm_array <- array(
  0.2,
  dim      = c(1, length(ages), 1),
  dimnames = list(Sim = 1, Age = ages, Year = 2000)
)

dm_full <- DiscardMortality(MeanAtAge = dm_array)
MeanAtAge(dm_full)
#> , , Year = 2000
#> 
#>    Age
#> Sim   0   1   2   3   4   5   6   7   8   9  10  11  12  13  14  15  16  17  18
#>   1 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2
#>    Age
#> Sim  19  20
#>   1 0.2 0.2
#> 

## ---- Specifying discard mortality at length ----
# MeanAtLength takes precedence over MeanAtAge when both are supplied.
# MeanAtAge is derived from MeanAtLength via the age-length key during
# PopulateDiscardMortality().
lengths  <- seq(10, 100, by = 5)
dm_at_l  <- pmax(1 - lengths / 60, 0)   # mortality declines with length

dm_length_array <- array(
  dm_at_l,
  dim      = c(1, length(lengths), 1),
  dimnames = list(Sim = 1, Length = lengths, Year = 2000)
)

dm_len <- DiscardMortality(
  MeanAtLength = dm_length_array,
  Classes      = lengths
)
MeanAtLength(dm_len)
#> , , Year = 2000
#> 
#>    Length
#> Sim        10   15        20        25  30        35        40   45        50
#>   1 0.8333333 0.75 0.6666667 0.5833333 0.5 0.4166667 0.3333333 0.25 0.1666667
#>    Length
#> Sim         55 60 65 70 75 80 85 90 95 100
#>   1 0.08333333  0  0  0  0  0  0  0  0   0
#> 

## ---- Attaching to a Fleet object ----
f <- Fleet(Name = "Trawl")
DiscardMortality(f) <- DiscardMortality(MeanAtAge = 0.2)
DiscardMortality(f)
#> 
#> ── A  `?MSEtool::discardmortality-class()` Object ──
#> 
#> `MeanAtAge`: 0.2
#> `MeanAtLength`: not specified
#> `Classes`: not specified
MeanAtAge(DiscardMortality(f))
#> [1] 0.2

## ---- Extracting DiscardMortality from a Fleet ----
# Passing a fleet object as the first argument returns its DiscardMortality slot.
dm <- DiscardMortality(f)
dm
#> 
#> ── A  `?MSEtool::discardmortality-class()` Object ──
#> 
#> `MeanAtAge`: 0.2
#> `MeanAtLength`: not specified
#> `Classes`: not specified
```
