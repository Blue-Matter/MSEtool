# Selectivity

Construct and manipulate a
[selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
object defining selectivity-at-age, selectivity-at-length, or
selectivity-at-weight for a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) object.
Selectivity is required for all fleets.

## Usage

``` r
Selectivity(
  Pars = list(),
  Model = NULL,
  MeanAtAge = NULL,
  MeanAtLength = NULL,
  MeanAtWeight = NULL,
  Classes = NULL,
  isRel = FALSE,
  isAtLength = TRUE,
  Misc = list()
)

isRel(x)

isRel(x) <- value

Selectivity(x) <- value

isAtLength(x)

isAtLength(x) <- value
```

## Arguments

- Pars:

  Named list of selectivity parameters passed to the selectivity model
  function. Parameter names must match the arguments of the chosen model
  (see
  [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)).
  Arguments with a default value (e.g. `Vmaxlen = 1`) are optional and
  take their default when omitted. Each element may be a scalar, vector,
  or array; see [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted formats. Default [`list()`](https://rdrr.io/r/base/list.html)
  (empty).

  If `Pars` and `Model` are both provided, `MeanAtAge` is computed from
  the model and any values already in `MeanAtAge` are overwritten. To
  preserve a user-specified `MeanAtAge`, leave `Pars = list()` (the
  default).

  An object that contains `Selectivity` objects returns them; see
  *Pass-Through Access*.

- Model:

  Character or function or `NULL`. Selectivity model identifier. If
  `NULL` (default), the model is inferred automatically from the names
  in `Pars`. May also be supplied as a custom R function with arguments
  matching those in `Pars`. See
  [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  for built-in options. A custom function takes the size argument
  `Ages`, `Length`, or `Weight` (the basis it is evaluated on) and one
  argument for each parameter in `Pars`. Arguments with a default value
  are optional.

- MeanAtAge:

  Numeric array or `NULL`. Mean selectivity-at-age with dimensions
  `Sim x Age x Year` (area dimension added during population). Used
  directly when `Pars` is empty. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted array formats. **Note:** if `Pars` holds a resolvable model,
  any values supplied here are overwritten during population.

- MeanAtLength:

  Numeric array or `NULL`. Mean selectivity-at-length with dimensions
  `Sim x Class x Year`. If provided, `Pars` is empty, and `MeanAtAge` is
  not supplied, `MeanAtAge` is derived from it via the age-length key. A
  numeric vector is also accepted and converted to a `1 x nClass x 1`
  array automatically, using `Classes` if supplied or the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's own `Classes` otherwise; if `Classes` differs from the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's, the `ALK` is recalculated on `Classes`.

- MeanAtWeight:

  Numeric array or `NULL`. Mean selectivity-at-weight with dimensions
  `Sim x Class x Year`. A numeric vector is also accepted and converted
  the same way as `MeanAtLength`, using the
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object's `AWK`. Default `NULL`.

- Classes:

  Numeric vector or `NULL`. Lower bounds of the length or weight bins
  corresponding to the second dimension of `MeanAtLength` or
  `MeanAtWeight`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final
  bin is open-ended. Default `NULL`.

- isRel:

  Logical. If `TRUE`, the length parameters of an at-length model (`L5`,
  `LFS`, `SL50`, `SL50_95`, `SL`) are interpreted as multiples of the
  length-at-50%-maturity (`L50`) of the paired stock rather than
  absolute length values. A
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object must be available to
  [`PopulateSelectivity()`](https://msetool.openmse.com/reference/PopulateSelectivity.md)
  for scaling to occur. Default `FALSE`.

- isAtLength:

  Logical. Whether `MeanAtLength`/`MeanAtWeight` (or an
  at-length/at-weight `Model`) reflect a genuinely length- or weight-
  selectivity schedule. Set `FALSE` when selectivity is only
  meaningfully defined at age (e.g. imported from an age-structured
  assessment) so that fleet weight-at-age calculations skip weighting by
  this object's at-length schedule and use the stock's plain
  weight-at-age instead. Default `TRUE`.

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object, or an object that contains `Selectivity` objects for
  `Selectivity<-` (see *Pass-Through Access*).

- value:

  For `Selectivity<-`: a
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object, or a list of them named by fleet or by stock and fleet (see
  *Pass-Through Access*). For `isRel<-` and `isAtLength<-`: a logical
  value.

## Value

- `Selectivity()` returns a
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object. If `Pars` contains `Selectivity` objects, returns them (see
  *Pass-Through Access*).

- `Selectivity<-` returns `x` with the `Selectivity` slot replaced by
  `value`.

- `isRel()` and `isAtLength()` return the `isRel` and `isAtLength` slots
  of a
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  or
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object `x`.

- `isRel<-` and `isAtLength<-` return `x` with the slot updated.

## Details

Selectivity is required for all
[fleet](https://msetool.openmse.com/reference/fleet-class.md) objects.
It defines the probability that a fish of a given age, length, or weight
is caught by the gear, on a scale from 0 to 1.

### Specifying Selectivity

There are two ways to specify selectivity:

**Model-based** (recommended): supply `Pars` as a named list whose
element names match the arguments of a built-in or custom model
function. The model is resolved automatically unless `Model` is
specified explicitly. See
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
for available models and their required parameters, and [Specifying
Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for how
parameter values are structured across simulations and years.

Available model families are: logistic (at-age, at-length, at-weight),
knife-edge (at-age, at-length), and double-normal (at-length,
at-weight). At-length and at-weight schedules are converted to at-age
internally using the age-length or age-weight key.

**Direct array**: leave `Pars = list()` and supply `MeanAtAge`,
`MeanAtLength`, or `MeanAtWeight` directly. A supplied `MeanAtAge` is
used as is; otherwise `MeanAtAge` is derived from `MeanAtLength`, then
`MeanAtWeight`. `MeanAtLength` is calculated from `MeanAtAge` when it is
not supplied.

These two approaches are mutually exclusive: if `Pars` is non-empty and
`Model` can be resolved, any values in `MeanAtAge`, `MeanAtLength`, and
`MeanAtWeight` are overwritten. Values calculated by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md)
(rather than supplied) are recalculated when the object is populated
again, e.g. after `Pars` or the
[length](https://msetool.openmse.com/reference/length-class.md) object
change.

### Relative Parameters

When `isRel = TRUE`, the length parameters of an at-length model (`L5`,
`LFS`, `SL50`, `SL50_95`, `SL`) are multiplied by the maturity `L50` of
the paired stock before the selectivity curve is computed, and `isRel`
is then set to `FALSE`. A custom model function is scaled the same way
when its parameters use these names. `isRel = TRUE` with an at-age or
at-weight model is an error. This allows selectivity to be expressed as
a fraction of the length at 50% maturity rather than an absolute length,
which is useful when the same fleet configuration is applied across
stocks with different growth characteristics. `L50` is the maturity
`L50` parameter, or is interpolated from maturity-at-length (calculated
from maturity-at-age with the age-length key when maturity is supplied
at age). The relative values are kept, so selectivity is re-scaled when
the object is populated again after maturity changes.

### Attaching to a Fleet

A
[selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
object can be attached to a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) with
`Selectivity(Fleet) <- MySelectivity` and retrieved with
`Selectivity(Fleet)`.

Individual slots may be accessed or modified using
[`Pars()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Model()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtAge()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtLength()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtWeight()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md),
and `isRel()`.

## Pass-Through Access

When `Pars` is an object that contains `Selectivity` objects,
`Selectivity()` returns them instead of constructing a new object:

- a [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object: its `Selectivity` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object: a
  list by stock of lists by fleet, with the `Selectivity` slot of each
  fleet. A list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects,
  or a list of them by stock, returns a list with the same structure.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or
  an
  [exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)
  or
  [exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
  object or a list of them: the `Selectivity` slot of the exploitation
  information.

- an [advice](https://msetool.openmse.com/reference/advice-class.md)
  object: the selectivity set by an MP, and an
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object: the selectivity of the index (see also
  [`IndexSelectivity()`](https://msetool.openmse.com/reference/IndexSelectivity.md)).
  The slot of these objects can also be replaced.

`Selectivity(x) <- value` replaces the slot of a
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

- [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  for the class definition and slot-level documentation.

- [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  for available model functions and their parameters.

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
  enclosing fleet constructor.

- [`Retention()`](https://msetool.openmse.com/reference/Retention.md),
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  for related fleet components.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for how
  `Pars`, `Model`, and `MeanAt*` arrays are structured.

- [`PopulateSelectivity()`](https://msetool.openmse.com/reference/PopulateSelectivity.md)
  for population details.

openMSE Technical Manual:
[Selectivity](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-selectivity)

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)

## Examples

``` r
## ---- List available selectivity models ----
SelectivityModels()
#> Model: `?MSEtool::DoubleNormal()`
#> Pars: `L5`, `LFS`, and `Vmaxlen`
#> Other argument(s): `Length`
#> Class: `Selectivity-at-Length-Model`
#> 
#> Model: `?MSEtool::DoubleNormalWeight()`
#> Pars: `W5`, `WFS`, and `Vmaxweight`
#> Other argument(s): `Weight`
#> Class: `Selectivity-at-Weight-Model`
#> 
#> Model: `?MSEtool::SelectivityAtAge()`
#> Pars: `SA50` and `SA50_95`
#> Other argument(s): `Ages`
#> Class: `Selectivity-at-Age-Model`
#> 
#> Model: `?MSEtool::SelectivityAtLength()`
#> Pars: `SL50` and `SL50_95`
#> Other argument(s): `Length`
#> Class: `Selectivity-at-Length-Model`
#> 
#> Model: `?MSEtool::SelectivityAtWeight()`
#> Pars: `SW50` and `SW50_95`
#> Other argument(s): `Weight`
#> Class: `Selectivity-at-Weight-Model`
#> 
#> Model: `?MSEtool::SelectivityKnifeEdgeAge()`
#> Pars: `SA`
#> Other argument(s): `Ages`
#> Class: `Selectivity-at-Age-Model`
#> 
#> Model: `?MSEtool::SelectivityKnifeEdgeLength()`
#> Pars: `SL`
#> Other argument(s): `Length`
#> Class: `Selectivity-at-Length-Model`
#> 

## ---- Double-normal selectivity-at-length (asymptotic) ----
# The double-normal model is parameterised by L5 (length at 5% selectivity),
# LFS (length at full selectivity), and Vmaxlen (selectivity at max length).
# Vmaxlen = 1 produces an asymptotic curve; values < 1 produce dome-shaped.
s_asymptotic <- Selectivity(
  Pars = list(L5 = 20, LFS = 35, Vmaxlen = 1)
)
isRel(s_asymptotic)
#> [1] FALSE

## ---- Double-normal selectivity-at-length (dome-shaped) ----
s_dome <- Selectivity(
  Pars = list(L5 = 20, LFS = 35, Vmaxlen = 0.5)
)

## ---- Logistic selectivity-at-length ----
# Parameterised by SL50 (length at 50% selectivity) and SL50_95 (the
# length increment from 50% to 95% selectivity).
s_logistic <- Selectivity(
  Pars = list(SL50 = 30, SL50_95 = 10)
)

## ---- Logistic selectivity-at-age ----
s_age <- Selectivity(
  Pars = list(SA50 = 3, SA50_95 = 2)
)

## ---- Knife-edge selectivity-at-length ----
# Full selectivity at or above SL; zero below.
s_knife <- Selectivity(
  Pars = list(SL = 25)
)

## ---- Relative parameters (isRel = TRUE) ----
# When isRel = TRUE, L5 and LFS are interpreted as multiples of the
# maturity L50 of the paired stock. This is useful when applying the same
# fleet configuration across stocks with different growth characteristics.
# PopulateSelectivity() scales L5 and LFS by L50 before computing the curve;
# a Maturity object must be available at population time.
s_rel <- Selectivity(
  Pars  = list(L5 = 0.5, LFS = 0.9, Vmaxlen = 1),
  isRel = TRUE
)
isRel(s_rel)
#> [1] TRUE

## ---- Direct MeanAtAge array ----
# When Pars is empty (default), MeanAtAge can be supplied directly.
# The array must have dimensions Sim x Age x Year with named dimnames.
# Any values in MeanAtAge are preserved because Pars is empty.
ages     <- 0:20
sel_vals <- pmin(ages / 5, 1)   # ramp from 0 to 1, plateau at age 5

sel_array <- array(
  sel_vals,
  dim      = c(1, length(ages), 1),
  dimnames = list(Sim = 1, Age = ages, Year = 2000)
)

s_direct <- Selectivity(MeanAtAge = sel_array)
MeanAtAge(s_direct)
#> , , Year = 2000
#> 
#>    Age
#> Sim 0   1   2   3   4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
#>   1 0 0.2 0.4 0.6 0.8 1 1 1 1 1  1  1  1  1  1  1  1  1  1  1  1
#> 

## ---- isRel accessor and replacement ----
s <- Selectivity(Pars = list(L5 = 20, LFS = 35, Vmaxlen = 1))
isRel(s)
#> [1] FALSE
isRel(s) <- TRUE
isRel(s)
#> [1] TRUE

## ---- Attaching to / extracting from a Fleet object ----
# Passing a fleet object as the first argument returns its Selectivity slot.
f <- Fleet(Name = "Trawl")
Selectivity(f) <- Selectivity(Pars = list(L5 = 20, LFS = 35, Vmaxlen = 1))
Selectivity(f)
#> ── A  `?MSEtool::selectivity-class()` Object ──
#> 
#> `Pars`:
#> → "L5": 20
#> → "LFS": 35
#> → "Vmaxlen": 1
#> `Model`: `?MSEtool::DoubleNormal()`
#> 
#> `isRel`: FALSE
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `isAtLength`: TRUE
isRel(Selectivity(f))
#> [1] FALSE
```
