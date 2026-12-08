# Retention

Construct and manipulate a
[retention](https://msetool.openmse.com/reference/retention-class.md)
object defining retention-at-age, retention-at-length, or
retention-at-weight for a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) object.
Retention is optional; if not specified, all age and length classes are
assumed fully retained.

## Usage

``` r
Retention(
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

Retention(x) <- value
```

## Arguments

- Pars:

  Named list of retention parameters passed to the retention model
  function. Parameter names must match the arguments of the chosen model
  (see
  [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)).
  Arguments with a default value (e.g. `MaxRet = 1`, `Rmaxlen = 1`) are
  optional and take their default when omitted. Each element may be a
  scalar, vector, or array; see [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted formats. Default [`list()`](https://rdrr.io/r/base/list.html)
  (empty).

  If `Pars` and `Model` are both provided, `MeanAtAge` is computed from
  the model and any values already in `MeanAtAge` are overwritten. To
  preserve a user-specified `MeanAtAge`, leave `Pars = list()` (the
  default).

  An object that contains `Retention` objects returns them; see
  *Pass-Through Access*.

- Model:

  Character or function or `NULL`. Retention model identifier. If `NULL`
  (default), the model is inferred automatically from the names in
  `Pars`. May also be supplied as a custom R function with arguments
  matching those in `Pars`. See
  [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
  for built-in options. A custom function takes the size argument
  `Ages`, `Length`, or `Weight` (the basis it is evaluated on) and one
  argument for each parameter in `Pars`. Arguments with a default value
  are optional.

- MeanAtAge:

  Numeric array or `NULL`. Mean retention-at-age with dimensions
  `Sim x Age x Year` (area dimension added during population). Used
  directly when `Pars` is empty. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted array formats. **Note:** if `Pars` holds a resolvable model,
  any values supplied here are overwritten during population.

- MeanAtLength:

  Numeric array or `NULL`. Mean retention-at-length with dimensions
  `Sim x Class x Year`. If provided, `Pars` is empty, and `MeanAtAge` is
  not supplied, `MeanAtAge` is derived from it via the age-length key. A
  numeric vector is also accepted and converted to a `1 x nClass x 1`
  array automatically, using `Classes` if supplied or the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's own `Classes` otherwise; if `Classes` differs from the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's, the `ALK` is recalculated on `Classes`.

- MeanAtWeight:

  Numeric array or `NULL`. Mean retention-at-weight with dimensions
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

  Logical. If `TRUE`, the length parameters of an at-length model
  (`LR5`, `LFR`, `RL50`, `RL50_95`, `RL`) are interpreted as multiples
  of the length-at-50%-maturity (`L50`) of the paired stock rather than
  absolute length values. A
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object must be available to
  [`PopulateRetention()`](https://msetool.openmse.com/reference/PopulateRetention.md)
  for scaling to occur. Default `FALSE`.

- isAtLength:

  Logical. Whether `MeanAtLength`/`MeanAtWeight` (or an
  at-length/at-weight `Model`) reflect a genuinely length- or weight-
  retention schedule. Set `FALSE` when retention is only meaningfully
  defined at age (e.g. imported from an age-structured assessment);
  fleet retained weight-at-age then equals the selected weight-at-age.
  Set to `FALSE` automatically when retention is supplied only as
  `MeanAtAge` or `MeanAtWeight`. Default `TRUE`.

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object, or an object that contains `Retention` objects for
  `Retention<-` (see *Pass-Through Access*).

- value:

  For `Retention<-`: a
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object, or a list of them named by fleet or by stock and fleet (see
  *Pass-Through Access*).

## Value

- `Retention()` returns a
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object. If `Pars` contains `Retention` objects, returns them (see
  *Pass-Through Access*).

- `Retention<-` returns `x` with the `Retention` slot replaced by
  `value`.

## Details

Retention is optional for all
[fleet](https://msetool.openmse.com/reference/fleet-class.md) objects.
It defines the probability that a selected fish is retained, on a scale
from 0 to 1. Fish that are selected but not retained are treated as
discards, and their fate is determined by
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md).

When no
[retention](https://msetool.openmse.com/reference/retention-class.md)
object is supplied,
[`PopulateRetention()`](https://msetool.openmse.com/reference/PopulateRetention.md)
sets full retention (1) for all age and length classes.

### Specifying Retention

There are two ways to specify retention:

**Model-based** (recommended): supply `Pars` as a named list whose
element names match the arguments of a built-in or custom model
function. The model is resolved automatically unless `Model` is
specified explicitly. See
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
for available models and their required parameters, and [Specifying
Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for how
parameter values are structured across simulations and years.

Available model families are: logistic (at-age, at-length, at-weight,
with optional `MaxRet` asymptote), knife-edge (at-age, at-length), and
double-normal (at-length, at-weight). At-length and at-weight schedules
are converted to at-age internally using the age-length or age-weight
key.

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

When `isRel = TRUE`, the length parameters of an at-length model (`LR5`,
`LFR`, `RL50`, `RL50_95`, `RL`) are multiplied by the maturity `L50` of
the paired stock before the retention curve is computed, and `isRel` is
then set to `FALSE`. A custom model function is scaled the same way when
its parameters use these names. `isRel = TRUE` with an at-age or
at-weight model is an error. `L50` is found as for
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
and retention is re-scaled when the object is populated again after
maturity changes.

### Attaching to a Fleet

A [retention](https://msetool.openmse.com/reference/retention-class.md)
object can be attached to a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) with
`Retention(Fleet) <- MyRetention` and retrieved with `Retention(Fleet)`.

Individual slots may be accessed or modified using
[`Pars()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Model()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtAge()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtLength()`](https://msetool.openmse.com/reference/Model-accessors.md),
[`MeanAtWeight()`](https://msetool.openmse.com/reference/Model-accessors.md),
and
[`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md).

The `isRel` and `isAtLength` slots are accessed with
[`isRel()`](https://msetool.openmse.com/reference/Selectivity.md) and
[`isAtLength()`](https://msetool.openmse.com/reference/Selectivity.md).

## Pass-Through Access

When `Pars` is an object that contains `Retention` objects,
`Retention()` returns them instead of constructing a new object:

- a [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object: its `Retention` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object: a
  list by stock of lists by fleet, with the `Retention` slot of each
  fleet. A list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects,
  or a list of them by stock, returns a list with the same structure.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or
  an
  [exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)
  or
  [exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
  object or a list of them: the `Retention` slot of the exploitation
  information.

- an [advice](https://msetool.openmse.com/reference/advice-class.md)
  object: the retention set by an MP. The slot of these objects can also
  be replaced.

`Retention(x) <- value` replaces the slot of a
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

- [retention](https://msetool.openmse.com/reference/retention-class.md)
  for the class definition and slot-level documentation.

- [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
  for available model functions and their parameters.

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
  enclosing fleet constructor.

- [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  for related fleet components.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for how
  `Pars`, `Model`, and `MeanAt*` arrays are structured.

- [`PopulateRetention()`](https://msetool.openmse.com/reference/PopulateRetention.md)
  for population details.

openMSE Technical Manual:
[Retention](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-retention)

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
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
## ---- List available retention models ----
RetentionModels()
#> Model: `?MSEtool::DoubleNormalRetention()`
#> Pars: `LR5`, `LFR`, and `Rmaxlen`
#> Other argument(s): `Length`
#> Class: `Retention-at-Length-Model`
#> 
#> Model: `?MSEtool::DoubleNormalRetentionWeight()`
#> Pars: `WR5`, `WFR`, and `Rmaxweight`
#> Other argument(s): `Weight`
#> Class: `Retention-at-Weight-Model`
#> 
#> Model: `?MSEtool::RetentionAtAge()`
#> Pars: `RA50`, `RA50_95`, and `MaxRet`
#> Other argument(s): `Ages`
#> Class: `Retention-at-Age-Model`
#> 
#> Model: `?MSEtool::RetentionAtLength()`
#> Pars: `RL50`, `RL50_95`, and `MaxRet`
#> Other argument(s): `Length`
#> Class: `Retention-at-Length-Model`
#> 
#> Model: `?MSEtool::RetentionAtWeight()`
#> Pars: `RW50`, `RW50_95`, and `MaxRet`
#> Other argument(s): `Weight`
#> Class: `Retention-at-Weight-Model`
#> 
#> Model: `?MSEtool::RetentionKnifeEdgeAge()`
#> Pars: `RA`
#> Other argument(s): `Ages`
#> Class: `Retention-at-Age-Model`
#> 
#> Model: `?MSEtool::RetentionKnifeEdgeLength()`
#> Pars: `RL`
#> Other argument(s): `Length`
#> Class: `Retention-at-Length-Model`
#> 

## ---- Default: full retention ----
# An empty Retention object causes PopulateRetention() to set retention = 1
# for all age and length classes (all fish retained).
r_full <- Retention()
r_full
#> ── A  `?MSEtool::retention-class()` Object ──
#> 
#> `Pars`:
#> `Model`:
#> 
#> `isRel`: FALSE
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `isAtLength`: TRUE

## ---- Double-normal retention-at-length (asymptotic) ----
# LR5: length at 5% retention; LFR: length at full retention;
# Rmaxlen = 1 produces asymptotic (full) retention above LFR.
r_asymptotic <- Retention(
  Pars = list(LR5 = 15, LFR = 28, Rmaxlen = 1)
)

## ---- Double-normal retention-at-length (dome-shaped) ----
# Rmaxlen < 1 allows retention to decline at larger lengths, representing
# a slot limit or size-based discard regulation.
r_dome <- Retention(
  Pars = list(LR5 = 15, LFR = 28, Rmaxlen = 0.4)
)

## ---- Logistic retention-at-length ----
# RL50: length at 50% retention; RL50_95: increment to 95% retention.
# MaxRet (default 1) caps the asymptote, allowing partial retention.
r_logistic <- Retention(
  Pars = list(RL50 = 25, RL50_95 = 8)
)

## ---- Logistic retention with partial maximum retention ----
# MaxRet < 1 models a fishery where large fish are only partially retained
# even at full selectivity (e.g. voluntary high-grading or regulatory caps).
r_partial <- Retention(
  Pars = list(RL50 = 25, RL50_95 = 8, MaxRet = 0.7)
)

## ---- Logistic retention-at-age ----
r_age <- Retention(
  Pars = list(RA50 = 3, RA50_95 = 2)
)

## ---- Knife-edge retention-at-length ----
# Full retention at or above RL; zero below (e.g. minimum size limit).
r_knife <- Retention(
  Pars = list(RL = 25)
)

## ---- Relative parameters (isRel = TRUE) ----
# When isRel = TRUE, LR5 and LFR are interpreted as multiples of the
# maturity L50 of the paired stock. A Maturity object must be available
# to PopulateRetention() for scaling to occur.
r_rel <- Retention(
  Pars  = list(LR5 = 0.4, LFR = 0.8, Rmaxlen = 1),
  isRel = TRUE
)

## ---- Direct MeanAtAge array ----
# When Pars is empty (default), MeanAtAge can be supplied directly.
# Values are preserved because Pars is empty.
ages      <- 0:20
ret_vals  <- ifelse(ages >= 3 & ages <= 12, 1, 0)  # slot limit: retain ages 3-12

ret_array <- array(
  ret_vals,
  dim      = c(1, length(ages), 1),
  dimnames = list(Sim = 1, Age = ages, Year = 2000)
)

r_direct <- Retention(MeanAtAge = ret_array)
MeanAtAge(r_direct)
#> , , Year = 2000
#> 
#>    Age
#> Sim 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
#>   1 0 0 0 1 1 1 1 1 1 1  1  1  1  0  0  0  0  0  0  0  0
#> 

## ---- Attaching to / extracting from a Fleet object ----
f <- Fleet(Name = "Trawl")
Retention(f) <- Retention(Pars = list(LR5 = 15, LFR = 28, Rmaxlen = 1))
Retention(f)
#> 
#> ── A  `?MSEtool::retention-class()` Object ──
#> 
#> `Pars`:
#> → "LR5": 15
#> → "LFR": 28
#> → "Rmaxlen": 1
#> `Model`: `?MSEtool::DoubleNormalRetention()`
#> 
#> `isRel`: FALSE
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `isAtLength`: TRUE
```
