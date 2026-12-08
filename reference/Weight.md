# Weight Constructor and Accessors

Construct a
[weight](https://msetool.openmse.com/reference/weight-class.md) object
defining the weight-at-age and weight-at-length schedules for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Weight` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. A `Weight` object is required for all
[stock](https://msetool.openmse.com/reference/stock-class.md) objects.

## Usage

``` r
Weight(
  Pars = list(),
  Model = NULL,
  Units = "kg",
  MeanAtAge = NULL,
  MeanAtLength = NULL,
  CVatAge = NULL,
  Dist = "lognormal",
  TruncSD = 2,
  Timing = 0,
  Random = NULL,
  AWK = NULL,
  Classes = NULL,
  Misc = list()
)

Weight(x) <- value

AWK(x)

AWK(x) <- value
```

## Arguments

- Pars:

  `list`. Named list of allometric parameters. Element names must match
  the arguments of a built-in weight model (see
  [`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)).
  When `Pars` is non-empty and `Model` is `NULL`, the model is inferred
  automatically from the parameter names. An object that contains
  `Weight` objects returns them; see *Pass-Through Access*. See
  *Specifying Weight-at-Age* and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full set of accepted input formats. A length-2 value is
  `Uniform(lower, upper)` bounds, except when `nSim = 2`, where it is
  one value per simulation. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Model:

  `character(1)` or `function`. Weight model identifier. When `NULL`
  (default), the model is inferred from `Pars`. May be set to a
  character string naming a built-in model or to a custom R function —
  see [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html). A custom
  function takes the size argument `Ages` or `Length` (the basis it is
  evaluated on) and one argument for each parameter in `Pars`. Arguments
  with a default value are optional.

- Units:

  `character(1)`. Physical unit of weight measurements. Must be one of
  the strings returned by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  (e.g., `"g"`, `"kg"`). Default `"kg"`.

- MeanAtAge:

  `array` or `NULL`. Mean weight at age with named dimensions
  `Sim × Age × Year`. Supply directly when bypassing the model-based
  approach (`Pars = list()`). Only the years at which values *change*
  need to be included;
  [`Extend()`](https://msetool.openmse.com/reference/Extend.md) fills
  the remainder. When `Pars` contains a matched model, any values here
  are **overwritten** during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md). A
  numeric vector of length `nAge` is also accepted and is converted to a
  `1 × nAge × 1` array automatically. Default `NULL`.

- MeanAtLength:

  `array` or `NULL`. Mean weight at length with named dimensions
  `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-length weight model is used (see *At-Length Models*); may also
  be supplied directly. When `MeanAtLength` is populated and `MeanAtAge`
  is not,
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  converts it to `MeanAtAge` via the age-length key (`ALK`) from a
  [length](https://msetool.openmse.com/reference/length-class.md)
  object. A numeric vector is also accepted and converted to a
  `1 × nClass × 1` array automatically, using `Classes` if supplied or
  the [length](https://msetool.openmse.com/reference/length-class.md)
  object's own `Classes` otherwise; if `Classes` differs from the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's, the `ALK` is recalculated on `Classes`. Default `NULL`.

- CVatAge:

  `numeric(1)`, length-2 bounds vector, `array`, or `NULL`. Coefficient
  of variation of weight-at-age, used to parameterise the
  within-age-class weight distribution and to build the age-weight key
  (`AWK`). A length-2 vector is treated as `Uniform(lower, upper)`
  bounds sampled once per simulation, except when `nSim = 2`, where it
  is one value per simulation. When `NULL` (default), no `AWK` is
  constructed; for most models weight variability is propagated through
  the `ALK` and a length-weight relationship rather than through
  `CVatAge` directly.

- Dist:

  `character(1)`. Parametric distribution for weight-at-age variability.
  Options are `"lognormal"` (default) and `"normal"`.

- TruncSD:

  `numeric(1)`. Number of standard deviations at which the weight
  distribution is truncated. Default `2`.

- Timing:

  `numeric(1)`. Fractional position within the time step at which weight
  is measured: `0` = start of step, `1` = end of step. Default `0`.

- Random:

  `array` or `NULL`. Simulation- and year-specific random multipliers
  applied to weight parameters. Currently stored but not applied.
  Default `NULL`.

- AWK:

  `array` or `NULL`. Age-weight key giving the probability that an
  individual of a given age belongs to each weight class
  (`Sim × Age × Class × Year`). Only populated during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `CVatAge` is non-`NULL`; supply directly only when overriding the
  computed key. Default `NULL`.

- Classes:

  `numeric` or `NULL`. Lower bounds of the weight bins in units of
  `Units`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is
  open-ended. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `CVatAge` is non-`NULL` and `Classes` is `NULL`. Default `NULL`.

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [weight](https://msetool.openmse.com/reference/weight-class.md)
  object for slot accessors, or an object that contains `Weight` objects
  for `Weight<-` (see *Pass-Through Access*).

- value:

  For `Weight<-`: a
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).
  For `AWK<-`: a replacement age-weight key array.

## Value

- `Weight()` returns a
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object. If `Pars` contains `Weight` objects, returns them (see
  *Pass-Through Access*).

- `Weight<-` returns `x` with the `Weight` slot replaced and the object
  re-validated.

- `AWK()` returns the age-weight key array from `x`.

- `AWK<-` returns `x` with the `AWK` slot updated and the object
  re-validated.

## Details

### Specifying Weight-at-Age

There are two ways to define the weight schedule:

**Model-based** (recommended): supply `Pars` with named parameters
matching a built-in model (see
[`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)).
If `Model = NULL` and the parameter names uniquely match a model, the
model is resolved automatically. `MeanAtAge` is then populated by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
the stock is added to an
[`OM()`](https://msetool.openmse.com/reference/OM.md):

    # Power-law length-weight — model inferred from Pars names
    wt <- Weight(Pars = list(a = 0.01, b = 3.0))

    # Stochastic a across simulations
    wt <- Weight(Pars = list(a = c(0.008, 0.012), b = 3.0))

    # Time-varying a (increases in 2010; Extend() fills the rest)
    a_arr <- array(c(0.01, 0.012), dim = c(1, 2),
                   dimnames = list(Sim = 1, Year = c(1990, 2010)))
    wt <- Weight(Pars = list(a = a_arr, b = 3.0))

    # Inter-annual random walk on a (log-normal, SD = 0.1)
    wt <- Weight(Pars = list(a = 0.01, aSD = 0.1, b = 3.0))

**Direct array**: supply `MeanAtAge` (or `MeanAtLength`) with
`Pars = list()`. Values are preserved during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md):

    ages  <- 0:20
    wt_aa <- Weight(MeanAtAge = 0.01 * (100 * (1 - exp(-0.2 * ages)))^3)

See [Specifying Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for full
details on input formats and the rules that govern how `Pars`, `Model`,
and `MeanAt*` arrays interact.

### At-Length Weight Models

Some built-in weight models (those whose class contains `"at-Length"`)
take a [length](https://msetool.openmse.com/reference/length-class.md)
object as input and produce `MeanAtLength` rather than `MeanAtAge`
directly. In this case a populated
[`Length()`](https://msetool.openmse.com/reference/Length.md) object
must be passed to
[`Populate()`](https://msetool.openmse.com/reference/Populate.md). The
resulting `MeanAtLength` is then converted to `MeanAtAge` automatically
via the age-length key (`ALK`). The same conversion applies when
`MeanAtLength` is supplied directly by the user.

### The Age-Weight Key

The `AWK` is only constructed when `CVatAge` is non-`NULL`. For most
operating models weight variability is captured through the `ALK` and a
length-weight relationship, so `CVatAge` is typically left at its
default of `NULL`.

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    Pars(wt)          <- list(a = 0.01, b = 3.0)
    Model(wt)         <- "LengthWeight"
    Units(wt)         <- "kg"
    MeanAtAge(wt)     <- my_array
    MeanAtLength(wt)  <- my_length_array
    CVatAge(wt)       <- 0.1
    Dist(wt)          <- "lognormal"
    TruncSD(wt)       <- 3
    Timing(wt)        <- 0
    AWK(wt)           <- my_awk
    Classes(wt)       <- seq(0, 5, by = 0.5)

## Pass-Through Access

When `Pars` is an object that contains `Weight` objects, `Weight()`
returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Weight` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Weight` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Weight` slot of the life-history
  information.

`Weight(x) <- value` replaces the slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md),
[om](https://msetool.openmse.com/reference/om-class.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md),
[lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md),
or
[lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
object, or of each object in a list of them. When `x` has more than one
stock, `value` must be a list named by stock (see
[`StockNames()`](https://msetool.openmse.com/reference/Names.md)). The
slot cannot be replaced in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
because it was used to simulate the historical dynamics.

## See also

- [weight](https://msetool.openmse.com/reference/weight-class.md) for
  the class definition and slot-level documentation.

- [`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)
  for available weight models and required parameter sets.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  companion length schedule, required when using at-length weight
  models.

openMSE Technical Manual:
[Weight-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-waa)

Other weight:
[`weight-class`](https://msetool.openmse.com/reference/weight-class.md)

## Examples

``` r
# See WeightModels() for all available built-in weight models and the
# parameter names required for each.
WeightModels()
#> Model: `?MSEtool::WeightatAge()`
#> Pars: `a` and `b`
#> Other argument(s): `Ages`
#> Class: `Weight-at-Age-Model`
#> 
#> Model: `?MSEtool::WeightatLength()`
#> Pars: `Alpha` and `Beta`
#> Other argument(s): `Length`
#> Class: `Weight-at-Length-Model`
#> 
#> Model: `?MSEtool::WeightatMeanLength()`
#> Pars: `alpha` and `beta`
#> Other argument(s): `Length`
#> Class: `Weight-at-Age-Model`
#> 

# ---- Model-based specification ----

## Constant parameters (scalar) — same value for every simulation and year
wt <- Weight(Pars = list(a = 0.01, b = 3.0))

## Stochastic across simulations — a drawn from Uniform(lower, upper)
## once per simulation; b fixed in all simulations
wt <- Weight(Pars = list(a = c(0.008, 0.012), b = 3.0))

## Inter-annual random walk on a — log-normal with 10% CV
## aSD is removed from Pars after use
wt <- Weight(Pars = list(a    = c(0.008, 0.012),
                         aSD  = 0.1,
                         b    = 3.0))

## Time-varying parameters with named change-point arrays
## Only the years where values change need to be supplied; Extend() fills
## all intermediate and future years by forward-filling automatically.
nSim <- 48

## a increases in 2010 (two change points: 1990 and 2010)
a_arr <- array(
  c(rep(0.01, nSim), rep(0.012, nSim)),
  dim      = c(nSim, 2),
  dimnames = list(Sim = seq_len(nSim), Year = c(1990, 2010))
)
wt <- Weight(Pars = list(a = a_arr, b = 3.0))

# ---- Direct array specification ----

## Supply MeanAtAge directly (Pars left empty).
## A plain numeric vector of length nAge is accepted; it is treated as a
## single simulation, single year and replicated by Extend() as needed.
ages  <- 0:20
Linf  <- 100; K <- 0.2; t0 <- -0.1; a <- 0.01; b <- 3
wt_aa <- Weight(MeanAtAge = a * (Linf * (1 - exp(-K * (ages - t0))))^b)

## Named Sim x Age x Year array — two change-point years, single simulation.
## Extend() replicates Sim = 1 to all nSim simulations automatically.
maa <- array(
  c(a * (Linf       * (1 - exp(-K * (ages - t0))))^b,   # 1990 schedule
    a * (Linf * 1.1 * (1 - exp(-K * (ages - t0))))^b),  # 2010 (Linf up 10%)
  dim      = c(1, length(ages), 2),
  dimnames = list(Sim = 1, Age = ages, Year = c(1990, 2010))
)
wt_arr <- Weight(MeanAtAge = maa)

## Supply MeanAtLength directly — converted to MeanAtAge via the ALK
## during Populate() when a Length object is provided.
lens      <- seq(5, 120, by = 5)
wt_al <- Weight(
  MeanAtLength = array(
    a * lens^b,
    dim      = c(1, length(lens), 1),
    dimnames = list(Sim = 1, Length = lens, Year = 1990)
  )
)

# ---- Slot accessors ----

wt <- Weight(Pars = list(a = 0.01, b = 3.0))

## Read slots
MeanAtAge(wt)     # NULL until Populate() is called
#> NULL
MeanAtLength(wt)  # NULL until Populate() is called (at-length models only)
#> NULL
CVatAge(wt)       # NULL by default; AWK is only built when non-NULL
#> NULL
Units(wt)
#> [1] "kg"

## Replace slots
Units(wt)   <- "kg"
TruncSD(wt) <- 3

# ---- Attaching to a Stock ----

stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 20))
Length(stk) <- Length(Pars = list(Linf = 100, K = 0.2, t0 = -0.1))
Weight(stk) <- Weight(Pars = list(a = 0.01, b = 3.0))
Weight(stk)
#> ── A  `?MSEtool::weight-class()` Object ──
#> 
#> `Pars`:
#> → "a": 0.01
#> → "b": 3
#> `Model`: `?MSEtool::WeightatAge()`
#> 
#> `Units`: "kg"
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `CVatAge`: not specified
#> `Dist`: "lognormal"
#> `TruncSD`: 2
#> 
#> `Timing`: 0
#> `Random`: not specified
#> `AWK`: not specified
#> `Classes`: not specified

# ---- Populate ----

## The final populated object (typically done internally).
## Weight-at-length is calculated from a populated Length object.
pop_wt <- Populate(Weight(stk), Ages = Ages(MaxAge = 20),
                   Length = Populate(Length(stk)))
pop_wt
#> 
#> ── A  `?MSEtool::weight-class()` Object ──
#> 
#> `Pars`:
#> > "a": 0.01
#> > "b": 3
#> `Model`: `?MSEtool::WeightatAge()`
#> 
#> `Units`: "kg"
#> `MeanAtAge`: "1 Sim x 21 Age x 1 Year array"
#> `MeanAtLength`: "1 Sim x 39 Class x 1 Year array"
#> `CVatAge`: not specified
#> `Dist`: "lognormal"
#> `TruncSD`: 2
#> 
#> `Timing`: 0
#> `Random`: not specified
#> `AWK`: not specified
#> `Classes`: not specified
```
