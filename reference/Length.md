# Length Constructor and Accessors

Construct a
[length](https://msetool.openmse.com/reference/length-class.md) object
defining the length-at-age schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Length` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. A `Length` object is required for all
[stock](https://msetool.openmse.com/reference/stock-class.md) objects.

## Usage

``` r
Length(
  Pars = list(),
  Model = NULL,
  Units = "mm",
  MeanAtAge = NULL,
  CVatAge = 0.1,
  Dist = "normal",
  TruncSD = 2,
  Timing = 0,
  Random = NULL,
  ALK = NULL,
  Classes = NULL,
  Misc = list()
)

Length(x) <- value

ALK(x)

ALK(x) <- value
```

## Arguments

- Pars:

  `list`. Named list of growth parameters. Element names must match the
  arguments of a built-in growth model (see
  [`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)).
  When `Pars` is non-empty and `Model` is `NULL`, the model is inferred
  automatically from the parameter names. An object that contains
  `Length` objects returns them; see *Pass-Through Access*. See
  *Specifying the Length-at-Age* and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full set of accepted input formats. A length-2 value is
  `Uniform(lower, upper)` bounds, except when `nSim = 2`, where it is
  one value per simulation. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Model:

  `character(1)` or `function`. Growth model identifier. When `NULL`
  (default), the model is inferred from `Pars`. May be set to a
  character string naming a built-in model or to a custom R function —
  see [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html). A custom
  function takes the size argument `Ages` (the basis it is evaluated on)
  and one argument for each parameter in `Pars`. Arguments with a
  default value are optional.

- Units:

  `character(1)`. Physical unit of length measurements. Must be one of
  the strings returned by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  (e.g., `"mm"`, `"cm"`). Default `"mm"`.

- MeanAtAge:

  `array` or `NULL`. Mean length at age with named dimensions
  `Sim × Age × Year`. Supply directly when bypassing the model-based
  approach (`Pars = list()`). Only the years at which values *change*
  need to be included;
  [`Extend()`](https://msetool.openmse.com/reference/Extend.md) fills
  the remainder. When `Pars` contains a matched model, any values here
  are **overwritten** during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md). A
  numeric vector of length `nAge` is also accepted and is converted to a
  `1 × nAge × 1` array automatically. Default `NULL`.

- CVatAge:

  `numeric(1)`, length-2 bounds vector, or `array`. Coefficient of
  variation of length-at-age within each age class, used to parameterise
  the within-age-class length distribution and to build the age-length
  key (`ALK`). A length-2 vector is treated as `Uniform(lower, upper)`
  bounds sampled once per simulation, except when `nSim = 2`, where it
  is one value per simulation. Default `0.1`.

- Dist:

  `character(1)`. Parametric distribution for length-at-age variability.
  Options are: `"normal"` (default) and `"lognormal"`).

- TruncSD:

  `numeric(1)`. Number of standard deviations at which the length
  distribution is truncated, preventing unrealistic tails in the `ALK`.
  Default `2`.

- Timing:

  `numeric(1)`. Fractional position within the time step at which length
  is measured: `0` = start of step, `1` = end of step. Shifts age class
  midpoints before computing the `ALK`. Relevant for seasonal models
  where growth occurs within a step. Default `0`.

- Random:

  `array` or `NULL`. Simulation- and year-specific random multipliers
  applied to growth parameters, enabling inter-annual or
  among-simulation variation in growth. Currently stored but not
  applied. Default `NULL`.

- ALK:

  `array` or `NULL`. Age-length key giving the probability that an
  individual of a given age belongs to each length class
  (`Sim × Age × Class × Year`). Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) from
  `MeanAtAge`, `CVatAge`, `Dist`, and `TruncSD`; supply directly only
  when overriding the computed key. Default `NULL`.

- Classes:

  `numeric` or `NULL`. Lower bounds of the length bins in units of
  `Units`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is
  open-ended. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) if
  `NULL`. Default `NULL`.

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [length](https://msetool.openmse.com/reference/length-class.md)
  object for slot accessors, or an object that contains `Length` objects
  for `Length<-` (see *Pass-Through Access*).

- value:

  For `Length<-`: a
  [length](https://msetool.openmse.com/reference/length-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).
  For `ALK<-`: a replacement age-length key array.

## Value

- `Length()` returns a
  [length](https://msetool.openmse.com/reference/length-class.md)
  object. If `Pars` contains `Length` objects, returns them (see
  *Pass-Through Access*).

- `Length<-` returns `x` with the `Length` slot replaced by `value` and
  the object re-validated.

- `ALK()` returns the age-length key array from `x`.

- `ALK<-` returns `x` with the `ALK` slot updated and the object
  re-validated.

## Details

### Specifying Length-at-Age

There are two ways to define the length schedule:

1.  **Model-based** (recommended): supply `Pars` with the named
    parameters for your chosen growth model (e.g.,
    `list(Linf = 80, K = 0.2, t0 = -0.5)` for von Bertalanffy). If
    `Model` is `NULL` and the parameter names uniquely identify a model,
    `Model` is set automatically. The `MeanAtAge` array and `ALK` are
    then populated by
    [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
    when the stock is added to an
    [`OM()`](https://msetool.openmse.com/reference/OM.md).

2.  **Direct array**: supply `MeanAtAge` with `Pars = list()`. Any
    values already present in `MeanAtAge` are preserved and are not
    overwritten during
    [`Populate()`](https://msetool.openmse.com/reference/Populate.md).

See [Specifying Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for more
details.

### Length Distribution and the ALK

Within each age class, lengths follow the distribution given by `Dist`,
centred on `MeanAtAge` with spread `CVatAge`, truncated at `TruncSD`
standard deviations. These parameters are used to build the age-length
key (`ALK`), which maps age-structured abundance to length-structured
quantities throughout the operating model. Retrieve the computed key
with `ALK(x)`.

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    Pars(len)         <- list(Linf = 80, K = 0.2, t0 = -0.5)
    Model(len)        <- "vonBert"
    Units(len)        <- "cm"
    MeanAtAge(len)    <- my_array
    CVatAge(len)      <- 0.08
    Dist(len)         <- "normal"
    TruncSD(len)      <- 3
    Timing(len)       <- 0
    ALK(len)          <- my_alk
    Classes(len)      <- seq(5, 80, by = 5)

## Pass-Through Access

When `Pars` is an object that contains `Length` objects, `Length()`
returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Length` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Length` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Length` slot of the life-history
  information.

`Length(x) <- value` replaces the slot of a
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

- [length](https://msetool.openmse.com/reference/length-class.md) for
  the class definition and slot-level documentation.

- [`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  for available growth models and required parameter sets.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

openMSE Technical Manual:
[Length-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-laa)

Other length:
[`length-class`](https://msetool.openmse.com/reference/length-class.md)

## Examples

``` r
# See LengthModels() for all available built-in growth models and the
# parameter names required for each.
LengthModels()
#> Model: `?MSEtool::Brody()`
#> Pars: `L0`, `Linf`, and `K`
#> Other argument(s): `Ages`
#> Class: `Length-at-Age-Model`
#> 
#> Model: `?MSEtool::Gompertz()`
#> Pars: `Linf`, `g`, and `a`
#> Other argument(s): `Ages`
#> Class: `Length-at-Age-Model`
#> 
#> Model: `?MSEtool::Richards()`
#> Pars: `Linf`, `K`, `t0`, and `d`
#> Other argument(s): `Ages`
#> Class: `Length-at-Age-Model`
#> 
#> Model: `?MSEtool::vonBert()`
#> Pars: `Linf`, `K`, and `t0`
#> Other argument(s): `Ages`
#> Class: `Length-at-Age-Model`
#> 

# ---- Model-based specification ----

## Constant parameters (scalar) — same value for every simulation and year
len <- Length(Pars = list(Linf = 100, K = 0.2, t0 = -0.1))

## Stochastic across simulations — Linf and K drawn from Uniform(lower, upper)
## once per simulation; t0 fixed at -0.1 in all simulations
len <- Length(Pars = list(Linf = c(90, 110),
                          K    = c(0.15, 0.25),
                          t0   = -0.1))

## Inter-annual random walk on Linf — log-normal with 5% CV
## LinfSD is removed from Pars after use
len <- Length(Pars = list(Linf    = c(90, 110),
                          LinfSD  = 0.05,
                          K       = c(0.15, 0.25),
                          t0      = -0.1))

## Time-varying parameters with named change-point arrays
## Only the years where values change need to be supplied; Extend() fills
## all intermediate and future years by forward-filling automatically.
nSim <- 48
## Linf increases in 2010 (two change points: 1990 and 2010)
Linf_arr <- array(
  c(rep(80, nSim), rep(90, nSim)),
  dim      = c(nSim, 2),
  dimnames = list(Sim = seq_len(nSim), Year = c(1990, 2010))
)
len <- Length(Pars = list(Linf = Linf_arr,
                          K    = c(0.15, 0.25),
                          t0   = -0.1))

# ---- Direct array specification ----

## Supply MeanAtAge directly (Pars left empty).
## A plain numeric vector of length nAge is accepted; it is treated as a
## single simulation, single year and replicated by Extend() as needed.
ages   <- 0:20
len_aa <- Length(MeanAtAge = 100 * (1 - exp(-0.2 * (ages + 0.5))))

## Named Sim × Age × Year array — two change-point years, single simulation.
## Extend() replicates Sim = 1 to all nSim simulations automatically.
maa <- array(
  c(100 * (1 - exp(-0.2 * (ages + 0.5))),   # 1990 schedule
    110 * (1 - exp(-0.2 * (ages + 0.5)))),   # 2010 schedule (Linf increased)
  dim      = c(1, length(ages), 2),
  dimnames = list(Sim = 1, Age = ages, Year = c(1990, 2010))
)
len_arr <- Length(MeanAtAge = maa)

# ---- Custom length class midpoints ----

## By default, Classes and the ALK are populated automatically during
## Populate(). 
# Supply Classes explicitly to override the default bin width.
len_cls <- Length(
  Pars    = list(Linf = 100, K = 0.2, t0 = -0.1),
  Classes = seq(from = 2.5, by = 5, length.out = 26)
)

# ---- Slot accessors ----

len <- Length(Pars = list(Linf = 100, K = 0.2, t0 = -0.1))

## Read slots
MeanAtAge(len)            # NULL until Populate() is called
#> NULL
CVatAge(len)
#> [1] 0.1
Units(len)
#> [1] "mm"

## Replace slots
Units(len)   <- "cm"
CVatAge(len) <- 0.08
TruncSD(len) <- 3

# ---- Attaching to a Stock ----

stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 20))
Length(stk) <- Length(Pars = list(Linf = 100, K = 0.2, t0 = -0.1))
Length(stk)
#> ── A  `?MSEtool::length-class()` Object ──
#> 
#> `Pars`:
#> → "Linf": 100
#> → "K": 0.2
#> → "t0": -0.1
#> `Model`: `?MSEtool::vonBert()`
#> 
#> `Units`: "mm"
#> `MeanAtAge`: not specified
#> `CVatAge`: 0.1
#> `Dist`: "normal"
#> `TruncSD`: 2
#> 
#> `Timing`: 0
#> `Random`: not specified
#> `ALK`: not specified
#> `Classes`: not specified

# ---- Populate ----

## The final populated object (typically done internally)
pop_len <- Populate(Length(stk))
pop_len
#> 
#> ── A  `?MSEtool::length-class()` Object ──
#> 
#> `Pars`:
#> > "Linf": 100
#> > "K": 0.2
#> > "t0": -0.1
#> `Model`: `?MSEtool::vonBert()`
#> 
#> `Units`: "mm"
#> `MeanAtAge`: "1 Sim x 11 Age x 1 Year array"
#> `CVatAge`: "1 Sim x 1 Age x 1 Year array"
#> `Dist`: "normal"
#> `TruncSD`: 2
#> 
#> `Timing`: 0
#> `Random`: not specified
#> `ALK`: "1 Sim x 11 Age x 39 Class x 1 Year array"
#> `Classes`: 0, 2.69, 5.38, 8.08, 10.77, 13.46, 16.15, 18.85, 21.54, 24.23,
#> 26.92, 29.62, 32.31, 35, 37.69, 40.38, 43.08, 45.77, …, 99.62, and 102.31

MeanAtAge(pop_len)
#> , , Year = 1950
#> 
#>    Age
#> Sim        0        1        2        3        4        5        6       7
#>   1 1.980133 19.74812 34.29532 46.20556 55.95683 63.94051 70.47698 75.8286
#>    Age
#> Sim        8        9       10
#>   1 80.21013 83.79742 86.73445
#> 
```
