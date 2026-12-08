# Fecundity Constructor and Accessors

Construct a
[fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
object defining the fecundity schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Fecundity` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. `Fecundity` is optional — see *Default Behaviour*
below.

## Usage

``` r
Fecundity(
  Pars = list(),
  Model = NULL,
  Units = "eggs",
  MeanAtAge = NULL,
  MeanAtLength = NULL,
  MeanAtWeight = NULL,
  Classes = NULL,
  Timing = NULL,
  Misc = list()
)

Fecundity(x) <- value
```

## Arguments

- Pars:

  `list`. Named list of fecundity parameters. Element names must match
  the arguments of a built-in fecundity model (see
  [`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md)).
  When `Pars` is non-empty and `Model` is `NULL`, the model is inferred
  automatically from the parameter names. An object that contains
  `Fecundity` objects returns them; see *Pass-Through Access*. See also
  [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full set of accepted input formats. A length-2 value is
  `Uniform(lower, upper)` bounds, except when `nSim = 2`, where it is
  one value per simulation. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Model:

  `character(1)` or `function`. Fecundity model identifier. When `NULL`
  (default), the model is inferred from `Pars`. May be set to a
  character string naming a built-in model or to a custom R function —
  see [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html). A custom
  function takes the size argument `Ages` or `Length` (the basis it is
  evaluated on) and one argument for each parameter in `Pars`. Arguments
  with a default value are optional.

- Units:

  `character(1)`. Unit of reproductive output (e.g., `"eggs"`). Sets the
  unit of the `SProduction` slot in
  [hist](https://msetool.openmse.com/reference/hist-class.md) output
  objects. Default `"eggs"`.

- MeanAtAge:

  `array` or `NULL`. Mean fecundity-at-age with named dimensions
  `Sim × Age × Year`. Supply directly when bypassing the model-based
  approach (`Pars = list()`). Only the years at which values *change*
  need to be included;
  [`Extend()`](https://msetool.openmse.com/reference/Extend.md) fills
  the remainder. When `Pars` contains a matched model, any values here
  are **overwritten** during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md). A
  numeric vector of length `nAge` is also accepted and converted to a
  `1 × nAge × 1` array automatically. Default `NULL`.

- MeanAtLength:

  `array` or `NULL`. Mean fecundity-at-length with named dimensions
  `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-length fecundity model is used; may also be supplied directly.
  When `MeanAtLength` is populated and `MeanAtAge` is not,
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  converts it to `MeanAtAge` via the age-length key (`ALK`) from a
  [length](https://msetool.openmse.com/reference/length-class.md)
  object. A numeric vector is also accepted and converted to a
  `1 × nClass × 1` array automatically, using `Classes` if supplied or
  the [length](https://msetool.openmse.com/reference/length-class.md)
  object's own `Classes` otherwise; if `Classes` differs from the
  [length](https://msetool.openmse.com/reference/length-class.md)
  object's, the `ALK` is recalculated on `Classes`. Default `NULL`.

- MeanAtWeight:

  `array` or `NULL`. Mean fecundity at weight with named dimensions
  `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-weight fecundity model is used; may also be supplied directly.
  When `MeanAtWeight` is populated and `MeanAtAge` is not,
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  converts it to `MeanAtAge` via the age-weight key (`AWK`) from a
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object. Requires a populated
  [weight](https://msetool.openmse.com/reference/weight-class.md) with a
  non-`NULL` `CVatAge` slot so that the `AWK` exists. A numeric vector
  is also accepted and converted to a `1 × nClass × 1` array
  automatically, using `Classes` if supplied or the
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object's own `Classes` otherwise. Default `NULL`.

- Classes:

  `numeric` or `NULL`. Age classes, or lower bounds of the length bins,
  corresponding to the `MeanAt*` array in use. For length bins, Bin `k`
  spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.
  Default `NULL`.

- Timing:

  `array` or `NULL`. Not used. Spawning time within the time step is set
  by `SRR@SpawnTimeFrac` (see
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md)). Default
  `NULL`.

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  object for slot accessors, or an object that contains `Fecundity`
  objects for `Fecundity<-` (see *Pass-Through Access*).

- value:

  For `Fecundity<-`: a
  [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).

## Value

- `Fecundity()` returns a
  [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  object. If `Pars` contains `Fecundity` objects, returns them (see
  *Pass-Through Access*).

- `Fecundity<-` returns `x` with the `Fecundity` slot replaced and the
  object re-validated.

## Details

### Default Behaviour When Omitted

`Fecundity` is optional. When this object is empty (the default),
[`Populate()`](https://msetool.openmse.com/reference/Populate.md)
computes spawning production (`SProduction` in
[hist](https://msetool.openmse.com/reference/hist-class.md) output) as
mature weight-at-age — the product of `Weight@MeanAtAge` and
`Maturity@MeanAtAge`. In this case `SProduction` equals spawning biomass
(`SBiomass`) and both slots carry the same values.

When this object is populated, `SProduction` is computed in the units of
`Units` (e.g. eggs per individual multiplied through maturity), allowing
reproductive output to differ from biomass. This is relevant for species
where egg production is not proportional to body weight — for example,
batch-spawning fish or species with strongly size-dependent clutch size.

### Specifying Fecundity

There are two ways to define the fecundity schedule; see [Specifying
Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for full
details on input formats and the rules that govern how `Pars`, `Model`,
and `MeanAt*` arrays interact.

**Model-based** (recommended): supply `Pars` with named parameters
matching a built-in model (see
[`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md)).
If `Model = NULL` and the parameter names uniquely match a model, the
model is resolved automatically. `MeanAtAge` is then populated by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
the stock is added to an
[`OM()`](https://msetool.openmse.com/reference/OM.md):

    # Logistic fecundity-at-length (FecundityAtLength) — model inferred from Pars names
    fec <- Fecundity(Pars = list(L50 = 60, L50_95 = 10, MaxFec = 1000))

    # Stochastic L50 across simulations
    fec <- Fecundity(Pars = list(L50 = c(55, 65), L50_95 = 10, MaxFec = 1000))

    # Time-varying MaxFec (increases in 2010; Extend() fills the rest)
    MaxFec_arr <- array(c(1000, 1200), dim = c(1, 2),
                        dimnames = list(Sim = 1, Year = c(1990, 2010)))
    fec <- Fecundity(Pars = list(L50 = 60, L50_95 = 10, MaxFec = MaxFec_arr))

    # Inter-annual random walk on MaxFec (log-normal, SD = 0.1)
    fec <- Fecundity(Pars = list(L50 = 60, L50_95 = 10, MaxFec = c(800, 1200),
                                 MaxFecSD = 0.1))

**Direct array**: supply `MeanAtAge` (or `MeanAtLength`) with
`Pars = list()`. Values are preserved during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md):

    ages  <- 0:20
    fec_aa <- Fecundity(
      MeanAtAge = array(
        1000 * seq(0, 1, length.out = length(ages))^2,
        dim      = c(1, length(ages), 1),
        dimnames = list(Sim = 1, Age = ages, Year = 1990)
      )
    )

### At-Length Models

Models whose class contains `"at-Length"` produce `MeanAtLength`, which
is converted to `MeanAtAge` via the `ALK` — a populated
[`Length()`](https://msetool.openmse.com/reference/Length.md) object
must be passed to
[`Populate()`](https://msetool.openmse.com/reference/Populate.md).

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    Pars(fec)          <- list(L50 = 60, L50_95 = 10, MaxFec = 1000)
    Model(fec)         <- "FecundityAtLength"
    Units(fec)         <- "eggs"
    MeanAtAge(fec)     <- my_array
    MeanAtLength(fec)  <- my_length_array
    Classes(fec)       <- 0:20

## Pass-Through Access

When `Pars` is an object that contains `Fecundity` objects,
`Fecundity()` returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Fecundity` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Fecundity` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Fecundity` slot of the life-history
  information.

`Fecundity(x) <- value` replaces the slot of a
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

- [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  for the class definition and slot-level documentation.

- [`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  for available models and required parameter sets.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  companion length schedule, required when using at-length fecundity
  models.

- [`Weight()`](https://msetool.openmse.com/reference/Weight.md) and
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md) for
  the schedules used in the default spawning biomass calculation.

- [`SRR()`](https://msetool.openmse.com/reference/SRR.md) for spawning
  timing within the time step.

openMSE Technical Manual:
[Fecundity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-fecundity)

Other fecundity:
[`fecundity-class`](https://msetool.openmse.com/reference/fecundity-class.md)

## Examples

``` r
# See FecundityModels() for all available built-in fecundity models and the
# parameter names required for each. All models use a logistic 50/95
# parameterisation with an asymptote of MaxFec.
FecundityModels()
#> Model: `?MSEtool::FecundityAtAge()`
#> Pars: `A50`, `A50_95`, and `MaxFec`
#> Other argument(s): `Ages`
#> Class: `Fecundity-at-Age-Model`
#> 
#> Model: `?MSEtool::FecundityAtLength()`
#> Pars: `L50`, `L50_95`, and `MaxFec`
#> Other argument(s): `Length`
#> Class: `Fecundity-at-Length-Model`
#> 
#> Model: `?MSEtool::FecundityAtWeight()`
#> Pars: `W50`, `W50_95`, and `MaxFec`
#> Other argument(s): `Weight`
#> Class: `Fecundity-at-Weight-Model`
#> 

# ---- Default behaviour (Fecundity omitted) ----

## When Fecundity is left empty, Populate() computes SProduction as mature
## weight-at-age (Weight@MeanAtAge * Maturity@MeanAtAge), so SProduction
## equals SBiomass. This is appropriate for most species.
stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 20))
Fecundity(stk)    # empty fecundity-class object
#> ── A  `?MSEtool::fecundity-class()` Object ──
#> 
#> `Pars`:
#> `Model`:
#> 
#> `Units`: "eggs"
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `Timing`: not specified

# ---- Model-based specification — age-based ----

## FecundityAtAge: logistic fecundity-at-age
## A50     = age at 50% maximum fecundity
## A50_95  = age interval from 50% to 95% maximum fecundity
## MaxFec  = asymptotic (maximum) fecundity

## Constant parameters — same value for every simulation and year
fec <- Fecundity(Pars = list(A50 = 4, A50_95 = 2, MaxFec = 1e6))

## Stochastic A50 across simulations — drawn from Uniform(lower, upper)
fec <- Fecundity(Pars = list(A50    = c(3, 5),
                             A50_95 = 2,
                             MaxFec = 1e6))


## Time-varying MaxFec with named change-point arrays
## Only the years where values change need to be supplied; Extend() fills
## all intermediate and future years by forward-filling automatically.
nSim <- 48

mf_arr <- array(
  c(rep(1e6, nSim), rep(1.2e6, nSim)),   # MaxFec increases in 2010
  dim      = c(nSim, 2),
  dimnames = list(Sim = seq_len(nSim), Year = c(1990, 2010))
)
fec <- Fecundity(Pars = list(A50    = c(3, 5),
                             A50_95 = 2,
                             MaxFec = mf_arr))


# ---- Model-based specification — length-based ----

## FecundityAtLength: logistic fecundity-at-length
## L50     = length at 50% maximum fecundity
## L50_95  = length interval from 50% to 95% maximum fecundity
fec_l <- Fecundity(Pars = list(L50    = 40,
                               L50_95 = 8,
                               MaxFec = 1e6))

# ---- Model-based specification — weight-based ----

## FecundityAtWeight: logistic fecundity-at-weight
## W50     = weight at 50% maximum fecundity
## W50_95  = weight interval from 50% to 95% maximum fecundity
fec_w <- Fecundity(Pars = list(W50    = 2.0,
                               W50_95 = 0.5,
                               MaxFec = 1e6))

# ---- Direct array specification ----

## Supply MeanAtAge directly (Pars left empty).
## A plain numeric vector of length nAge is accepted; treated as a single
## simulation, single year and replicated by Extend() as needed.
ages   <- 0:20
fec_aa <- Fecundity(
  MeanAtAge = logistic_50_95(ages, x50 = 4, x50_95 = 2, asymp = 1e6)
)


## Named Sim x Age x Year array — two change-point years, single simulation.
## Extend() replicates Sim = 1 to all nSim simulations automatically.
maa <- array(
  c(logistic_50_95(ages, x50 = 4,   x50_95 = 2, asymp = 1e6),  # 1990
    logistic_50_95(ages, x50 = 4.5, x50_95 = 2, asymp = 1.2e6)),# 2010
  dim      = c(1, length(ages), 2),
  dimnames = list(Sim = 1, Age = ages, Year = c(1990, 2010))
)
fec_arr <- Fecundity(MeanAtAge = maa)

## Supply MeanAtLength directly — converted to MeanAtAge via the ALK
## during Populate() when a Length object is provided.
lens   <- seq(5, 120, by = 5)
fec_al <- Fecundity(
  MeanAtLength = array(
    logistic_50_95(lens, x50 = 40, x50_95 = 8, asymp = 1e6),
    dim      = c(1, length(lens), 1),
    dimnames = list(Sim = 1, Length = lens, Year = 1990)
  )
)

# ---- Slot accessors ----

fec <- Fecundity(Pars = list(L50 = 40, L50_95 = 8, MaxFec = 1e6))

## Read slots
MeanAtAge(fec)     # NULL until Populate() is called
#> NULL
MeanAtLength(fec)  # NULL unless an at-length model or direct array is used
#> NULL
Units(fec)
#> [1] "eggs"

## Replace slots
Units(fec)         <- "eggs"
Classes(fec)       <- seq(5, 120, by = 5)

# ---- Attaching to a Stock ----

Fecundity(stk) <- Fecundity(Pars = list(L50 = 40, L50_95 = 8, MaxFec = 1e6))
Fecundity(stk)
#> 
#> ── A  `?MSEtool::fecundity-class()` Object ──
#> 
#> `Pars`:
#> → "L50": 40
#> → "L50_95": 8
#> → "MaxFec": 1e+06
#> `Model`: `?MSEtool::FecundityAtLength()`
#> 
#> `Units`: "eggs"
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `Timing`: not specified

# ---- Populate ----

## The final populated object (typically done internally).
## When Fecundity is populated, SProduction differs from SBiomass.
## At-length models require a populated Length object passed to Populate().
pop_fec <- Populate(Fecundity(stk),
                    Ages   = Ages(MaxAge = 20),
                    Length = Length(Pars = list(Linf = 100, K = 0.2, t0 = -0.1))
)
pop_fec
#> 
#> ── A  `?MSEtool::fecundity-class()` Object ──
#> 
#> `Pars`:
#> > "L50": 40
#> > "L50_95": 8
#> > "MaxFec": 1e+06
#> `Model`: `?MSEtool::FecundityAtLength()`
#> 
#> `Units`: "eggs"
#> `MeanAtAge`: "1 Sim x 21 Age x 1 Year array"
#> `MeanAtLength`: "1 Sim x 39 Class x 1 Year array"
#> `MeanAtWeight`: not specified
#> `Classes`: 0, 3.03, 6.05, 9.08, 12.1, 15.13, 18.15, 21.18, 24.21, 27.23, 30.26,
#> 33.28, 36.31, 39.33, 42.36, 45.38, 48.41, 51.44, …, 111.95, and 114.97
#> `Timing`: not specified

MeanAtLength(pop_fec)
#> , , Year = 1950
#> 
#>    Class
#> Sim         0     3.03     6.05     9.08     12.1    15.13    18.15    21.18
#>   1 0.7053354 2.147453 6.538085 19.90552 60.60165 184.4843 561.4671 1710.616
#>    Class
#> Sim    24.21    27.23    30.26  33.28  36.31    39.33    42.36    45.38
#>   1 5189.972 15635.42 46128.78 128339 309521 577130.9 806022.9 926745.4
#>    Class
#> Sim    48.41    51.44    54.46    57.49    60.51    63.54    66.56    69.59
#>   1 974739.9 991560.1 997212.1 999082.6 999698.5 999900.9 999967.5 999989.3
#>    Class
#> Sim    72.62    75.64    78.67    81.69 84.72 87.74 90.77 93.79 96.82 99.85
#>   1 999996.5 999998.8 999999.6 999999.9 1e+06 1e+06 1e+06 1e+06 1e+06 1e+06
#>    Class
#> Sim 102.87 105.9 108.92 111.95 114.97
#>   1  1e+06 1e+06  1e+06  1e+06  1e+06
#> 
MeanAtAge(pop_fec)
#> , , Year = 1950
#> 
#>    Age
#> Sim         0        1      2        3        4        5        6      7
#>   1 0.7053354 742.4093 156241 836154.1 988418.2 999074.1 999879.1 999979
#>    Age
#> Sim        8        9       10       11       12       13       14       15
#>   1 999994.6 999998.2 999999.3 999999.7 999999.8 999999.9 999999.9 999999.9
#>    Age
#> Sim    16    17    18    19    20
#>   1 1e+06 1e+06 1e+06 1e+06 1e+06
#> 
```
