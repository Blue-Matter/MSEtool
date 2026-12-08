# NaturalMortality Constructor and Accessors

Construct a
[naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
object defining the natural mortality schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `NaturalMortality` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. A `NaturalMortality` object is required for all
[stock](https://msetool.openmse.com/reference/stock-class.md) objects.

## Usage

``` r
NaturalMortality(
  Pars = list(),
  Model = NULL,
  Units = "year",
  MeanAtAge = NULL,
  MeanAtLength = NULL,
  MeanAtWeight = NULL,
  Random = NULL,
  Classes = NULL,
  Misc = list()
)

NaturalMortality(x) <- value
```

## Arguments

- Pars:

  `list`. Named list of natural mortality parameters. Element names must
  match the arguments of a built-in mortality model (see
  [`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)).
  When `Pars` is non-empty and `Model` is `NULL`, the model is inferred
  automatically from the parameter names. An object that contains
  `NaturalMortality` objects returns them; see *Pass-Through Access*.
  See also [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full set of accepted input formats. A length-2 value is
  `Uniform(lower, upper)` bounds, except when `nSim = 2`, where it is
  one value per simulation. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Model:

  `character(1)` or `function`. Natural mortality model identifier. When
  `NULL` (default), the model is inferred from `Pars`. May be set to a
  character string naming a built-in model or to a custom R function —
  see [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html). A custom
  function takes the size argument `Ages` or `Length` (the basis it is
  evaluated on) and one argument for each parameter in `Pars`. Arguments
  with a default value are optional.

- Units:

  `character(1)`. Time unit in which mortality rates are expressed. Must
  be one of the strings returned by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  (e.g., `"year"` for instantaneous annual mortality). For seasonal
  models, set `Units` to match the season length so that within-step
  rates are scaled correctly during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md).
  Default `"year"`.

- MeanAtAge:

  `array` or `NULL`. Mean instantaneous natural mortality at age with
  named dimensions `Sim × Age × Year`. Supply directly when bypassing
  the model-based approach (`Pars = list()`). Only the years at which
  values *change* need to be included;
  [`Extend()`](https://msetool.openmse.com/reference/Extend.md) fills
  the remainder. When `Pars` contains a matched model, any values here
  are **overwritten** during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md). A
  numeric vector of length `nAge` is also accepted and converted to a
  `1 × nAge × 1` array automatically. Default `NULL`.

- MeanAtLength:

  `array` or `NULL`. Mean natural mortality at length with named
  dimensions `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-length mortality model is used; may also be supplied directly.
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

  `array` or `NULL`. Mean natural mortality at weight with named
  dimensions `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-weight mortality model is used; may also be supplied directly.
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

- Random:

  `array` or `NULL`. Not used. Default `NULL`.

- Classes:

  `numeric` or `NULL`. Age classes, or lower bounds of the length bins,
  corresponding to the `MeanAt*` array in use. For length bins, Bin `k`
  spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.
  Default `NULL`.

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  object for slot accessors, or an object that contains
  `NaturalMortality` objects for `NaturalMortality<-` (see *Pass-Through
  Access*).

- value:

  For `NaturalMortality<-`: a
  [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).

## Value

- `NaturalMortality()` returns a
  [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  object. If `Pars` contains `NaturalMortality` objects, returns them
  (see *Pass-Through Access*).

- `NaturalMortality<-` returns `x` with the `NaturalMortality` slot
  replaced and the object re-validated.

## Details

### Specifying Natural Mortality

There are two ways to define the mortality schedule; see [Specifying
Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for full
details on input formats and the rules that govern how `Pars`, `Model`,
and `MeanAt*` arrays interact.

**Model-based** (recommended): supply `Pars` with named parameters
matching a built-in model (see
[`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)).
If `Model = NULL` and the parameter names uniquely match a model, the
model is resolved automatically. `MeanAtAge` is then populated by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
the stock is added to an
[`OM()`](https://msetool.openmse.com/reference/OM.md):

    # Constant M — model inferred from Pars names
    nm <- NaturalMortality(Pars = list(M = 0.2))

    # Stochastic M across simulations
    nm <- NaturalMortality(Pars = list(M = c(0.1, 0.3)))

    # Time-varying M (increases in 2010; Extend() fills the rest)
    M_arr <- array(c(0.2, 0.3), dim = c(1, 2),
                   dimnames = list(Sim = 1, Year = c(1990, 2010)))
    nm <- NaturalMortality(Pars = list(M = M_arr))

    # Inter-annual random walk on M (log-normal, SD = 0.1)
    nm <- NaturalMortality(Pars = list(M = c(0.1, 0.3), MSD = 0.1))

**Direct array**: supply `MeanAtAge` (or `MeanAtLength`) with
`Pars = list()`. Values are preserved during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md):

    ages  <- 0:20
    # Age-varying M declining from 0.5 at age 0 to 0.1 at the plus group
    nm_aa <- NaturalMortality(
      MeanAtAge = array(
        seq(0.5, 0.1, length.out = length(ages)),
        dim      = c(1, length(ages), 1),
        dimnames = list(Sim = 1, Age = ages, Year = 1990)
      )
    )

### Units and Seasonal Models

Rates in `MeanAtAge` are instantaneous mortality values (*M*) expressed
over the period defined by `Units`. The default `Units = "year"` means
annual *M*. For seasonal models, set `Ages@Units` to the season length
(e.g., `"quarter"` for quarterly steps) and make sure the rate
parameters (e.g., M and K) are in the same temporal units.

### At-Length Models

Models whose class contains `"at-Length"` produce `MeanAtLength`, which
is converted to `MeanAtAge` via the `ALK` — a populated
[`Length()`](https://msetool.openmse.com/reference/Length.md) object
must be passed to
[`Populate()`](https://msetool.openmse.com/reference/Populate.md). The
same conversion applies when `MeanAtLength` is supplied directly by the
user.

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    Pars(nm)          <- list(M = 0.2)
    Model(nm)         <- "Constant"
    Units(nm)         <- "year"
    MeanAtAge(nm)     <- my_array
    MeanAtLength(nm)  <- my_length_array
    Classes(nm)       <- 0:20

## Pass-Through Access

When `Pars` is an object that contains `NaturalMortality` objects,
`NaturalMortality()` returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `NaturalMortality` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `NaturalMortality` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `NaturalMortality` slot of the
  life-history information.

`NaturalMortality(x) <- value` replaces the slot of a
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

- [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  for the class definition and slot-level documentation.

- [`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  for available models and required parameter sets.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  companion length schedule, required when using at-length mortality
  models.

openMSE Technical Manual: [Natural
Mortality](https://docs.openmse.com/tech-life-history.html#sec-tech-m)

Other naturalmortality:
[`naturalmortality-class`](https://msetool.openmse.com/reference/naturalmortality-class.md)

## Examples

``` r
# See NaturalMortalityModels() for all available built-in natural mortality
# models and the parameter names required for each.
NaturalMortalityModels()
#> Model: `?MSEtool::LorenzenMortalityLength()`
#> Pars: `Mref`, `Lref`, and `c`
#> Other argument(s): `Length`
#> Class: `NaturalMortality-at-Length-Model`
#> 
#> Model: `?MSEtool::LorenzenMortalityWeight()`
#> Pars: `Mref`, `Wref`, and `c`
#> Other argument(s): `Weight`
#> Class: `NaturalMortality-at-Weight-Model`
#> 
#> Model: `?MSEtool::MortalityAtAge()`
#> Pars: `M`
#> Other argument(s): `Ages`
#> Class: `NaturalMortality-at-Age-Model`
#> 

# ---- Model-based specification ----

## Constant M (scalar) — same value for every simulation and year
nm <- NaturalMortality(Pars = list(M = 0.2))

## Stochastic across simulations — M drawn from Uniform(lower, upper)
## once per simulation
nm <- NaturalMortality(Pars = list(M = c(0.1, 0.3)))

## Inter-annual random walk on M — log-normal with 10% CV
## MSD is removed from Pars after use
nm <- NaturalMortality(Pars = list(M   = c(0.1, 0.3),
                                   Msd = 0.1))

## Time-varying M with named change-point arrays
## Only the years where values change need to be supplied; Extend() fills
## all intermediate and future years by forward-filling automatically.
nSim <- 48

## M increases in 2010 (two change points: 1990 and 2010)
M_arr <- array(
  c(rep(0.2, nSim), rep(0.3, nSim)),
  dim      = c(nSim, 2),
  dimnames = list(Sim = seq_len(nSim), Year = c(1990, 2010))
)
nm <- NaturalMortality(Pars = list(M = M_arr))

# ---- Direct array specification ----

## Supply MeanAtAge directly (Pars left empty).
## A plain numeric vector of length nAge is accepted; treated as a single
## simulation, single year and replicated by Extend() as needed.
ages  <- 0:20
nm_aa <- NaturalMortality(
  MeanAtAge = seq(0.5, 0.1, length.out = length(ages))
)

## Named Sim x Age x Year array — age-varying M that shifts in 2010.
## Extend() replicates Sim = 1 to all nSim simulations automatically.
maa <- array(
  c(seq(0.5, 0.1, length.out = length(ages)),   # 1990 schedule
    seq(0.6, 0.15, length.out = length(ages))),  # 2010 schedule (M higher)
  dim      = c(1, length(ages), 2),
  dimnames = list(Sim = 1, Age = ages, Year = c(1990, 2010))
)
nm_arr <- NaturalMortality(MeanAtAge = maa)

## Supply MeanAtLength directly — converted to MeanAtAge via the ALK
## during Populate() when a Length object is provided.
lens  <- seq(5, 120, by = 5)
nm_al <- NaturalMortality(
  MeanAtLength = array(
    0.4 * exp(-0.02 * lens),          # M declining with length
    dim      = c(1, length(lens), 1),
    dimnames = list(Sim = 1, Length = lens, Year = 1990)
  )
)

# ---- Slot accessors ----

nm <- NaturalMortality(Pars = list(M = 0.2))

## Read slots
MeanAtAge(nm)     # NULL until Populate() is called
#> NULL
Units(nm)
#> [1] "year"

## Replace slots
Units(nm)  <- "quarter"
Classes(nm) <- 0:20

# ---- Attaching to a Stock ----

stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 20))
NaturalMortality(stk) <- NaturalMortality(Pars = list(M = 0.2))
NaturalMortality(stk)
#> ── A  `?MSEtool::naturalmortality-class()` Object ──
#> 
#> `Pars`:
#> → "M": 0.2
#> `Model`: `?MSEtool::MortalityAtAge()`
#> 
#> `Units`: "year"
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Random`: not specified
#> `Classes`: not specified

# ---- Populate ----

## The final populated object (typically done internally).
## At-length models require a populated Length object passed to Populate().
pop_nm <- Populate(NaturalMortality(stk), Ages = Ages(MaxAge = 20))
pop_nm
#> 
#> ── A  `?MSEtool::naturalmortality-class()` Object ──
#> 
#> `Pars`:
#> > "M": 0.2
#> `Model`: `?MSEtool::MortalityAtAge()`
#> 
#> `Units`: "year"
#> `MeanAtAge`: "1 Sim x 21 Age x 1 Year array"
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Random`: not specified
#> `Classes`: not specified

MeanAtAge(pop_nm)
#> , , Year = 1950
#> 
#>    Age
#> Sim   0   1   2   3   4   5   6   7   8   9  10  11  12  13  14  15  16  17  18
#>   1 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2 0.2
#>    Age
#> Sim  19  20
#>   1 0.2 0.2
#> 
```
