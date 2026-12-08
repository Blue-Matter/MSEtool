# Maturity Constructor and Accessors

Construct a
[maturity](https://msetool.openmse.com/reference/maturity-class.md)
object defining the maturity schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Maturity` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. A `Maturity` object is required for all
[stock](https://msetool.openmse.com/reference/stock-class.md) objects.

## Usage

``` r
Maturity(
  Pars = list(),
  Model = NULL,
  MeanAtAge = NULL,
  MeanAtLength = NULL,
  MeanAtWeight = NULL,
  Classes = NULL,
  Semelparous = FALSE,
  Misc = list()
)

Semelparous(x)

Semelparous(x) <- value

Maturity(x) <- value
```

## Arguments

- Pars:

  `list`. Named list of maturity parameters. Element names must match
  the arguments of a built-in maturity model (see
  [`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md)).
  When `Pars` is non-empty and `Model` is `NULL`, the model is inferred
  automatically from the parameter names. An object that contains
  `Maturity` objects returns them; see *Pass-Through Access*. See also
  [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full set of accepted input formats. A length-2 value is
  `Uniform(lower, upper)` bounds, except when `nSim = 2`, where it is
  one value per simulation. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Model:

  `character(1)` or `function`. Maturity model identifier. When `NULL`
  (default), the model is inferred from `Pars`. May be set to a
  character string naming a built-in model or to a custom R function.
  See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html). A custom
  function takes the size argument `Ages`, `Length`, or `Weight` (the
  basis it is evaluated on) and one argument for each parameter in
  `Pars`. Arguments with a default value are optional.

- MeanAtAge:

  `array` or `NULL`. Mean maturity-at-age with named dimensions
  `Sim × Age × Year`. Values should range from 0 (immature) to 1 (fully
  mature). Supply directly when bypassing the model-based approach
  (`Pars = list()`). Only the years at which values *change* need to be
  included;
  [`Extend()`](https://msetool.openmse.com/reference/Extend.md) fills
  the remainder. When `Pars` contains a matched model, any values here
  are **overwritten** during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md). A
  numeric vector of length `nAge` is also accepted and converted to a
  `1 × nAge × 1` array automatically. Default `NULL`.

- MeanAtLength:

  `array` or `NULL`. Mean maturity-at-length with named dimensions
  `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-length maturity model is used; may also be supplied directly.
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

  `array` or `NULL`. Mean maturity-at-weight with named dimensions
  `Sim × Class × Year`. Populated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  an at-weight maturity model is used; may also be supplied directly.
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
  object's own `Classes` otherwise; if `Classes` differs from the
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object's, the `AWK` is recalculated on `Classes`. Default `NULL`.

- Classes:

  `numeric` or `NULL`. Age classes, or lower bounds of the length or
  weight bins, corresponding to the `MeanAt*` array in use. For size
  bins, Bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is
  open-ended. Default `NULL`.

- Semelparous:

  `logical(1)` or `array`. Controls post-spawning mortality. `FALSE`
  (default) disables post-spawn mortality. `TRUE` sets post-spawn
  mortality equal to the maturity ogive after
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) —
  see *Semelparity* for full details. A custom `Sim × Age × Year` array
  may also be supplied directly to specify age- and time-varying
  post-spawn mortality that differs from the maturity schedule.

- Misc:

  `list`. Named list of optional user-defined inputs stored on the
  object and passed through to custom model functions. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  object for slot accessors, or an object that contains `Maturity`
  objects for `Maturity<-` (see *Pass-Through Access*).

- value:

  For `Maturity<-`: a
  [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).
  For `Semelparous<-`: a `logical(1)` or a `Sim × Age × Year` array.

## Value

- `Maturity()` returns a
  [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  object. If `Pars` contains `Maturity` objects, returns them (see
  *Pass-Through Access*).

- `Maturity<-` returns `x` with the `Maturity` slot replaced

- `Semelparous()` returns the `Semelparous` slot from `x` (a scalar
  before
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md), a
  `Sim × Age × Year` array after).

- `Semelparous<-` returns `x` with the `Semelparous` slot updated and
  the object re-validated.

## Details

### Specifying Maturity

There are two ways to define the maturity schedule; see [Specifying
Biological and Fleet
Schedules](https://docs.openmse.com/concept-schedules.html) for full
details on input formats and the rules that govern how `Pars`, `Model`,
and `MeanAt*` arrays interact.

**Model-based** (recommended): supply `Pars` with named parameters
matching a built-in model (see
[`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md)).
If `Model = NULL` and the parameter names uniquely match a model, the
model is resolved automatically. The relevant `MeanAt*` array is then
populated by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
the stock is added to an
[`OM()`](https://msetool.openmse.com/reference/OM.md):

    # Logistic length-based ogive — model inferred from Pars names
    mat <- Maturity(Pars = list(L50 = 40, L50_95 = 8))

    # Stochastic L50 across simulations
    mat <- Maturity(Pars = list(L50 = c(35, 45), L50_95 = 8))

    # Time-varying L50 (shifts in 2010; Extend() fills the rest)
    L50_arr <- array(c(40, 45), dim = c(1, 2),
                     dimnames = list(Sim = 1, Year = c(1990, 2010)))
    mat <- Maturity(Pars = list(L50 = L50_arr, L50_95 = 8))

    # Inter-annual random walk on L50 (log-normal, SD = 0.05)
    mat <- Maturity(Pars = list(L50 = c(35, 45), L50SD = 0.05, L50_95 = 8))

**Direct array**: supply any of `MeanAtAge`, `MeanAtLength`, or
`MeanAtWeight` with `Pars = list()`. `MeanAtAge` takes precedence if
more than one is populated:

    ages   <- 0:20
    mat_aa <- Maturity(MeanAtAge = 1 / (1 + exp(-0.5 * (ages - 5))))

    lens   <- seq(5, 120, by = 5)
    mat_al <- Maturity(
      MeanAtLength = array(
        1 / (1 + exp(-log(19) * (lens - 40) / 8)),
        dim      = c(1, length(lens), 1),
        dimnames = list(Sim = 1, Class = lens, Year = 1990)
      )
    )

    # A plain numeric vector is also accepted for `MeanAtLength`/`MeanAtWeight`
    # and converted automatically, using `Classes` for the class labels:
    mat_al2 <- Maturity(
      MeanAtLength = 1 / (1 + exp(-log(19) * (lens - 40) / 8)),
      Classes      = lens
    )

### Semelparity

Post-spawning mortality is controlled by the `Semelparous` slot, which
after [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
is always a `Sim × Age × Year` array. Each cell gives the fraction of
individuals at that age dying immediately after spawning. This mortality
is applied as a multiplier `(1 - Semelparous)` on top of standard
`exp(-Z)` survival — it is an *additional* source of mortality, not a
substitute for natural mortality.

The default (`Semelparous = FALSE`) sets all cells to 0: no post-spawn
mortality, appropriate for iteroparous species.

Setting `Semelparous = TRUE` sets the array equal to `MeanAtAge` after
population:

- Fully mature ages (maturity near 1): post-spawn survival near 0 —
  complete die-off.

- Ages on the maturity ogive (0 \< maturity \< 1): proportional
  post-spawn mortality.

- Immature ages (maturity near 0): post-spawn survival near 1 —
  unaffected.

This assumption — that the post-spawn mortality schedule equals the
maturity ogive — is appropriate for obligate semelparous species such as
Pacific salmon, where all maturing individuals spawn once and die. For
species with partial semelparity, or where post-spawn mortality affects
only older or larger mature fish, supply a custom `Sim × Age × Year`
array directly:

    ages <- 0:20
    # Post-spawn mortality applies only to ages >= 5, ramping from 0 to 0.8
    sem_arr <- array(
      pmin(pmax((ages - 5) / 10, 0), 0.8),
      dim      = c(1, length(ages), 1),
      dimnames = list(Sim = 1, Age = ages, Year = 1990)
    )
    mat <- Maturity(Pars = list(L50 = 40, L50_95 = 8), Semelparous = sem_arr)

Note: after
[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
`Semelparous` is always an array.

### At-Length and At-Weight Models

Models whose class contains `"at-Length"` produce `MeanAtLength`, which
is converted to `MeanAtAge` via the `ALK` — a populated
[`Length()`](https://msetool.openmse.com/reference/Length.md) object
must be passed to
[`Populate()`](https://msetool.openmse.com/reference/Populate.md).
Models whose class contains `"at-Weight"` produce `MeanAtWeight`,
converted via the `AWK` — a populated
[`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
with non-`NULL` `CVatAge` (so the `AWK` exists) must be passed to
[`Populate()`](https://msetool.openmse.com/reference/Populate.md).
At-weight maturity models are rare in practice.

The same conversions apply when `MeanAtLength` or `MeanAtWeight` are
supplied directly by the user.

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    Pars(mat)            <- list(L50 = 40, L50_95 = 8)
    Model(mat)           <- "LogisticLength"
    MeanAtAge(mat)       <- my_array
    MeanAtLength(mat)    <- my_length_array
    MeanAtWeight(mat)    <- my_weight_array
    Semelparous(mat)     <- TRUE
    Classes(mat)         <- seq(0, 80, by = 5)

## Pass-Through Access

When `Pars` is an object that contains `Maturity` objects, `Maturity()`
returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Maturity` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Maturity` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Maturity` slot of the life-history
  information.

`Maturity(x) <- value` replaces the slot of a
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

- [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  for the class definition and slot-level documentation.

- [`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  for available maturity models and required parameter sets.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  companion length schedule, required when using at-length maturity
  models.

- [`Weight()`](https://msetool.openmse.com/reference/Weight.md) for the
  companion weight schedule, required when using at-weight maturity
  models.

openMSE Technical Manual:
[Maturity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-maturity)

Other maturity:
[`maturity-class`](https://msetool.openmse.com/reference/maturity-class.md)

## Examples

``` r
# See MaturityModels() for all available built-in maturity models and the
# parameter names required for each.
MaturityModels()
#> Model: `?MSEtool::MaturityAtAge()`
#> Pars: `A50` and `A50_95`
#> Other argument(s): `Ages`
#> Class: `Maturity-at-Age-Model`
#> 
#> Model: `?MSEtool::MaturityAtLength()`
#> Pars: `L50` and `L50_95`
#> Other argument(s): `Length`
#> Class: `Maturity-at-Length-Model`
#> 
#> Model: `?MSEtool::MaturityAtWeight()`
#> Pars: `W50` and `W50_95`
#> Other argument(s): `Weight`
#> Class: `Maturity-at-Weight-Model`
#> 

# ---- Model-based specification ----

## Constant parameters (scalar) — same value for every simulation and year
mat <- Maturity(Pars = list(L50 = 40, L50_95 = 8))

## Stochastic across simulations — L50 drawn from Uniform(lower, upper)
## once per simulation; L50_95 fixed in all simulations
mat <- Maturity(Pars = list(L50    = c(35, 45),
                            L50_95 = 8))

## Inter-annual random walk on L50 — log-normal with 5% CV
## L50SD is removed from Pars after use
mat <- Maturity(Pars = list(L50    = c(35, 45),
                            L50SD  = 0.05,
                            L50_95 = 8))

## Time-varying parameters with named change-point arrays
## Only the years where values change need to be supplied; Extend() fills
## all intermediate and future years by forward-filling automatically.
nSim <- 48

## L50 shifts in 2010 (two change points: 1990 and 2010)
L50_arr <- array(
  c(rep(40, nSim), rep(45, nSim)),
  dim      = c(nSim, 2),
  dimnames = list(Sim = seq_len(nSim), Year = c(1990, 2010))
)
mat <- Maturity(Pars = list(L50    = L50_arr,
                            L50_95 = 8))

# ---- Direct array specification ----

## Supply MeanAtAge directly (Pars left empty).
## A plain numeric vector of length nAge is accepted; treated as a single
## simulation, single year and replicated by Extend() as needed.
ages   <- 0:20
mat_aa <- Maturity(MeanAtAge = 1 / (1 + exp(-0.5 * (ages - 5))))

## Named Sim x Age x Year array — two change-point years, single simulation
maa <- array(
  c(1 / (1 + exp(-0.5 * (ages - 5))),    # 1990 ogive
    1 / (1 + exp(-0.5 * (ages - 7)))),   # 2010 ogive (L50 shifted later)
  dim      = c(1, length(ages), 2),
  dimnames = list(Sim = 1, Age = ages, Year = c(1990, 2010))
)
mat_arr <- Maturity(MeanAtAge = maa)

## Supply MeanAtLength directly — converted to MeanAtAge via the ALK
## during Populate() when a Length object is provided.
lens   <- seq(5, 120, by = 5)
mat_al <- Maturity(
  MeanAtLength = array(
    1 / (1 + exp(-log(19) * (lens - 40) / 8)),
    dim      = c(1, length(lens), 1),
    dimnames = list(Sim = 1, Length = lens, Year = 1990)
  )
)

# ---- Semelparity ----

## Semelparous = TRUE: post-spawn mortality equals the maturity ogive.
## Fully mature fish die with probability 1; fish on the ogive die
## proportionally; immature fish are unaffected.
## Appropriate for obligate semelparous species (e.g. Pacific salmon).
mat_sem <- Maturity(Pars = list(L50 = 40, L50_95 = 8), Semelparous = TRUE)

## Custom post-spawn mortality array — partial semelparity by age.
## Here mortality ramps from 0 at age 5 to 0.8 at age 15, then is
## constant. This differs from the maturity ogive and must be supplied
## as a named array.
sem_arr <- array(
  pmin(pmax((ages - 5) / 10, 0), 0.8),
  dim      = c(1, length(ages), 1),
  dimnames = list(Sim = 1, Age = ages, Year = 1990)
)
mat_psem <- Maturity(Pars = list(L50 = 40, L50_95 = 8), Semelparous = sem_arr)

## After Populate(), Semelparous is always an array — do not test == TRUE.
## Use any(Semelparous(mat) > 0) to check whether post-spawn mortality
## is active on a populated object.

# ---- Slot accessors ----

mat <- Maturity(Pars = list(L50 = 40, L50_95 = 8))

## Read slots
MeanAtAge(mat)      # NULL until Populate() is called
#> NULL
MeanAtLength(mat)   # NULL unless an at-length model or direct array is used
#> NULL
Semelparous(mat)    # scalar FALSE before Populate(); array after
#> [1] FALSE

## Replace slots
Semelparous(mat) <- TRUE
Classes(mat)     <- seq(0, 80, by = 5)

# ---- Attaching to a Stock ----

stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 20))
Maturity(stk) <- Maturity(Pars = list(L50 = 40, L50_95 = 8))
Maturity(stk)
#> ── A  `?MSEtool::maturity-class()` Object ──
#> 
#> `Pars`:
#> → "L50": 40
#> → "L50_95": 8
#> `Model`: `?MSEtool::MaturityAtLength()`
#> 
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `Semelparous`: FALSE

# ---- Populate ----

## The final populated object (typically done internally).
## At-length models require a Length object passed to Populate().
pop_mat <- Populate(Maturity(stk),
                    Ages   = Ages(MaxAge = 20),
                    Length = Length(Pars = list(Linf = 100, K = 0.2, t0 = -0.1))
)
pop_mat
#> 
#> ── A  `?MSEtool::maturity-class()` Object ──
#> 
#> `Pars`:
#> > "L50": 40
#> > "L50_95": 8
#> `Model`: `?MSEtool::MaturityAtLength()`
#> 
#> `MeanAtAge`: "1 Sim x 21 Age x 1 Year array"
#> `MeanAtLength`: "1 Sim x 39 Class x 1 Year array"
#> `MeanAtWeight`: not specified
#> `Classes`: 0, 3.03, 6.05, 9.08, 12.1, 15.13, 18.15, 21.18, 24.21, 27.23, 30.26,
#> 33.28, 36.31, 39.33, 42.36, 45.38, 48.41, 51.44, …, 111.95, and 114.97
#> `Semelparous`: "1 Sim x 21 Age x 1 Year array"
```
