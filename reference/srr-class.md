# The `srr` S4 Class

Defines the stock-recruitment relationship (SRR) and recruitment
variability for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object.
Objects are typically created via
[`SRR()`](https://msetool.openmse.com/reference/SRR.md), which documents
all parameters and validates inputs. An `srr` object is required for all
[stock](https://msetool.openmse.com/reference/stock-class.md) objects.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
instead, which validates inputs and sets sensible defaults.

Recruitment deviations are generated in log-space with standard
deviation `SD` and lag-1 autocorrelation `AC`, truncated at `TruncSD`
standard deviations. `SD` and `AC` are fixed across years.

`RecDevInit`, `RecDevHist`, and `RecDevProj` may be supplied directly to
override the internally generated deviations — for example, to condition
the operating model on observed recruitment indices.

## Slots

- `Pars`:

  `list`. Named list containing the parameters for the chosen SRR model.
  For `BevertonHolt`: `list(h = ...)`. For `Ricker`: `list(hR = ...)`.
  For `HockeyStick`: `list(Shinge = ...)`, optionally with `gamma`
  (smoothing, default 0). For `SurvivalSRR`:
  `list(zfrac = ..., Beta = ...)`. `R0` is never placed in `Pars`; it
  has its own dedicated slot. `BevertonHolt` and `Ricker` also accept
  `list(alpha = ..., beta = ...)` with `R0 = NULL`;
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  converts these to steepness and `R0` and stores the supplied values in
  `Misc$AlphaBeta` (see
  [`SRRSteepness()`](https://msetool.openmse.com/reference/SRRSteepness.md)).
  See
  [`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md)
  and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted input formats.

- `Model`:

  `function` or `character(1)`. SRR model identifier. Defaults to
  `"BevertonHolt"`. See
  [`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md)
  for available models.

- `R0`:

  `array` or `numeric`. Unfished equilibrium recruitment. May be a
  scalar (same across all simulations), a length-2 bounds vector
  (sampled from `Uniform(lower, upper)` once per simulation), a
  length-`nSim` vector, or a `Sim x Year` array for a deliberately
  time-varying R0 (e.g. to model a regime shift in carrying capacity).
  Interpreted in units of `Units` (e.g., `Units = 1000` means R0 is in
  thousands of fish). A constant R0 only sets the absolute scale of
  numbers in [hist](https://msetool.openmse.com/reference/hist-class.md)
  output and does not otherwise affect population dynamics. A
  time-varying R0 does affect dynamics: the spawning production per
  recruit implied by steepness is fixed at its initial-year value (so
  time-varying life-history parameters like `M` don't cause it to
  drift), but `R0` itself is read for the current year, so a change in
  `R0` immediately rescales the stock-recruitment curve from that year
  on.

- `SD`:

  `array` or `numeric`. Log-space standard deviation of recruitment
  deviations. May be a scalar, length-2 bounds vector, or length-`nSim`
  vector. Fixed across years. When `NULL`, it is calculated from the
  supplied recruitment deviations, taken from a shared `SPFrom` source,
  or set to `0.4` with a warning (see
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md)). `SD = 0`
  gives deterministic recruitment.

- `AC`:

  `array` or `numeric`. Lag-1 autocorrelation of log-space recruitment
  deviations. Follows the same length conventions as `SD`. Fixed across
  years. Defaults to `0` (no autocorrelation) when `NULL`.

- `SPFrom`:

  `character(1)`, `numeric(1)`, or a named `numeric` vector. Identifies
  which stock's spawning production drives this stock's recruitment.
  Defaults to self (stock recruits from its own spawning production).
  For multi-stock models, may be:

  - An unnamed stock name (`character(1)`) or 1-based integer index
    (`numeric(1)`): single source, 100% of this stock's spawning
    production is replaced by the named stock's.

  - A **named** `numeric` vector, e.g. `c(Stock1 = 0.6, Stock2 = 0.4)`:
    weighted blend of spawning production from multiple stocks. Names
    may be stock names or numeric-string indices. Weights need not sum
    to `1` (a warning is logged to `Log` if they don't, except for a
    shared spawning population); negative or non-finite weights are not
    allowed. Every referenced source stock must itself be
    self-recruiting, or recruit from the same blend.

  Stocks that recruit from the same blend, where every stock in the
  blend recruits from it, form a shared spawning population: e.g. the
  two sexes of a hermaphroditic species recruiting from female plus male
  spawning production, `c(Female = 1, Male = 1)` for both. They follow
  one stock-recruitment relationship, and their spawning potential ratio
  and recruitment-based reference points are those of the population.

  Recruitment depends on spawning production relative to unfished
  (`SP / SP0`), with both blended by the same weights, so the weights
  set the relative contribution of each source and do not scale
  recruitment; the size of this stock's recruitment is set by its `R0`.
  A weight on a single source (e.g. `c(Stock1 = 0.3)`) has no effect.
  Spawning production exported to this stock is not removed from the
  source stock.

- `ShareSPFrom`:

  `logical(1)`. Applies when `SPFrom` names a single other stock, or the
  stock belongs to a shared spawning population (the source is then the
  population's first stock in the blend). If `TRUE` (default),
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  copies the source stock's `Pars`, `SD`, `AC`, `RecDevInit`,
  `RecDevProj`, and `RecDevHist` into this stock, so its recruitment
  follows the source's stock-recruitment curve and recruitment
  deviations (e.g. males and females of one population). The supplied
  values of this stock's `RecDevHist` are kept; its `NA` years take the
  source's values. `R0` is not copied. The source and this stock must
  use the same SRR `Model` and age classes. Set to `FALSE` for an
  independent stock-recruitment curve and recruitment deviations (e.g. a
  spatially separate sink population). Ignored when `SPFrom` is self, or
  a weighted blend that is not a shared spawning population.

- `TruncSD`:

  `numeric(1)`. Number of standard deviations at which the log-normal
  recruitment deviation distribution is truncated. Default `2`.

- `RecDevInit`:

  `matrix`. Recruitment deviations (`Sim × Age`) used to initialise the
  historical age structure. Covers all age classes except the minimum
  age, whose deviation appears as the first entry of `RecDevHist`.
  Generated automatically during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) from
  `SD` and `AC` if `NULL`.

- `RecDevHist`:

  `matrix`. Recruitment deviations (`Sim × nHistTS`) for historical time
  steps. The first column corresponds to the minimum age class in the
  initial year. Generated automatically if `NULL`.

- `RecDevProj`:

  `matrix`. Recruitment deviations (`Sim × nProjTS`) for projection time
  steps. Generated automatically if `NULL`.

- `SpawnTimeFrac`:

  `numeric(1)`. Fraction of the time step elapsed before spawning
  occurs. Controls how much mortality is applied to the population
  before spawning numbers are counted: numbers at spawning are
  `N × exp(-Z × SpawnTimeFrac)`. `0` = spawning at the start of the step
  (no mortality applied first); `1` = spawning at the end of the step
  (full within-step Z applied first). Default `0`.

- `SpawnLag`:

  `numeric(1)` or `NULL`. Number of timesteps between the spawning
  production evaluation and recruitment (first appearance of the
  youngest age class). When `NULL` (default), the lag is derived
  automatically from `min(Ages@Classes)` and `Seasons` as
  `round(min(Ages@Classes) * Seasons)`. Set explicitly when the spawn
  season differs from what `min(Ages@Classes)` implies — for example, in
  SS3 models where `Spawn_month` and `birthseas` are decoupled.

- `RelRecFun`:

  `function` or `character(1)`. Relative recruitment function giving
  equilibrium recruitment relative to `R0` as a function of
  spawning-per-recruit (SPR). For built-in models, set automatically to
  `paste0(Model, "_RelRec")` (e.g., `"BevertonHolt_RelRec"`) during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md). For
  custom SRR models, must be supplied by the user with signature
  `function(Pars, SPR)`.

- `Units`:

  `numeric(1)`. Scaling factor for recruitment. `Units = 1` (default)
  means `R0` is in absolute numbers of fish. `Units = 1000` means `R0`
  is in thousands of fish. Does not affect internal calculations — used
  only to set the interpretation of numbers in
  [hist](https://msetool.openmse.com/reference/hist-class.md) output.

- `Misc`:

  `list`. Used internally.

## See also

- [`SRR()`](https://msetool.openmse.com/reference/SRR.md) for the
  constructor and accessor functions.

- [`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md)
  for available stock-recruitment models and their required parameters.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

- [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  for the spawning production used as input to the SRR.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted `Pars` input formats.

Other srr: [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
