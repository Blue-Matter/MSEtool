# Import Age-Structured Assessment Output into an Operating Model

`ImportAssess()` builds an operating model
([`OM()`](https://msetool.openmse.com/reference/OM.md)) from the
estimated numbers-at-age, fishing mortality-at-age, and biology of an
age-structured stock assessment. The framework importers
([`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md),
[`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md),
[`ImportJJM()`](https://msetool.openmse.com/reference/ImportJJM.md),
[`ImportFRASAM()`](https://msetool.openmse.com/reference/ImportFRASAM.md),
[`ImportWHAM()`](https://msetool.openmse.com/reference/ImportWHAM.md))
read their output and call `ImportAssess()`. It can also be called
directly, for frameworks that do not have their own importer: with the
estimates of an annual, single-stock assessment as matrices (`NAA`,
`FAA`, ...), or with `x`, a named list of arrays (see *Assessment
structure*) that can also describe several stocks, seasonal time steps,
several areas, length-based selectivity and retention, and
simulation-specific values.

## Usage

``` r
ImportAssess(
  x = NULL,
  NAA = NULL,
  FAA = NULL,
  MAA = NULL,
  WAA = NULL,
  MatAA = NULL,
  FecAA = NULL,
  WAAFleet = NULL,
  CAA = NULL,
  SRR = list(),
  SpawnTimeFrac = 0,
  PlusGroup = TRUE,
  WeightUnits = "kg",
  NumberUnits = 1,
  RecDevYears = NULL,
  SBiomass = NULL,
  Recruits = NULL,
  Data = NULL,
  StockName = "Stock",
  FleetNames = NULL,
  Framework = "Assessment",
  Name = NULL,
  CommonName = NULL,
  Species = NULL,
  Source = NULL,
  ProcError = c("none", "N", "M", "MF"),
  nSim = 48,
  pYear = 30,
  Interval = 1,
  MPStartYear = NULL,
  InterimAdvice = NULL,
  KeepAssessment = TRUE,
  Seed = 101,
  populate = TRUE,
  silent = FALSE
)
```

## Arguments

- x:

  Optional. A named list with the assessment output (see *Assessment
  structure*), as prepared by a framework importer or by the user. If
  not provided, the assessment is specified with `NAA`, `FAA`, and the
  other matrix arguments.

- NAA:

  Numeric matrix `[Age, Year]` of numbers-at-age at the beginning of the
  year. `dimnames` must be the ages and years.

- FAA:

  Numeric array `[Age, Year, Fleet]` (or matrix `[Age, Year]` for one
  fleet) of fishing mortality-at-age.

- MAA:

  Numeric matrix `[Age, Year]` (or vector by age) of natural
  mortality-at-age.

- WAA:

  Numeric matrix `[Age, Year]` (or vector by age) of stock
  weight-at-age.

- MatAA:

  Numeric matrix `[Age, Year]` (or vector by age) of maturity-at-age.

- FecAA:

  Optional numeric matrix `[Age, Year]` (or vector by age) of
  fecundity-at-age (spawning output per individual). Default
  `WAA * MatAA`.

- WAAFleet:

  Optional numeric array `[Age, Year, Fleet]` (or matrix for one fleet)
  of fleet (catch) weight-at-age. Default `WAA`.

- CAA:

  Optional numeric array `[Age, Year, Fleet]` (or matrix) of the
  assessment's predicted catch-at-age in numbers. Required for
  `ProcError = "MF"`, and used by
  [`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md).

- SRR:

  A named list specifying the stock-recruitment relationship. See
  *Stock-recruitment relationship*.

- SpawnTimeFrac:

  Numeric. Fraction of the year elapsed at spawning. Default `0`.

- PlusGroup:

  Logical. Is the last age class a plus group? Default `TRUE`.

- WeightUnits:

  Character. Units of `WAA`, `FecAA`, and `WAAFleet` (`Weight@Units`).
  Default `"kg"`.

- NumberUnits:

  Numeric. Scale of `NAA` and `CAA` (`SRR@Units`), e.g., `1e6` for
  millions of fish. Used only for labels: biomass is reported in
  `WeightUnits` multiplied by `NumberUnits` (e.g., kg x 1e6 = kt).
  Default `1`.

- RecDevYears:

  Optional numeric vector of years used to calculate the recruitment
  deviation `SD` and `AC` when these are not provided in `SRR`. Default
  all historical years after the first.

- SBiomass, Recruits:

  Optional numeric vectors by year of the spawning output and
  recruitment reported by the assessment, used by
  [`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md).
  Default calculated from `NAA`.

- Data:

  Optional named list of observed data to add to `OM@Data`. Elements:

  - `Landings`: matrix `[Year, Fleet]` of landings in biomass.

  - `Survey`: list with elements `Value` and `CV` (matrices
    `[Year, Index]`), and `Obs`, a named list of
    [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
    objects (one per index, e.g., setting the index `Selectivity`,
    `Units`, and `Beta`).

- StockName:

  Character. Name of the stock.

- FleetNames:

  Optional character vector of fleet names. Defaults to the `Fleet`
  dimnames of `FAA`, or `Fleet1`, `Fleet2`, ...

- Framework:

  Character. Name of the assessment framework, used in messages and by
  [`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md).

- Name:

  Character. Name of the OM.

- CommonName, Species:

  Optional character metadata, one value per stock.

- Source:

  Optional character string describing the source of the OM.

- ProcError:

  Character. How process error in the assessment numbers-at-age is
  handled. One of `"none"` (default), `"N"`, `"M"`, or `"MF"`. See
  *Process error*.

- nSim:

  Integer. Number of simulations. Default `48`. Ignored if the
  assessment arrays have simulation-specific values.

- pYear:

  Integer. Number of projection years. Default `30`.

- Interval:

  Integer. Number of years between management actions. Default `1`.

- MPStartYear:

  Numeric or `NULL`. First calendar year in which MPs are applied; see
  [`OM()`](https://msetool.openmse.com/reference/OM.md). Default `NULL`.

- InterimAdvice:

  A `data.frame` or `NULL`. See
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md).

- KeepAssessment:

  Logical. Store the assessment in `OM@Misc$Assessment` for
  [`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)?
  Default `TRUE`.

- Seed:

  Integer. Random number seed for the OM (`OM@Seed`). Default `101`.

- populate:

  Logical. If `TRUE` (default), calls
  [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md).

- silent:

  Logical. If `TRUE`, suppresses console messages.

## Value

An [om](https://msetool.openmse.com/reference/om-class.md) object.

## Details

The OM is constructed so that the historical dynamics reproduce the
assessment:

- **Fleets:** each fleet's apical fishing mortality is the fleet
  `Effort` (with `Catchability@Efficiency = 1`) and its fishing
  mortality-at-age relative to the apical F is the fleet `Selectivity`.
  Years with zero F use the selectivity of the closest year with F \> 0.
  If the fleet `Efficiency` is supplied, `Effort` is the apical F
  divided by `Efficiency`. With more than one stock, each fleet's
  `Effort` is common to the stocks (the geometric mean over the stocks
  with effort) and `Efficiency` varies by stock and year, so each
  stock's apical F is reproduced.

- **Initial numbers-at-age:** the first-year numbers-at-age relative to
  the unfished equilibrium numbers-at-age are stored in
  `SRR@RecDevInit`.

- **Recruitment:** historical recruitment deviations (`SRR@RecDevHist`)
  are the ratio of the assessment recruitment to the recruitment
  predicted by the stock-recruitment relationship from the spawning
  output `RecAge` years earlier (`RecAge` is the first age class). In
  the first `RecAge` years (and the first year when `RecAge = 0`) the
  deviations are relative to `R0`, matching how
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  initializes recruitment.

- **Spawning output:** `sum(N * exp(-Z * SpawnTimeFrac) * FecAA)`.

Supplied recruitment deviations and initial numbers-at-age (`SRR`
elements `RecDevHist`, `RecDevInit`, `InitialAtAge`) are used as given.
They are calculated from the numbers-at-age only for assessments with
numbers-at-age in the OM age classes.

### Assessment structure

`x` is a named list. Arrays have named dimensions `Sim`, `Age` (or
`Class` for length classes), `Year`, and, for fleet arrays, `Fleet` as
the last dimension. `Year` is the historical time step (decimal years
for seasonal models). A dimension of length 1 applies to all values of
that dimension. An array with `Sim` longer than 1 gives one value per
simulation and sets the number of simulations. Elements by stock are
lists named by stock. Elements that describe a stock component may
instead be the component object (e.g.,
[`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`SRR()`](https://msetool.openmse.com/reference/SRR.md),
[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)), which
is used as is.

- `Years`, `Stocks`, `Fleets`: historical time steps, stock names, fleet
  names. `Seasons`: time steps per year (default `1`). `Areas`: area
  names (default `'1'`).

- `Name`, `Framework`, `Source`: metadata.

- `Units`: list with `Weight` (default `'kg'`), `Fecundity` (default the
  weight units), `Number` (scale of the numbers, default `1`), `Length`
  (default `'cm'`).

- `Ages`: by stock, an
  [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object.
  Default from the `Number` ages.

- `Number`: by stock, numbers-at-age `[Sim, Age, Year]`, optionally with
  an `Area` dimension (summed over areas).

- `NaturalMortality`, `Weight`, `Maturity`, `Fecundity`: by stock,
  `[Sim, Age, Year]`. Default fecundity: weight x maturity.

- `Length`: by stock, a list with `MeanAtAge` and `CVatAge`
  `[Sim, Age, Year]`, `Classes` (lower bounds of the length classes),
  and optional `ALK` (age-length key `[Sim, Age, Class, Year]`).

- `WeightAtLength`: by stock, `[Sim, Class, Year]`, or a list with
  `Alpha` and `Beta` of the length-weight relationship.

- `SRR`: by stock, a list with `Model`, `Pars` (see *Stock-recruitment
  relationship*; the parameters of other models, e.g. `hR` for
  `"Ricker"`, are passed to
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md) with `R0`),
  `R0` (scalar or `[Sim, Year]`), `SD`, `AC`, `RecDevYears`,
  `SpawnTimeFrac`, `SpawnLag`, `SPFrom`, `ShareSPFrom`, `RecDevHist`
  `[Sim, Year]` (`NA` years are generated by the OM), and `RecDevInit`
  and `InitialAtAge` `[Sim, Age]` (ages after the first).

- `Fleet`: by stock, a list of fleet arrays, or of lists by fleet (of
  arrays, or of objects for `Selectivity`, `Retention`, and
  `DiscardMortality`):

  - `F` `[Sim, Age, Year, Fleet]`, the F on selected fish, or `ApicalF`
    `[Sim, Year, Fleet]` and `Selectivity` `[Sim, Age, Year, Fleet]`;

  - `Efficiency` `[Sim, Fleet]`;

  - `SelectivityAtLength`, `RetentionAtLength`,
    `DiscardMortalityAtLength` `[Sim, Class, Year, Fleet]`. Retention
    and discard mortality at length are converted to ages with the
    selectivity-weighted age-length key, unless the at-age values are
    also given;

  - `Retention`, `DiscardMortality` `[Sim, Age, Year, Fleet]`;

  - `WeightRetained`, `WeightSelected`: fleet weight-at-age. Default the
    selectivity-weighted weight-at-length when the stock has an
    age-length key.

- `Herm`: a list with one element per sex change: a list with `From` and
  `To` (stock names) and `Frac` `[Sim, Age]`, or a
  [`Herm()`](https://msetool.openmse.com/reference/Herm.md) object.

- `Spatial`: by stock, a list of
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)
  arguments (e.g., `UnfishedDist`, `ProbStaying`, `Movement`). Required
  with more than one area.

- `ProcessError`: by stock, a list of
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  arguments (e.g., `SD`, `AC`, `TruncSD`) or a
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  object, for the process error in the numbers-at-age. With
  `ProcError = "N"`, `NDevHist` is calculated from the assessment.

- `Reported`: by stock, the assessment's own time series, used by
  [`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md):
  `SBiomass`, `SProduction`, `Recruits`, `Biomass` `[Sim, Year]`;
  `CatchAtAge` `[Sim, Age, Year, Fleet]`; `Landings`, `Discards`
  `[Sim, Year, Fleet]`; `FApical` `[Sim, Year]`.

- `Data`: see the `Data` argument.

### Process error

State-space assessments (e.g., frasam, WHAM) estimate process error in
the survival of all age classes, so numbers-at-age cannot be reproduced
from F and M alone. `ProcError` controls how this is handled:

- `"none"`: F and M are used as estimated, and the OM numbers-at-age
  diverge from the assessment.

- `"N"`: F and M are used as estimated, and the ratio of the assessment
  numbers-at-age to those predicted from the previous time step with
  `Z = F + M` is applied as process error in the OM numbers-at-age
  ([`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md),
  `NDevHist`). Numbers-at-age, catch-at-age and F are all reproduced.
  Projection deviations are generated by age with the standard deviation
  and autocorrelation in `ProcessError` (see *Assessment structure*) or,
  if not given, calculated from the historical deviations. Set `SD` of
  the stock's
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  object to `0` for no process error in the projections.

- `"M"`: the total mortality implied by the assessment numbers-at-age,
  `Z = log(N[a, y] / N[a + 1, y + 1])`, is reproduced by adjusting M
  (`M = Z - F`). For a plus group, the same deviation is applied to the
  last two age classes. F is unchanged, so catches differ from the
  assessment.

- `"MF"`: as `"M"`, but F is also re-calculated so that the Baranov
  catch matches the assessment catch-at-age `CAA`
  (`F = C Z / (N (1 - exp(-Z)))`, `M = Z - F`). Both numbers-at-age and
  catch-at-age are reproduced. Requires `CAA`.

Where the adjusted M would be negative (the assessment numbers-at-age in
the following year are larger than can be produced from the catch with M
\>= 0), M is set to 0 and F is reduced to the total mortality, so the
catch is under-estimated in those age-year combinations. Where the
assessment numbers-at-age increase from one age and year to the next
(total mortality \<= 0), M is set to 0 and F is the assessment F. The OM
numbers-at-age of that cohort are then lower than the assessment, and M
in the following years is calculated from the OM numbers-at-age, so the
cohort returns to the assessment numbers-at-age when its assessment
mortality allows.

`"M"` and `"MF"` require one stock, no retention or discard mortality,
and no simulation-specific values. The adjusted M applies to the
historical years only; the final historical year (which has no following
year) uses the M from `MAA`, and this is carried forward into the
projection years.

### Stock-recruitment relationship

`SRR` is a list with element `Model` (`"BevertonHolt"`, `"Ricker"`, or
`"HockeyStick"`; default `"BevertonHolt"`).

For `"HockeyStick"`, `R0` is the plateau recruitment, `Shinge` is the
spawning output at the hinge, and the optional `gamma` (default `0`) is
the smoothing parameter of the Mesnil and Rochet (2010) relationship,
both in absolute spawning output units (converted to the fractions of
unfished spawning output used by
[`HockeyStick()`](https://msetool.openmse.com/reference/SRRModels.md)).

For `"BevertonHolt"` and `"Ricker"`, provide either:

- `alpha` and `beta`: parameters of the assessment stock-recruitment
  relationship in the units of `NAA` and the spawning output
  (`NAA * FecAA`), e.g., `R = alpha * S / (1 + beta * S)`. They are
  passed to [`SRR()`](https://msetool.openmse.com/reference/SRR.md), so
  the OM stock-recruitment relationship is the assessment relationship
  in every year (see
  [`SRRSteepness()`](https://msetool.openmse.com/reference/SRRSteepness.md));

- `h`, `R0`, and `phi0` (the assessment unfished spawning output per
  recruit): converted to `alpha` and `beta` as above; or

- `h` and `R0`: passed to
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md) as steepness
  and unfished recruitment, with unfished spawning output per recruit
  calculated from the first-year OM biology.

`SD` and `AC` (recruitment deviation standard deviation and
autocorrelation in log space) may also be included; if not, they are
calculated from the log historical recruitment deviations in
`RecDevYears`.

### Assessment stored in the OM

With `KeepAssessment = TRUE`, the assessment estimates used to build the
OM (after any process error adjustment), the assessment's reported time
series, and metadata (framework, source, units, `ProcError`) are stored
in `OM@Misc$Assessment`.
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)
uses them to check that the OM reproduces the assessment. They are not
kept in the `mse` object returned by
[`Project()`](https://msetool.openmse.com/reference/Project.md).

## See also

[`Import()`](https://msetool.openmse.com/reference/Import.md),
[`ImportJJM()`](https://msetool.openmse.com/reference/ImportJJM.md),
[`ImportFRASAM()`](https://msetool.openmse.com/reference/ImportFRASAM.md),
[`ImportWHAM()`](https://msetool.openmse.com/reference/ImportWHAM.md),
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)

openMSE Technical Manual: [Importing Other
Frameworks](https://docs.openmse.com/om-import.html#sec-om-import-other),
[Process
Error](https://docs.openmse.com/om-import.html#sec-om-import-procerror)
