# Calculate Fishery Dynamics

Internal wrapper around C++ `CalcFisheryDynamics_`

## Usage

``` r
.CalcFisheryDynamics(
  Hist,
  Years = NULL,
  Sims = NULL,
  DoCalcCatch = 1,
  DoCalcSpawnProduction = 1,
  DoCalcRecruitment = 1,
  DoCalcNumberNext = 1,
  DoCalcTransition = 1,
  DoCalcBiomass = 1,
  DoCalcOverallF = 1,
  DoBackCalcEffort = 0,
  IdenticalSim = FALSE,
  debug = 0,
  InPlace = FALSE
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- Years:

  Numeric vector of years to calculate dynamics over. Defaults to
  historical years from `Hist@OM`.

- Sims:

  Integer vector of simulation indices to compute. Defaults to all
  simulations.

- DoCalcCatch:

  Integer flag; `1` (default) calculates catch, `0` skips.

- DoCalcSpawnProduction:

  Integer flag; `1` (default) calculates global spawning biomass and
  spawning production, `0` skips.

- DoCalcRecruitment:

  Integer flag; `1` (default) calculates recruitment and distributes
  recruits over areas, `0` skips.

- DoCalcNumberNext:

  Integer flag; `1` (default) calculates numbers at the beginning of the
  next time step, `0` skips.

- DoCalcTransition:

  Integer flag; `1` (default) applies age-dependent reclassification of
  numbers-at-age between stocks (e.g. `Herm`), `0` skips. Has no effect
  unless `Hist@OM@Herm` is set.

- DoCalcBiomass:

  Integer flag; `1` (default) calculates biomass for the current time
  step, `0` skips.

- DoCalcOverallF:

  Integer flag; `1` (default) calculates overall fishing mortality, `0`
  skips.

- DoBackCalcEffort:

  Integer flag; `1` overwrites `Hist@Effort` with the effort implied by
  the F actually realised, `0` (default) leaves the requested effort.
  Unlike the other flags this defaults to *off*: the effort solvers call
  this function thousands of times while probing, and rewriting effort
  underneath them would corrupt their finite differences whenever the
  `maxF` clamp binds. Enable it only on the calls that advance the
  simulation, via `.BackCalcEffortFlag()`.

- IdenticalSim:

  Logical; if `TRUE`, computes only simulation 1 and broadcasts results
  to all simulations via `.CopyFirstSim`.

- debug:

  Integer flag passed to C++; `1` enables verbose debug output.

- InPlace:

  Logical. `FALSE` (default) returns new copies of every slot the engine
  writes, so `Hist` and any other object sharing its arrays are
  unchanged. `TRUE` writes the output slots (biomass, catch and fishing
  mortality) into `Hist`'s own arrays, and is only safe when no other
  object shares those arrays. The state slots (`Number`, `Effort`,
  `Distribution`, `SProduction`) are always copied.

## Value

The `Hist` object with updated fishery dynamics slots.

## Details

Numbers already in `Hist@Number` are kept, per simulation and stock.
Recruitment is not calculated for a simulation when age 0 in any area at
the recruitment time step is above zero, and survival, ageing and
movement are not calculated when any age 1+ value in any area at the
next time step is above zero. Pre-set numbers must fill the whole time
step: every area for recruits, and every age 1+ and area for numbers.
Zero values in a pre-set time step are kept.
