# MSEtool (development version)

The current version of the `MSEtool` package is available for download from [CRAN](https://CRAN.R-project.org/package=MSEtool).

## New additions

- New example `data` objects: `DataRichExData`, `TwoFleetExData`, and
  `DataLimitedExData`.
- `PM_Biomass()` calculates the mean projected biomass or spawning biomass, or
  the probability that it is above a given value (#253).
- `Beta` in `IndicesObs()` can be zero or negative, for an index that is
  unrelated to the population or moves in the opposite direction.
- `Import()` accepts an assessment as a named list of arrays, as described in
  `ImportAssess()`.
- The `Data` argument of `ImportAssess()` accepts a `data` object, or a list of
  them by stock.

## Fixes

- The `Import*()` functions stop with an error that names the importer and the
  assessment when they cannot build the OM. `ImportBAM()` lists every feature of
  the BAM output it does not support (e.g., Atlantic Menhaden).
- `ImportAssess()` stops with an error for assessments with more than one area.
- `ImportAssess()` stops with an error if `Data` has unknown elements, stocks,
  fleets or indices, or years outside the historical period.
- Data with no historical years are an error when an OM is populated.
- `CompareImport()` compares the overall F for OMs with more than one area.
- `PM_*` functions stop with an error if `Stocks` includes an unknown stock, or
  if the catches of stocks with different units would be summed.
- Observation and implementation error settings changed after an OM is imported
  or populated (e.g., the `CV` of an index) are used.
- Catch and effort `Bias` is not redrawn when a populated OM is simulated.
- Stock targeting weights are preserved when a multi-stock OM is modified,
  subset, or combined.
- `CombineFleets()` works for multi-stock OMs.
- `CombineFleets()` and `CollapseSeasons()` preserve dead discards.
- `refFMSY` MPs fish at `FMSY` after `CalcMSY()` and for any `RefYears`.
- `Data()` and `Simulate()` check that a `data` object holds one simulation.
- A stock can be replaced in a populated OM with different years.
- `PlotStock()` and `PlotDepletion()` work for stocks with no depletion.
- `CheckCatch()` accepts `om` and `hist` objects.
- `AddFleet()` works for OMs with several stocks or surveys, and data are
  generated for the new OM.
- `AddFleet()`, `Rename()` and `CombineFleets()` work when a survey has the name
  of the new fleet.
- `CombineOMs()` works for OMs with no data, stock complexes, seasons, or
  different historical years, and keeps `Imp` and the allocation settings.
- Stocks keep their generated values in `CombineOMs()` and `Reorder()`, and
  `Reorder()` keeps stock complexes matched to their stocks.
- `Reorder()` keeps the units and timing of data matched to their fleets.
- `OM@Data` can be given for only some stock complexes.
- The length key is recalculated when `Length` parameters of a populated OM are
  changed.
- `ImportBAM()` imports models with fleet names that do not match: unmatched
  discards are kept as a separate fleet, with a warning and a suggested fix.
- `ImportBAM()` warns if the fishing mortality of the fleets does not sum to the
  BAM total mortality.
- `ImportBAM()` imports indices with their BAM units, timing and selectivity, and
  fishery indices with no matching fleet as CPUE.
- The CPUE of a fleet is calculated from the retained fish and their
  weight-at-age, and a survey with the selectivity of a fleet from the
  weight-at-age of the selected fish.
- `ImportSS()` surveys in biomass sampled at mid-season use the body
  weight-at-age of the fish they select.
- OMs with a fleet closed in every area in some historical years can be
  projected.
- Catchability is calibrated to `Depletion@Final` when a fleet has zero effort,
  catchability or retention for a stock or is closed in every area, and accounts
  for stock targeting weights.
- Fleet and index names in a `data` object are taken from the column names of
  `Value` when `Name` is not set.
- `Simulate()` stops with an error if a stock with a `Depletion@Final` target is
  not fished.


# MSEtool 4.0.0

## Major update

MSEtool 4.0.0 is a major release. It adds a new, more general simulation
engine alongside the existing one:

- Operating models are built from independent `Stock`, `Fleet`, `Obs`, and
  `Imp` objects (`om-class`), supporting any number of stocks, fleets, areas,
  and seasons, including multi-stock fleets with stock targeting and
  multi-complex TAC management.
- `Simulate()`, `Project()`, and `runMSE()` return the new `hist-class` and
  `mse-class` objects, with extractor and plotting functions for each
  component (e.g., `Biomass()`, `Landings()`, `PlotDynamics()`).
- Management procedures take a `data-class` object and return an
  `advice-class` object. The same `data-class` structure holds simulated and
  real fishery data, so MPs can be applied directly to observed data.
- Operating models and data can be imported from Stock Synthesis 3
  (`ImportSS()`), BAM (`ImportBAM()`), WHAM (`ImportWHAM()`), JJM
  (`ImportJJM()`), and frasam (`ImportFRASAM()`), from models conditioned with
  `SAMtool::Condition()` (`ImportCondition()`), and from the output of any
  age-structured assessment with `ImportAssess()`.
- New performance metric functions, and export of MSE results to Slick
  (`MSE2Slick()`).
- Legacy `OM`, `MOM`, `Hist`, `MSE`, and `Data` objects are still supported:
  `Simulate()`, `Project()`, and `runMSE()` dispatch to the legacy engine for
  legacy objects, and `Convert()` converts legacy objects to the new classes.
- Legacy importers with a new equivalent (e.g., `SS2OM()`, `BAM2MOM()`), the
  Excel OM workflow (`OMinit()`, `XL2OM()`), the DFO, COSEWIC, and NOAA
  reporting functions, and most legacy plotting functions are superseded. They
  work unchanged in 4.0.0 and will be removed in a future release.

See the documentation at <https://docs.openMSE.com> for details.

## Fixes to legacy code

- `SS2OM` no longer applies selectivity twice to retention. Multi-fleet OMs
  stored realized retention (selectivity x retention) in `cpars$retA` and
  `cpars$retL`, which were then multiplied by selectivity again, so retained
  catch was understated even when the SS3 model has no discards.
  Retention-at-length is now taken from the SS3 `Ret` factor instead of
  `Keep`.
- Under a TAC, projected retained catch in `Project` and `multiMSE` was scaled
  by the maximum of the realized selectivity curve, so retained catch was
  below removals whenever that maximum was below 1 (e.g., `SS2OM`
  sex-averaged selectivity, multi-fleet OMs). Retained F now uses the same
  scaling as removals. Effort-based MPs were not affected.
- Fixes to `SS2OM`, `SS2MOM`, and `SS2Data` for multi-fleet and two-sex
  models, including the index used for additional-index selectivity. New
  `comp_partition` argument selects retained, discarded, or all composition
  data.
- `multiMSE` and `ProjectMOM` no longer fail when an MP returns an NA TAC for
  every simulation of one fleet and a TAC for another (e.g., one fleet managed
  by TAC and the other by effort). The fleet with the NA TAC is managed by
  effort (#161). NA TACs in some simulations after a year of effort
  management now fall back to the previous year's catch in `Project` and
  `multiMSE`.
- Weight-at-age of retained and discarded catch accounts for size
  selectivity and retention.
- Fix issue where `MMSE` objects could not handle `multiHist` objects from
  earlier versions.
- Fix to generating CAL data.
- Parallel processing in `runMSE` and `multiMSE` no longer fails when
  `snowfall` is not installed. `snowfall` moved to Suggests.
- The SS3 import functions require `r4ss` (>= 1.50), available from
  <https://r4ss.r-universe.dev>.

# MSEtool 3.7.5

## Fixes
- `calc_weightedmean_c`, used in `SSMOM2OM`, can return `NaN` in `cpars$Wt_age_C = 0`. Overwrite `NaN` with `0`.
  Occurs with un-exploited age classes, e.g., age zero.

## Updates
- Add option to turn off Blow calculation in `Simulate` when `control$Bfrac = FALSE`
- Add `spawn_time_frac` argument in `ASAP2OM`
- Update gradient in F solver (from TAC) in `Project` for better precision and maxF constraint
- Update `SS2MOM` for SRR type 7 (survival-based model for elasmobranchs). OM uses custom `OM@SRrel = 3`
- Add dimension names to arrays in MSE output from `Project`

# MSEtool 3.7.4

## Fixes
- Fixed issue where TAC was being applied to landings rather than removals 
- `updateData` and `updateData_MS` use the Baranov catch equation to simulate `Data@CAA` in the projection. Previously, the catch at age was simulated with only the retention curve.
- `multiMSE` solves for F from multi-fleet TAC simultaneously with function `CalcMPDynamics_MF`
- fix check for simulated `Data@VInd` in `multiMSE`
- turn off check for valid `Data@AddInd` statistics (AC, SD) when `cpars$AddIerr` is provided

## Updates
- When indices are provided to the operating model, the default value of beta = 1 (hyperstability parameter) if not specified in `cpars`.
- Add grid to base graphics
- MSY calculations in `Simulate` use fishery weight at age `FleetPars$Wt_age_C`
- `multiMSE(extended = TRUE)` returns overall F by stock (and area) and `MMSE@PPD` includes StockPars, FleetPars, ReferencePoints in `Data@Misc`
- `runMSE(extended = TRUE)` leaves StockPars, FleetPars, ReferencePoints in `Data@Misc` of `MSE@PPD` slot
- add `addMMPs()` function
- Internal function `Export_customMPs` allows for MPs defined in more than one namespace, e.g., functions initially defined in a package and modified in the global environment.

# MSEtool 3.7.3

## Fixes
- fix to `addMPs`
- fix print for `PM` objects when `nsim<15`
- fix to `LinInterp_cpp` when searching for values on bounds

## New additions
- add `Splot` and empirical MP `Emp`

# MSEtool 3.7.2 

## New additions
- added `nsim` argument to `Simulate` as an override to `OM@nsim`. Useful for generating `Hist` object with 2 sims when all historical values are identical across simulations
- added `BAM2OM` to create OM from Beaufort Assessment Model (BAM) output
- add MICE rel for recruitment deviates in `multiMSE` which can be a function of the state dynamics in either the current year or previous year
- MICE rel for natural mortality can be age-specific in `multiMSE`
- custom stock-recruit functions available for `multiMSE`
- allow plusgroup to be turned off in `multiMSE`
- add `spawn_time_frac` argument to `iSCAM2OM`
- hermaphroditism in `multiMSE` can be time-varying if entries in the `MOM@SexPars$Herm` list is an array with dimensions `nsim, maxage+1, nyears+proyears`
- MICE relationship can be specified by reading in the abundance at age and year from the operating model
- MICE functions can operate as a multiplier on the base value instead of over-writing the base value
- `MOM@cpars$control <- list(HermEq = FALSE)` sidesteps the first-year equilibrium age and sex distribution calculation from the hermaphroditic age schedule
- document the various `cpars$control` options in `help("validcpars")`

## Internal
- projections use `dynGet` then `get` to find the MPs in the R session (see function `getMP`). `dynGet` finds functions that are defined inside the function call stack but not available in the global environment.

## Fixes
- fix `plot_SS2MOM` for latest version of `r4ss`
- fix to reported `MMSE@SB_SBMSY` for `MMSE` objects
- fix to `OMdoc`
- fixes to simulation of length comp
- add `cpars$qs` to `OM` produce by `SS2OM`
- Note: `SS2OM` does not return `cpars$Data`

# MSEtool 3.7.1 

## Changes
- modifications to calculation of selectivity and retention curves when there is high discarding

## Fixes 
- fix calculation of `retL` when `retA` passed in `cpars`
- fix calculation of F when `spawn_time_frac` used in `multiMSE`


# MSEtool 3.7.0

## Fixes 
- fix to `Calc_Residuals` when not estimating beta parameter
- improve mapping of data across stocks in multiMSE
- improve calculation of weighted mean of empirical weight-at-age for SS2OM
- change to calculation of F in `popdyn.R` to include discard mortality
- fix SPR reporting for multiMSE
- fix `SubCpars` for `MOM` objects
- fix year indexing for stock allocation for species complexes in multiMSE

## New additions
- allow steepness (`OM@h`) to exceed 1 for Ricker stock-recruit relationship (the simulated steepness value in the Data object will be `Data@steep = rlnorm(OM@nsim, log(StockPars$hs - 0.2), sdconv(1, Obs@hbiascv)) + 0.2 - 0.5 * sdconv(1, Obs@hbiascv)^2`.
- `Assess2OM` utilizes `spawn_time_frac`

# MSEtool 3.6.2

## Fixes
- important fix to a bug for projected indices when real indices are provided with NA values
- minor fix to `SS2OM` when empirical weight-at-age is not available
- minor fix to `L95` calculation when all age classes are mature (defaults to 1.5)
- minor fix to `OM.Rmd`

## New additions
- add ability to control timing of spawning with `cpars$spawn_time_frac` (default is beginning of year `spawn_time_frac=0`). Need to check timing on order of operations if this is used together with MICE features!
- implemented `Data@Vuln_CAL` in generating CAL samples. `Data@Vuln_CAA` is not currently implemented
- add ability to map `CAL_nsamp` and other sample size data across stocks in `MOM`

## Minor changes 
- `MSE@Hist` now includes slots `AtAge` and `TSdata` when `extended=FALSE`
- changed `MSE@N` slot to include age and area dimensions.
- changed `MMSE@N` slot to include age and area dimensions.
- added `extended` argument to `multiMSE` to report N-at-age in `MMSE@Misc$extended$N`
- added optional `MOM@SexPars$share_par = FALSE` argument that turns off parameter mirroring of stock-recruit, depletion parameters; fleet parameters related to effort trends; and all observation/implementation parameters. This can be used to generalize a 2-sex MOM to a multi-stock model with shared spawning output (`SexPars$SSBfrom`) and/or movement-at-age between stocks (`SexPars$Herm`).

## Fixes
- fix issue with calculation of indices in projections when there are NAs in the real data
- minor fix to `SS2OM` when empirical weight-at-age is not available
- minor fix to `L95` calculation when all age classes are mature (defaults to 1.5)
- minor fix to `OM.Rmd`

# MSEtool 3.6.1

## New additions
- added additional indices to `plot.Data`
- added option for custom stock-recruitment function (in development/testing)

## Minor changes 
- Add `Misc` information to `PPD` for `MMSE`
- remove `devtools` from Suggests and replace with `remotes`
- updates to `SS2MOM_plots` plots

## Fixes
- fix minor bugs in `SS2Data`
- fix bug in calculating selectivity/retention in `SSMOM2OM`
- fix bug in calculating fecundity-at-age for `SS2OM` in `SSinternal`
- fix minor bug in `SS2MOM_plots`
- fix calculation of `L95array` when `Mat_age` passed in through `cpars`
- fix minor bug in `SS2OM` when `report=TRUE`

# MSEtool 3.6.0

## Major changes
- By default, MPs are now no longer run in parallel mode when `parallel=TRUE` in `runMSE` and `multiMSE`. To run MPs in parallel, specify a named list with the name of the MP(s) assigned as TRUE. For example,`parallel=list(AvC=TRUE`).

## New additions
- added `summary.MMSE` generic function
- added `Lag_Data` function to be used internally in custom MPs to lag all time-series data by specified number of time-steps (or optionally only some data slots). See `?Lag_Data` for more information.
- added stock and fleet names (if provided in `MOM`) to `(multiHist)`
- added `Real.Data.Map` to `cpars`. This allows mapping of simulated data across stocks in `MOMs` where the real data
  is not stock-specific; e.g., cases where `MOM` includes male and female stocks but the real data in `cpars$Data` is not sex-specific 
- `runMSE` can use the split-apply-combine technique to run projections in parallel with argument `parallel = "sac"`. Implementation details and notable issues are documented in the help doc `?runMSE`. This is the fastest method for running simulations but may not be suitable for all operating models and it may be more difficult to troubleshoot errors.


## Minor changes 
- minor patch to `ASAP2Data` 
- minor patch in `Assess2OM`
- removed duplicated information in `multiHist` object (now only returns biological information for fleet=1)
- patch to `gettaxa` function for species that are found in FishBase database but not in FishLife database
- update `joinData`, `joinHist`, `joinMSE`, and `addMPs` functions
- `runMSE` calculates vulnerable biomass from fishery weight at age `cpars$Wt_age_C` if provided.
- the realized catch from TAC is no longer constrained `0.5 * VBiomass` (a legacy feature which is now removed). The constraint is updated to `0.999 * Biomass`.
- increase iteration limit to 300 when solving for Baranov F during the MP projections.

# MSEtool 3.5.0

## New additions
- added check for `OM` completeness and default values for some parameters
- historical MPAs now work in `multiMSE`
- argument `parallel` in `runMSE` can takes a named list of MPs
- two new functions `WHAM2OM` and `ASAP2OM` to import assessments into operating models
- `Assess2MOM` to generate a multi-fleet operating model, either for a 2-sex population where recruitment is predicted from female spawning output, or a single-sex population.
- `Assess2OM` supports Ricker stock-recruit relationship.

## Minor changes
- fix to fleet-specific vulnerable biomass provided to `MMPs`
- updated code for conditioning observation parameters on observed indices
- add message showing range of estimated von Bert. parameters when `OM@cpars$Len_age` is provided.
- fix bug in SSBpR for 2-sex `MOM` (introduced in 3.4.0)
- pass projected OM abundance and SSB arrays to `Data@Misc$StockPars` (slot `N_P`, `SSB_P`, etc.) during closed-loop
- now use `usethis` for console messages

# MSEtool 3.4.0 

## New additions
- new functions `makeRel` and `makeMOM` with methods for developing MICE relationships, e.g., density-dependent M.
- depletion optimization in `multiMSE` uses `Wt_age_C` for catch fraction calculations.
- argument `parallel` in `runMSE` can now be MP-specific by specifying a logical vector of length(MPs). This is useful to apply slow-running MPs in parallel, while avoiding the parallel overhead time for fast-running MPs.

## Fixes
- fix bug in re-calculation of MSY refs points when selectivity parameters change (introduced in last version)
- fix indexing in `multiMSE` when growth and natural mortality are time-varying. Internal code in `HistMICE`, `qestMICE`, `popdynMICE` and `popdynOneMICE` was updated for better readability, i.e., removing obsolete/redundant code and better references for array dimensions.

## Minor changes
- add progress bar when knitting OM.rmd in Shiny
- edits to make compatible with latest version of `rfishbase`

# MSEtool 3.3.0 

## New additions
- added `Awatea2OM` to import MCMC output from an Awatea assessment model to openMSE
- reference points are now calculated assuming constant stock-recruit alpha and beta parameters. Previously, constant R0 and steepness was assumed. See [documentation](https://openmse.com/tutorial-reference-points/) for more details.

## Fixes
- fix minor bug in calculating SSB in first year when using OMs imported from SS3
- fix minor bug when passing movement matrix in with cpars
- fix minor bug so that the mean of sampled recruitment deviations in `SS2MOM` and `SS2OM` is one. The issue was noticeable when the autocorrelation is high.
- add check for missing OM slots such as interval, pstar, nyears, etc

## Minor changes
- update `plot_mov` for plotting movement matrices.
- `ProjectMOM` and `multiMSE` now drop the `multiHist` object from the `MMSE` object unless argument `dropHist=FALSE`

# MSEtool 3.2.0

## Fixes 
- fix issue in `SSMOM2OM` where selectivity was NA when fishing mortality was 0
- remove debugging message that was stupidly left in last release

## Minor changes
- add `silent` option to `SS2Data`

## New additions
- add option to include fecundity-at-age used to calculate spawning biomass (`cpars$Fec_age`)

# MSEtool 3.1.1 

## Fixes
- patch bug in generation of size composition data (introduced in v3.1.0)
- fix minor issue with `SSMOM2OM` where it was generating redundant rec devs

## New additions
- added `plot_SS2MOM` to compare MOM dynamics with SS3 predictions

# MSEtool 3.1.0

## New additions
- Dynamic and equilibrium spawning potential ratio (SPR) are now calculated for the historical and projection years.
- add option to include empirical weight-at-age for the catches with `cpars$Wt_age_C`
- F_crash, F_med, and other reference points have been added to `Hist@Ref$ByYear`
- can now optimize for depletion in terms of SB/SBMSY with `control$D <- 'SBMSY'`
- option to simulate CAL data including removals (retained + discards) with `OM@cpars$control$CAL="removals"`. 
Default is to simulate only retained catch-at-length.
- option to apply TAC to all removals with `OM@cpars$control$TAC="removals"`. 
Default is to for TAC to refer to retained catch (i.e., removals will be greater than TAC if there are discards)

## Minor changes
- add more informative messages when conditioning on real data
- add conditioning on real data for `multiMSE`
- MSY calculations now in  C++ for significant speed increase

## Fixes
- fix the plus-group calculations in `popdynOneTScpp`
- fix issue with simulated index in `AddInd` in the projection years


# MSEtool 3.0.2

## Updates
- Help description has been updated for `Stock`, `Fleet`, and `Obs` objects (many thanks to Sarah Valencia).

## Fixes
- fix minor bugs in `XL2Data` for importing data from CSV

# MSEtool 3.0.1 

## Minor Changes
- Add `I_beta`, `SpI_beta`, and `VI_beta` for the individual indices. Defaults to use `OM@beta` for all, unless a real
index is supplied, e.g., `OM@cpars$Data@Ind`, `OM@cpars$Data@SpInd`, or `OM@cpars$Data@VInd`, or if supplied in cpars, 
e.g., `OM@cpars$I_beta`

## Fixes
- fix bug where variability in von Bert *K* with `OM@Ksd` was not implemented correctly (5e6e8c6).
- fix error with incorrect beta values when conditioning with real index (ie cpars$Data@Ind)
- fix randomly occurring bug in C++ code that was causing crashes
- fix issue with importing composition data with `new('Data',..)` (issue #33)
- fix `cpars$beta` and `cpars$Esd` issue (issue #34)
- fix issue with importing Data files from csv

# MSEtool 3.0.0
This is a new major release of the `MSEtool` package. It is not backwards compatible with previous versions of `MSEtool` or `DLMtool`.

## Major Changes
- The most significant change in this version is that the `MSEtool` package now contains all code related to generating operating models, simulating fisheries dynamics, conducting management strategy evaluation, and examining the results (previously in the `DLMtool` package). This change was primarily done to better align the actual contents of the packages with the respective package names.
- `MSEtool` now only has a set of reference management procedures (e.g., `FMSYref`)
- The [Data-Limited Methods Toolkit](https://github.com/Blue-Matter/DLMtool) package now contains the collection of data-limited methods, and uses `MSEtool` V3+ as a dependency; i.e., installing and loading `DLMtool` will also install and load `MSEtool` and make all functions for generating OMs, conducting MSE, etc available. 
- The operating model has been updated and an age-0 age-class has been added to the population dynamics model; i.e., recruitment is now to age-0 (previously the OM in `DLMtool` had recruitment to age-1).
- The catch-at-age (CAA) in the `Data` object now includes age-0 (i.e., all age data must be length `maxage+1`)
