
#' Import a Stock Synthesis Model into an Operating Model
#'
#' Import a Stock Synthesis 3 (SS3) model and convert it
#' into an [OM()] object.
#'
#' @details
#' 
#'  `ImportSS()` reads SS3 output files from `SSDir` and constructs an
#' [OM()] object. Biological processes, fleet structure, and historical time series
#' are inferred directly from the SS3 report output and mapped into the
#' corresponding OM slots.
#'
#' * Multiple simulation replicates are supported when multiple SS3 runs are detected.
#' * Optional metadata describing authorship, region, and stock identity are stored in the resulting OM.
#' * By default, the OM is fully populated using `PopulateOM()`. If
#'   population fails, the unpopulated OM is returned with a warning.
#' * Set `Populate = FALSE` to return the partially constructed OM.
#' * Supported SS3 models have one area, one growth pattern, one platoon and
#'   one settlement event. Other model structures give an error.
#' * All stochastic values (e.g., projection recruitment deviations,
#'   observation and implementation error) are generated from `Seed`, so OMs
#'   imported with the same `Seed` share the same random draws. Performance
#'   averaged across such OMs is based on a single set of `nSim` random draws.
#'   Use a different `Seed` for each OM, or for each batch of OMs, to obtain
#'   independent draws. Simulation `i` is the same for any `nSim`.
#' * The numbers-at-age in the first historical year are the SS3 virgin
#'   numbers-at-age multiplied by `SRR@RecDevInit` and
#'   `Depletion@Misc$InitialAtAge`. `SRR@RecDevInit` holds the SS3 initial-age
#'   recruitment deviations, scaled by any recruitment offset SS3 applies to
#'   the initial equilibrium without fishing (e.g. a regime parameter).
#'   `Depletion@Misc$InitialAtAge` holds the remaining age-specific depletion of
#'   the initial numbers-at-age, e.g. from initial equilibrium fishing
#'   mortality. The dynamic unfished conditions start from the virgin
#'   numbers-at-age multiplied by `SRR@RecDevInit` only.
#' * SS3 recruitment deviations are penalized estimates, shrunk toward zero
#'   by an amount that increases with their SE, so their standard deviation
#'   underestimates the recruitment variability. `SRR@SD` is
#'   `sqrt(var(dev) + mean(SE^2))` (Methot and Taylor 2011), calculated from
#'   the estimated Main-era recruitment deviations and their SEs
#'   (`Parm_StDev`). This is the `alternative_sigma_R` that `r4ss` reports in
#'   `sigma_R_info` for the Main period. If the SEs are not available (e.g.
#'   no Hessian), they are approximated from the SS3 bias adjustment,
#'   `SE^2 = sigma_R_in^2 * (1 - biasadjuster)`. If neither is available,
#'   `SRR@SD` is the SS3 input `sigma_R` (`sigma_R_in`). A warning is given
#'   when the SEs are not available.
#'   `SRR@AC` is the lag-1 autocorrelation of the recruitment deviations in
#'   the years with full bias adjustment. Shrinkage can inflate this
#'   autocorrelation.
#' * The selectivity of a survey is its SS3 age selectivity (`Asel2`). For a
#'   survey in biomass sampled at mid-season, it also includes the body
#'   weight-at-age of the fish the survey selects (`bodywt`, reported by SS3
#'   at mid-season) relative to the weight-at-age of the stock. Surveys
#'   sampled at other times use the weight-at-age of the stock.
#' * The CVs of the imported data (`Data@Landings@CV`, `Data@Discards@CV`,
#'   `Data@CPUE@CV`, `Data@Survey@CV`) are calculated from the error SS3 uses
#'   in the fit. A log-scale SE is converted to a CV with
#'   `sqrt(exp(SE^2) - 1)`, and a natural-scale SD is divided by the
#'   observation. Catch: the log-scale `se` (`CATCH` report). Indices: the
#'   `SE` (`INDEX_2` report; input SE plus any variance adjustment and
#'   estimated extra SD), log-scale for lognormal and Student's t errors and
#'   natural-scale for normal errors. Discards: the SD used in the fit
#'   (`Std_use`, `DISCARD_OUTPUT` report), log-scale for lognormal errors
#'   and natural-scale otherwise. CVs are `NA` where SS3 gives no SE (missing
#'   or `0`) and for observations excluded from the discard likelihood.
#' * For an SS3 super-period of index observations, the combined observation
#'   is imported in the time step of its row with a positive fleet number.
#'   The dummy observations (negative fleet number) are imported as `NA`,
#'   value and CV.
#' * SS3 age-specific hermaphroditism (`Hermaphro_Option` 1, female to male,
#'   or -1, male to female; read from `echoinput.sso`) is imported as
#'   `OM@Herm`, with `Frac` the SS3 cumulative fraction remaining in the
#'   original sex (`Herma_Cum`). When SS3 includes males in the spawning
#'   biomass (`Hermaphro_maleSPB = 1`), the males are given the female
#'   fecundity-at-age and both sexes recruit from the combined female and male
#'   spawning production (`SRR@SPFrom = c(Female = 1, Male = 1)`), which is
#'   the SS3 spawning biomass. Otherwise both sexes recruit from the female
#'   spawning production. Each sex receives its SS3 share of recruitment
#'   (`SRR@R0`) and the two share the stock-recruitment parameters and
#'   recruitment deviations (`SRR@ShareSPFrom`).
#' * Index and composition observations after the last historical year (SS3
#'   observations in forecast years) are kept in `OM@Data`, and are used in
#'   place of simulated data in the projection.
#' * In projection years, the CV reported with the simulated catch and index
#'   data is the observation-error CV conditioned on the SS3 data
#'   (`CV` of the [CatchObs()] and [IndicesObs()] objects), unless set with
#'   [DataCV()].
#'
#' `ImportSSReport()` reads SS3 output generated by Stock Synthesis 3,
#' either from one or more directories or from existing `r4ss` report objects,
#' and returns a standardized list of SS3 report lists.
#'
#' @param SSDir Character string giving the path to a directory containing SS3
#'   output files, a vector of such paths, or a list of SS3 report objects
#'   generated by [ImportSSReport()]
#' @param Name Character string giving the name of the imported operating model.
#' @param nSim Integer specifying the number of simulations. Ignored if
#'   multiple SS3 runs are detected; in that case `nSim` is set to the number
#'   of SS3 runs imported.
#' @param pYear Integer specifying the number of projection years.
#' @param Agency Character string giving the management or scientific agency.
#' @param Author Character string giving the model author(s).
#' @param Email Character string giving the author(s) email address.
#' @param Region Character string describing the geographic region.
#' @param Latitude Numeric vector giving stock latitude(s).
#' @param Longitude Numeric vector giving stock longitude(s).
#' @param Sponsor Character string giving the project sponsor.
#' @param StockName Optional character vector of stock names. Length must match
#'   the number of stocks inferred from the SS3 model.
#' @param CommonName Optional character vector of common names for each stock.
#' @param Species Optional character vector of species names for each stock.
#' @param FleetNames Optional character vector of fleet names. If `NULL`,
#'   fleet names are inferred from SS3 output.
#' @param Interval Integer specifying the number of years between management actions.
#' @param DataLag Integer specifying the observation lag in years.
#' @param MPStartYear Numeric or `NULL`. First calendar year in which MPs are
#'   applied; see [OM()]/[om-class]. Default `NULL`.
#' @param InterimAdvice A `data.frame` or `NULL`. Fixed or stochastic
#'   TAC/Effort values for years before `MPStartYear`; see [InterimAdvice()].
#'   Default `NULL`.
#' @param LengthUnits Character string giving the physical unit of length
#'   measurements in the SS3 model (e.g., `"cm"`, `"mm"`, `"inch"`; see
#'   [ValidUnits()]). Default `"cm"`.
#' @param WeightUnits Character string giving the physical unit of weight
#'   measurements in the SS3 model (e.g., `"kg"`, `"g"`, `"lb"`; see
#'   [ValidUnits()]). Not reported by SS3/`r4ss`; `"kg"` is the conventional
#'   pairing with `LengthUnits = "cm"`. Default `"kg"`.
#' @param R0Units Numeric scaling factor for unfished recruitment (`R0`) and
#'   related numbers-at-age quantities; see `Units` in [srr-class]. Not
#'   reported by SS3/`r4ss`. Default `1000` (thousands of fish), the SS3
#'   convention of catch biomass in metric tonnes, catch numbers in thousands,
#'   and weight in kg. Set to `1` if the model numbers are individual fish.
#' @param CatchUnits Character. Units of the imported catch data
#'   (`Data@Landings`, `Data@Discards`), and therefore of the catch data
#'   simulated from the OM. `'SS3'` (default) uses the catch units of each SS3
#'   fleet (biomass or numbers). `'Biomass'` imports the catch of every fleet
#'   in biomass: for fleets with catch in numbers, this is the catch biomass
#'   predicted by SS3 (`ret_bio`, `kill_bio` in the `CATCH` report), which
#'   depends on the estimated selectivity and weight-at-age. Use `'Biomass'`
#'   when a TAC for several fleets is set in biomass, or for MPs that need
#'   catch in biomass (e.g. [SurplusProduction()]).
#' @param AllocationYears Integer specifying the number of most recent
#'   historical years used to calculate `OM@FleetAllocation`: each fleet's share of
#'   total dead catch biomass (landings + dead discards, SS3 `kill_bio`) in the
#'   first SS3 run, used to split an aggregate
#'   TAC across fleets under multi-fleet TAC-based MPs. Averaged over this
#'   many years ending at the last historical year. Default `3`.
#' @param Seed Integer. Random number seed for the OM (`OM@Seed`), used for all
#'   stochastic values generated when the OM is populated (e.g., recruitment
#'   deviations, observation and implementation error, values sampled from
#'   parameter ranges) and for the random draws made in [Simulate()] and
#'   [Project()]. OMs imported with the same `Seed` share these random draws;
#'   use a different `Seed` for each OM (or each batch of OMs) to obtain
#'   independent draws. Default `101`.
#' @param silent Logical; if `TRUE`, suppress informational output during import.
#' @param Populate Logical; if `TRUE` (default), populate the OM using
#'   `PopulateOM()`. If `FALSE`, return the partially constructed OM.
#' @param populate Logical or `NULL`. Same as `Populate`, and used in its
#'   place when not `NULL`. Default `NULL`.
#' @param KeepAssessment Logical. Store the SS3 numbers-at-age, recruitment,
#'   biomass, landings and discards in `OM@Misc$Assessment`, for
#'   [CompareImport()]? Default `TRUE`.
#' @param ... Additional arguments passed to SS3 import functions.
#'
#' @return
#' * `ImportSS()` returns an [om-class] object containing stock, fleet, data,
#'   observation, and allocation components derived from the SS3 model.
#' * `ImportSSReport()` returns a list of SS3 report objects.
#'
#' @section Functions:
#' * `ImportSS()` Convert SS3 output into a fully specified operating
#'   model suitable for management strategy evaluation.
#' * `ImportSSReport()` Read SS3 output from directories or existing
#'   `r4ss` report objects and return a standardized list of SS3 reports.
#'
#' @seealso
#' * [OM()]
#' * [PopulateOM()]
#' * [CompareImport()]
#' * <https://nmfs-ost.github.io/ss3-website/> (Stock Synthesis 3)
#'
#' @export
#'
#' @example man-examples/ImportSS.R
#' @seealso openMSE Technical Manual: [Importing Stock Synthesis](https://docs.openmse.com/om-import.html#sec-om-import-ss3)
ImportSS <- function(SSDir,
                     Name = "Imported SS3 Model",
                     nSim = 48,
                     pYear = 30,
                     Agency = "",
                     Author = "",
                     Email = "",
                     Region = "",
                     Latitude = numeric(),
                     Longitude = numeric(),
                     Sponsor = "",
                     StockName = NULL,
                     CommonName = NULL,
                     Species = NULL,
                     FleetNames = NULL,
                     Interval = 1,
                     DataLag = 0,
                     MPStartYear = NULL,
                     InterimAdvice = NULL,
                     LengthUnits = NULL,
                     WeightUnits = NULL,
                     R0Units = NULL,
                     CatchUnits = c('SS3', 'Biomass'),
                     AllocationYears = 3,
                     silent = FALSE,
                     Populate = TRUE,
                     populate = NULL,
                     Seed = 101,
                     KeepAssessment = TRUE,
                     ...) {
  .WithImportError('ImportSS', Source = if (is.character(SSDir)) SSDir, {
    .OnExit()
    CatchUnits <- match.arg(CatchUnits)
    Populate <- populate %||% Populate
    RepList   <- ImportSSReport(SSDir, silent = silent, ...)
    nStock    <- RepList[[1]]$nsexes
    YearsList <- .GetSSYears(RepList[[1]], pYear)
    nFleet    <- RepList[[1]]$nfishfleets

    assumedLength <- is.null(LengthUnits)
    assumedWeight <- is.null(WeightUnits)
    assumedR0 <- is.null(R0Units)
    LengthUnits <- LengthUnits %||% 'cm'
    WeightUnits <- WeightUnits %||% 'kg'
    R0Units <- R0Units %||% 1000

    DotsList <- list(...)
    if (!is.null(DotsList$nsim)) nSim <- DotsList$nsim

    if (!silent) {
      cli::cli_h3("Importing OM from {.href [SS3](https://nmfs-ost.github.io/ss3-website/)} Output")
      cli::cli_ul()
      cli::cli_li("{.val {nStock}-sex} and {.val {nFleet}-fleet} model detected.")
      cli::cli_li("Time Steps Per Year: {.val {YearsList$Seasons}}")
      cli::cli_li("Years: {.val {min(YearsList$YearsHist)} - {max(YearsList$YearsHist)}}")
      if (assumedLength)
        cli::cli_li("Assuming {.val {LengthUnits}} length units (set `LengthUnits` to override)")
      if (assumedWeight)
        cli::cli_li("Assuming {.val {WeightUnits}} weight units (set `WeightUnits` to override)")
      if (assumedR0)
        cli::cli_li("Assuming numbers in thousands (R0 scale {.val {R0Units}}; set `R0Units` to override)")
      if (CatchUnits == 'Biomass')
        cli::cli_li("Importing catch in {.val Biomass} for all fleets (SS3 {.code ret_bio}/{.code kill_bio})")
      cli::cli_end()
    }

    .CheckSSStructure(RepList[[1]])

    if (length(RepList) > 1)
      nSim <- length(RepList)

    StockName <- .ProcessSSStockName(StockName, nStock)
    FleetNames <- .ProcessSSFleetNames(FleetNames, SSFleetNames = .SSFishFleets(RepList[[1]])$SSName)

    if (!is.null(RepList[[1]]$movement) && nrow(RepList[[1]]$movement) > 0)
      cli::cli_alert_warning("Movement detected in SS model but not imported right now.")

    x <- .SS2AssessInputs(RepList, YearsList, StockName, FleetNames, nSim,
                          LengthUnits = LengthUnits, WeightUnits = WeightUnits, R0Units = R0Units,
                          Source = if (is.character(SSDir)) SSDir)
    Herm <- .SS2Herm(x, RepList, silent = silent)
    x <- Herm$x

    OM <- ImportAssess(x, 
                       Name = Name,
                       CommonName = CommonName, 
                       Species = Species,
                       nSim = nSim, 
                       pYear = YearsList$pYear,
                       Interval = Interval,
                       MPStartYear = MPStartYear, 
                       InterimAdvice = InterimAdvice,
                       KeepAssessment = FALSE, 
                       Seed = Seed, 
                       populate = FALSE, 
                       silent = TRUE)

    OM@Agency    <- Agency
    OM@Author    <- Author
    OM@Email     <- Email
    OM@Region    <- Region
    OM@Latitude  <- Latitude
    OM@Longitude <- Longitude
    OM@Sponsor   <- Sponsor
    OM@DataLag   <- DataLag
    for (msg in Herm$Log)
      OM <- .CaptureLog(OM, string = msg, name = 'Herm', type = 'assumption')
    if (isTRUE(RepList[[1]]$Maturity_option %in% c(4, 5)))
      OM <- .CaptureLog(OM, string = paste("SS3 maturity option", RepList[[1]]$Maturity_option,
                                           "reads fecundity-at-age; maturity set knife-edge at the first age with positive spawning output"),
                        name = 'Maturity', type = 'assumption')

    # SS3 discard_option 3: all discarded fish die
    AllDead <- x$Misc$DiscardAllDead
    for (st in seq_along(StockName)) {
      for (fl in which(AllDead[[st]]))
        OM@Fleet[[st]][[fl]]@DiscardMortality@MeanAtAge[] <- 1
    }

    # Data
    OM@Data <- list(ImportSSData(SSDir       = RepList,
                                 Name        = OM@Name,
                                 CommonName  = CommonName,
                                 Species     = Species,
                                 LengthUnits = LengthUnits,
                                 CatchUnits  = CatchUnits,
                                 FleetNames  = FleetNames,
                                 StockName   = StockName,
                                 silent      = silent
    ))
    names(OM@Data) <- paste(StockName, collapse = " ")

    # Obs
    SurveyNames <- .SSSurveyNames(OM@Data[[1]])
    AllFleetNames <- c(FleetNames, SurveyNames) |> unique()
    OM@Obs <- MakeNamedList(names(OM@Data), MakeNamedList(AllFleetNames, new("obs")))
    OM <- .ProcessSurveyObsSelectivity(OM, RepList)

    OM <- .ProcessSSAllocation(OM, RepList, StockName, FleetNames, AllocationYears)

    if (KeepAssessment)
      OM@Misc$Assessment <- x$Misc$Reference

    if (Populate) {
      out <- tryCatch(
        if (nStock > 1) {
          StandardizeEffort(OM, populate = TRUE, record_assumption = FALSE)
        } else {
          PopulateOM(OM)
        },
        error = \(e) e)
      if (inherits(out, "om")) {
        return(out)
      }
      cli::cli_warn(c("Populating the imported OM failed.", "i" = "Returning the unpopulated OM."),
                    parent = out)
      return(OM)
    }
    OM
  })
}

# SS3 output as the assessment structure passed to ImportAssess(); the
# comparison reference (numbers and reported time series) is in `Misc$Reference`
.SS2AssessInputs <- function(RepList, YearsList, StockName, FleetNames, nSim,
                             LengthUnits = 'cm', WeightUnits = 'kg', R0Units = 1000, Source = NULL) {
  replist <- RepList[[1]]
  SSFleets <- .SSFishFleets(replist)$SS
  SizeSelex <- !is.null(replist$sizeselex)
  ByStock <- function(f) stats::setNames(lapply(seq_along(StockName), f), StockName)
  ByFleet <- function(f) stats::setNames(lapply(seq_along(FleetNames), f), FleetNames)
  BySim <- function(f) lapply(RepList, f) |> List2Array("Sim", pos = 1)

  Ages <- ByStock(\(st) .SS2Ages(st, RepList, YearsList))
  Stubs <- ByStock(function(st) {
    stub <- methods::new("stock")
    stub@Ages <- Ages[[st]]
    stub@nSim <- nSim
    stub
  })

  Len <- ByStock(\(st) .SS2Length(st, RepList, YearsList, Ages = Ages[[st]], Units = LengthUnits) |> ReduceDims())
  Wt <- ByStock(\(st) .SS2Weight(st, RepList, YearsList, Ages = Ages[[st]], Units = WeightUnits) |> ReduceDims())
  Fec <- ByStock(function(st) {
    obj <- .SS2Fecundity(st, RepList, YearsList, Ages = Ages[[st]]) |> ReduceDims()
    if (is.null(obj@MeanAtAge)) obj else obj@MeanAtAge
  })

  SRRList <- ByStock(function(st) {
    S <- .SS2SRR(st, RepList, YearsList, Ages = Ages[[st]], nSim, R0Units = R0Units)
    Ratio <- BySim(\(r) .GetSSInitNumberRatio(r, YearsList, Ages[[st]], st))
    list(Model = S@Model, Pars = S@Pars, R0 = S@R0, SD = S@SD, AC = S@AC,
         SpawnTimeFrac = S@SpawnTimeFrac, SpawnLag = S@SpawnLag, SPFrom = S@SPFrom,
         RecDevInit = S@RecDevInit, RecDevHist = S@RecDevHist,
         InitialAtAge = Ratio / S@RecDevInit)
  })

  AllDead <- ByStock(\(st) vapply(SSFleets, \(fl) SizeSelex && all(vapply(RepList, \(r) .IsSSDiscardAllDead(st, fl, r), logical(1))),
                                  logical(1)))

  Fleet <- ByStock(function(st) {
    Stub <- Stubs[[st]]
    FL <- function(f) ByFleet(\(fl) f(SSFleets[fl]))
    WtAtAge <- FL(function(fl) {
      w <- lapply(RepList, \(r) .GetSSWtAtAge(st, r, YearsList, fl, Ages[[st]]))
      if (any(vapply(w, is.null, logical(1)))) return(NULL)
      List2Array(w, "Sim", pos = 1)
    })
    out <- list(ApicalF = FL(\(fl) BySim(function(r) {
                  a <- .GetSSApicalF(st, fl, r, YearsList)
                  array(a, length(a), dimnames = list(Year = YearsList$YearsHist))
                })),
                Efficiency = FL(\(fl) vapply(RepList, \(r) .GetSSEffort(st, fl, r, YearsList, type = "q"), numeric(1))),
                Selectivity = FL(\(fl) BySim(\(r) .GetSSSelectivityAtAge(st, fl, r, YearsList, Stub))),
                WeightSelected = WtAtAge,
                WeightRetained = WtAtAge)
    if (SizeSelex) {
      out$SelectivityAtLength <- FL(\(fl) BySim(\(r) .GetSSSelectivityAtLength(st, fl, r, YearsList, Stub)))
      out$RetentionAtLength <- FL(\(fl) BySim(\(r) .GetSSRetentionAtLength(st, fl, r, YearsList)) |> ReduceDims())
      out$DiscardMortalityAtLength <- FL(\(fl) BySim(\(r) .GetSSDiscardMortalityAtLength(st, fl, r, YearsList, Stub)) |> ReduceDims())
    } else {
      out$Retention <- FL(\(fl) BySim(\(r) .GetSSAgeRatio(st, fl, r, YearsList, Stub, type = "Retention")))
      out$DiscardMortality <- FL(\(fl) BySim(\(r) .GetSSAgeRatio(st, fl, r, YearsList, Stub, type = "DiscardMortality")))
    }
    out
  })

  Ref <- .SS2AssessOutput(RepList, YearsList, StockName, FleetNames, Source = Source,
                          WeightUnits = WeightUnits, R0Units = R0Units)

  .AssessOutput(Name = replist$inputs$dir,
                Framework = 'SS3',
                Source = Source,
                Version = replist$SS_version,
                Years = YearsList$YearsHist,
                Seasons = YearsList$Seasons,
                Stocks = StockName,
                Fleets = FleetNames,
                Units = list(Weight = WeightUnits, Fecundity = .SSFecundityUnits(replist, WeightUnits),
                             Number = R0Units,
                             Length = LengthUnits),
                Ages = Ages,
                NaturalMortality = ByStock(\(st) .SS2NaturalMortality(st, RepList, YearsList, Ages = Ages[[st]])@MeanAtAge),
                Weight = lapply(Wt, \(w) w@MeanAtAge),
                WeightAtLength = lapply(Wt, \(w) w@MeanAtLength),
                Maturity = ByStock(\(st) (.SS2Maturity(st, RepList, YearsList, Ages = Ages[[st]]) |> ReduceDims())@MeanAtAge),
                Fecundity = Fec,
                Length = lapply(Len, \(l) list(MeanAtAge = l@MeanAtAge, CVatAge = l@CVatAge, Classes = l@Classes, ALK = l@ALK)),
                SRR = SRRList,
                Fleet = Fleet,
                Number = Ref$Number,
                Reported = Ref$Reported,
                Misc = list(DiscardAllDead = AllDead, Reference = Ref))
}

# SS3 hermaphroditism in the assessment structure: `Herm`, male fecundity and
# `SPFrom`; returns the structure and the log messages
.SS2Herm <- function(x, RepList, silent = FALSE) {
  out <- list(x = x, Log = character())
  replist <- RepList[[1]]
  if (replist$nsexes != 2) return(out)
  HasHermPars <- any(grepl('^Herm_', replist$parameters$Label))
  Settings <- .ReadSSHermSettings(replist)
  if (is.null(Settings)) {
    if (!HasHermPars) return(out)
    Settings <- list(Option = 1, Season = -1, MaleSPB = .InferSSHermMaleSPB(replist))
    out$Log <- cli::format_inline(
      "{.file echoinput.sso} not found: assuming SS3 female-to-male hermaphroditism, with males {if (Settings$MaleSPB == 1) '' else 'not '}included in spawning biomass (closer to the SS3 virgin spawning biomass).")
  }
  if (!Settings$Option %in% c(1, -1)) return(out)

  StockNames <- x$Stocks
  FromSex <- if (Settings$Option == 1) 1L else 2L
  ToSex   <- 3L - FromSex

  if (x$Seasons > 1)
    cli::cli_warn(c(
      "!" = "SS3 hermaphroditism imported for a seasonal model (SS3 {.field Hermaphro_season} = {.val {Settings$Season}}).",
      "i" = "Sex change in the OM is applied as fish age; check the numbers by sex with {.fn CompareImport}."
    ))

  Frac <- lapply(RepList, \(rep) .GetSSHermFrac(rep, FromSex, x$Ages[[FromSex]])) |>
    List2Array('Sim', pos = 1)
  x$Herm <- list(list(From = StockNames[FromSex], To = StockNames[ToSex], Frac = Frac))

  MaleSPB <- isTRUE(Settings$MaleSPB >= 1)
  if (MaleSPB) {
    # SS3 adds male numbers-at-age weighted by female fecundity to the spawning biomass
    x$Fecundity[[2]] <- x$Fecundity[[1]]
    SPFrom <- stats::setNames(c(1, 1), StockNames)
  } else {
    SPFrom <- StockNames[1]
  }
  # both sexes recruit from the SS3 spawning output, with shared deviations
  for (s in 1:2) {
    x$SRR[[s]]['SPFrom'] <- list(if (identical(SPFrom, StockNames[s])) NULL else SPFrom)
    x$SRR[[s]]$ShareSPFrom <- TRUE
  }

  if (!silent)
    cli::cli_alert_info("Imported SS3 hermaphroditism ({.val {StockNames[FromSex]}} -> {.val {StockNames[ToSex]}}){if (MaleSPB) ', males included in spawning biomass' else ''}.")
  out$x <- x
  out
}

.ProcessSSAllocation <- function(OM, RepList, StockName, FleetNames, AllocationYears = 3) {
  ComplexName <- names(OM@Data)
  Allocation <- MakeNamedList(ComplexName)

  Catch <- RepList[[1]]$catch
  if (!"kill_bio" %in% names(Catch)) {
    Catch <- Catch |> dplyr::mutate(kill_bio = dead_bio)
  }
  MaxYr <- max(Catch$Yr)
  YrRange <- (MaxYr - AllocationYears + 1):MaxYr

  CatchFrac <- Catch |>
    dplyr::filter(Yr %in% YrRange) |>
    dplyr::group_by(Fleet) |>
    dplyr::summarise(Catch = sum(kill_bio), .groups = "drop") |>
    dplyr::mutate(Catch = Catch / sum(Catch))

  nFleet <- length(FleetNames)
  FleetCatch <- CatchFrac$Catch[match(.SSFishFleets(RepList[[1]])$SS, CatchFrac$Fleet)]
  FleetCatch[is.na(FleetCatch)] <- 0

  Allocation[[1]] <- array(FleetCatch,
                      dim = c(1, nFleet),
                      dimnames = list(
                        Sim = 1,
                        Fleet = FleetNames
                      )
  )

  OM@FleetAllocation <- Allocation
  OM
}


.GetSSYears <- function(replist, pYear = 30) {
  Seasons <- ifelse(is.null(replist$nseasons), 1, replist$nseasons)
  FirstHistYear <- replist$startyr
  LastHistYear <- replist$endyr
  HistYears <- FirstHistYear:LastHistYear
  nYear <- length(HistYears)

  YearsHist <- CalcYears(nYear, pYear, LastHistYear, Seasons, "Historical")
  YearsProj <- CalcYears(nYear, pYear, LastHistYear, Seasons, "Projection")

  list(
    nYear = nYear,
    pYear = pYear,
    CurrentYear = LastHistYear,
    YearsHist = YearsHist,
    YearsProj = YearsProj,
    TimeUnits = CalcTSUnits(Seasons),
    Seasons = Seasons
  )
}

.CheckSSStructure <- function(replist) {
  nArea <- replist$nareas %||% 1
  nGP <- replist$ngpatterns %||% 1
  nPlatoon <- replist$N_platoons %||% 1
  Morphs <- replist$morph_indexing
  nSettle <- if (is.null(Morphs)) 1 else max(table(Morphs$Sex)) / (nGP * nPlatoon)

  Unsupported <- c(
    if (nArea > 1) "{.val {nArea}} areas (only single-area models are supported)",
    if (nGP > 1) "{.val {nGP}} growth patterns (only one growth pattern is supported)",
    if (nPlatoon > 1) "{.val {nPlatoon}} platoons (only one platoon is supported)",
    if (nSettle > 1) "{.val {nSettle}} settlement events (only one settlement event is supported)"
  )
  if (!length(Unsupported))
    return(invisible(TRUE))

  cli::cli_abort(c(
    "This SS3 model structure is not currently supported by {.fn ImportSS}:",
    stats::setNames(Unsupported, rep("x", length(Unsupported)))
  ), call = NULL)
}

.ProcessSSStockName <- function(StockName, nStock) {
  if (is.null(StockName)) {
    if (nStock == 1) {
      StockName <- "Combined Sex"
    } else if (nStock == 2) {
      StockName <- c("Female", "Male")
    } else {
      cli::cli_abort("`nStock` should be {.val {1} or {2}}")
    }
  }

  if (length(StockName) != nStock) {
    cli::cli_abort("`StockName` ({.val {StockName}}) should be length `nStock` ({.val {nStock}})")
  }
  StockName
}

# SS3 fleet number and name of each fishing fleet, in SS3 fleet order
.SSFishFleets <- function(replist) {
  SS <- which(replist$IsFishFleet)
  SSName <- if (!is.null(replist$FleetNames)) replist$FleetNames[SS] else unique(replist$catch$Fleet_Name)
  data.frame(SS = SS, SSName = SSName)
}

.ProcessSSFleetNames <- function(FleetNames, SSFleetNames) {
  nFleet <- length(SSFleetNames)
  if (is.null(FleetNames)) {
    FleetNames <- SSFleetNames
  }

  if (length(FleetNames) != nFleet) {
    cli::cli_abort("`FleetNames` should be length `nFleet`: {.val {nFleet}}")
  }

  FleetNames
}


## --- Stock ----


.SS2Ages <- function(st, RepList, YearsList) {
  Ages(
    MaxAge = .CalcSSMaxAgeClass(RepList[[1]], YearsList),
    MinAge = .CalcSSMinAgeClass(RepList[[1]], YearsList),
    Units  = CalcTSUnits(RepList[[1]]$nseasons)
  )
}


.GetSSAgeClasses <- function(replist) {
  AgeClasses <- suppressWarnings(as.numeric(colnames(replist$natage)))
  AgeClasses <- AgeClasses[!is.na(AgeClasses)]
  AgeClasses[AgeClasses >= .GetSSSettleAge(replist)]
}

# youngest settlement age (years); SS3 age classes below it are always empty
.GetSSSettleAge <- function(replist) {
  SettleAge <- replist$recruitment_dist$recruit_dist$Age
  if (!length(SettleAge))
    return(0)
  floor(min(as.numeric(SettleAge)))
}

.GetSSLengthClasses <- function(replist) {
  if (!is.na(replist$lbinspop[1]))
    return(replist$lbinspop) # lower bounds
  replist$biology$Len_lo[replist$biology$GP == 1]
}

.CalcSSMaxAgeClass <- function(replist, YearsList) {
  AgeClasses <- .GetSSAgeClasses(replist)
  TimeUnits <- YearsList$TimeUnits
  maxAgeYear <- max(AgeClasses)
  validTimeUnits <- c("year", "half-year", "quarter", "month", "week", "day")
  if (TimeUnits == "year") {
    return(maxAgeYear)
  } else if (TimeUnits == "half-year") {
    return(maxAgeYear + 1 / 2)
  } else if (TimeUnits == "quarter") {
    return((maxAgeYear + 3 / 4) * 4)
  } else if (TimeUnits == "month") {
    return((maxAgeYear + 11 / 12))
  } else if (TimeUnits == "week") {
    return((maxAgeYear + 51 / 52))
  } else if (TimeUnits == "day") {
    return((maxAgeYear + 364 / 365))
  } else {
    cli::cli_abort("`TimeUnits` must be one of: {.val {validTimeUnits}}")
  }
}

.CalcSSMinAgeClass <- function(replist, YearsList) {
  AgeClasses <- .GetSSAgeClasses(replist)
  TimeUnits <- YearsList$TimeUnits
  if (TimeUnits == "year") {
    return(min(AgeClasses))
  }

  birthseas <- .GetSSBirthSeas(replist)
  if (birthseas == 1) {
    return(min(AgeClasses))
  }

  MaxAge <- .CalcSSMaxAgeClass(replist, YearsList)
  Ages   <- seq(min(AgeClasses), by = 1 / YearsList$Seasons, to = MaxAge)
  Ages[birthseas] * YearsList$Seasons
}

.GetSSLengthAtAge <- function(st, replist, YearsList) {
  
  Age_Beg <- Len_Beg <- NULL # CRAN 
  
  YearsHist <- YearsList$YearsHist
  endgrowth <- dplyr::filter(replist$endgrowth, Sex == st)

  endgrowth |>
    dplyr::select(Age = Age_Beg, Value = Len_Beg) |>
    dplyr::mutate(Year = YearsHist[1]) |>
    dplyr::arrange(Age, Year) |>
    dplyr::select(Age, Year, Value) |>
    DF2Array()
}

.GetSSLengthCVAtAge <- function(st, replist, YearsList) {
  
  Age_Beg <- SD_Beg <- NULL # CRAN
  
  YearsHist <- YearsList$YearsHist
  dplyr::filter(replist$endgrowth, Sex == st) |>
    dplyr::select(Age = Age_Beg, SD_Beg, Len_Beg) |>
    dplyr::mutate(Year = YearsHist[1], Value = SD_Beg / Len_Beg) |>
    dplyr::arrange(Age, Year) |>
    dplyr::select(Age, Year, Value) |>
    dplyr::mutate(Value=ifelse(is.finite(Value), Value, 0)) |>
    DF2Array()
}

.SS2Length <- function(st, RepList, YearsList, Ages, Units = "cm") {
  Length <- Length(Pars = list())
  Length@Units <- Units

  Length@MeanAtAge <- purrr::map(RepList, \(replist) {
    .GetSSLengthAtAge(st, replist, YearsList)
  }) |>
    List2Array("Sim", pos = 1) |>
    .ArraySubsetAge(Ages = Ages@Classes) |>
    ReduceDims()

  Length@CVatAge <- purrr::map(RepList, \(replist) {
    .GetSSLengthCVAtAge(st, replist, YearsList)
  }) |>
    List2Array("Sim", pos = 1) |>
    .ArraySubsetAge(Ages = Ages@Classes) |>
    ReduceDims()

  # ASK
  AgeClasses <- Ages@Classes
  Length@Classes <- .GetSSLengthClasses(RepList[[1]])

  ALK <- purrr::map(RepList, \(replist) .GetSSALK(
    st, replist,
    AgeClasses,
    Length@Classes,
    YearsList
  )) |>
    List2Array("Sim", pos = 1) |>
    AddDimension("Year", YearsList$YearsHist[1], 4)
  
  Length@ALK <- ALK

  if (length(AgeClasses) != dim(Length@MeanAtAge)[2]) {
    cli::cli_abort(c(
      "x" = "Number of age-classes for `Length@MeanAtAge` does not match `Ages@Classes`",
      "i" = "`Length@MeanAtAge` has {.val {dim(Length@MeanAtAge)[2]}} age classes",
      "i" = "`Ages@Classes` has {.val {length(Ages@Classes)}} age classes"
    ))
  }
  # TODO - add parameters and models
  # https://nmfs-ost.github.io/ss3-doc/SS330_User_Manual_release.html#Growth
  Length
}

.GetSSLengthWeightPars <- function(st, replist) {
  c(
    Alpha = replist$Growth_Parameters[st, ]$WtLen1,
    Beta = replist$Growth_Parameters[st, ]$WtLen2
  )
}

.GetSSWeightAtLength <- function(st, replist, YearsList, LengthClasses) {
  LWPars     <- .GetSSLengthWeightPars(st, replist)
  MidClasses <- .ClassMidpoints(LengthClasses)
  Value      <- WeightatLength(MidClasses, Alpha = LWPars[["Alpha"]], Beta = LWPars[["Beta"]])
  array(Value, dim = c(length(LengthClasses), 1),
       dimnames = list(Class = LengthClasses, Year = YearsList$YearsHist[1]))
}

# empirical weight-at-age (wtatage.ss) for SS3 fleet `fleet` (0 population,
# -2 spawning output, > 0 fleet catch); NULL when not used or not reported
.GetSSWtAtAge <- function(st, replist, YearsList, fleet, Ages) {
  wtatage <- replist[["wtatage"]]
  if (!isTRUE(replist[["wtatage_switch"]]) || is.null(wtatage) || YearsList$Seasons != 1)
    return(NULL)
  rows <- wtatage[wtatage$fleet == fleet & wtatage$sex == st & wtatage$seas == 1, , drop = FALSE]
  if (!nrow(rows))
    return(NULL)
  rows <- rows[order(abs(rows$year)), , drop = FALSE]
  YearsHist <- YearsList$YearsHist
  # SS3 carries the latest earlier row forward to years without one
  ind <- pmax(findInterval(YearsHist, abs(rows$year)), 1)
  Value <- t(as.matrix(rows[ind, as.character(Ages@Classes), drop = FALSE]))
  array(as.numeric(Value), dim = dim(Value),
        dimnames = list(Age = Ages@Classes, Year = YearsHist))
}

.GetSSWeightAtAge <- function(st, replist, YearsList, Ages) {

  Age_Beg <- NULL

  WtAtAge <- .GetSSWtAtAge(st, replist, YearsList, 0, Ages)
  if (!is.null(WtAtAge))
    return(WtAtAge)

  if (!is.null(replist$mean_body_wt)) {
    cli::cli_abort("`replist$mean_body_wt` not currently supported.")
    # TODO - update
    # Wt_age_df <- replist$mean_body_wt[replist$mean_body_wt$Morph == st, ]
    # Wt_age_df <- Wt_age_df[findInterval(mainyrs, Wt_age_df$Yr), ]
    # Wt_age <- do.call(rbind, lapply(0:n_age, function(x) parse(text = paste0("Wt_age_df$`", x, "`")) %>% eval()))
    # if(ncol(Wt_age) == nyears - 1) Wt_age <- cbind(Wt_age, endgrowth$Wt_Beg[-1]
  }
  
  YearsHist <- YearsList$YearsHist
  dplyr::filter(replist$endgrowth, Sex == st) |>
    dplyr::select(Age = Age_Beg, Value = Wt_Beg) |>
    dplyr::mutate(Year = YearsHist[1]) |>
    dplyr::arrange(Age, Year) |>
    dplyr::select(Age, Year, Value) |>
    DF2Array()
}

.SS2Weight <- function(st, RepList, YearsList, Ages, Units = "kg") {
  Weight <- Weight()
  Weight@Units <- Units

  Weight@MeanAtAge <- purrr::map(RepList, \(replist) {
    .GetSSWeightAtAge(st, replist, YearsList, Ages)
  }) |>
    List2Array("Sim", pos = 1) |>
    .ArraySubsetAge(Ages = Ages@Classes) |>
    ReduceDims()

  if (Ages@Classes |> length() != dim(Weight@MeanAtAge)[2]) {
    cli::cli_abort(c(
      "x" = "Number of age-classes for `Weight@MeanAtAge` does not match `Ages@Classes`",
      "i" = "`Weight@MeanAtAge` has {.val {dim(Weight@MeanAtAge)[2]}} age classes",
      "i" = "`Ages@Classes` has {.val {length(Ages@Classes)}} age classes"
    ))
  }

  LengthClasses  <- .GetSSLengthClasses(RepList[[1]])
  Weight@Classes <- LengthClasses

  Weight@MeanAtLength <- purrr::map(RepList, \(replist) {
    .GetSSWeightAtLength(st, replist, YearsList, LengthClasses)
  }) |>
    List2Array("Sim", pos = 1) |>
    ReduceDims()

  Weight
}

.FillValues <- function(Value) {
  for (i in seq_along(Value)[-1]) {
    if (is.na(Value[i])) {
      Value[i] <- Value[i - 1]
    }
  }
  Value
}

.ConvertSSMSeasonal <- function(M_at_age, YearsList, Ages) {
  
  AgeAnnual <- NULL # CRAN check hacks
  
  # Convert to seasonal M
  if (YearsList$TimeUnits == "quarter") {
    M_at_ageDF <- Array2DF(M_at_age)
    M_at_ageDF$AgeAnnual <- M_at_ageDF$Age
    
    AgeClassesFull <- seq(0, to = max(Ages@Classes), by = 1 / 4)
    tempDF <- data.frame(
      Age = AgeClassesFull,
      Year = rep(unique(M_at_ageDF$Year), each = length(AgeClassesFull))
    )
    
    M_at_ageDF$Value <- M_at_ageDF$Value / YearsList$Seasons
    M_at_ageDF_seasonal <- dplyr::left_join(tempDF, M_at_ageDF,
                                            by = dplyr::join_by(Age, Year)
    ) |>
      dplyr::select(-AgeAnnual) |>
      dplyr::group_by(Year) |>
      dplyr::mutate(Value = .FillValues(Value)) |>
      dplyr::ungroup()
    return(DF2Array(M_at_ageDF_seasonal))
  } else {
    cli::cli_abort("Currently only 'year' and 'quarter' are supported for `TimeUnits`")
  }
}

.GetSSMAtAge <- function(st, replist, YearsList, Ages) {
  AgeClasses <- .GetSSAgeClasses(replist)
  
  if (!is.null(replist$Natural_Mortality)) {
    
    if (is.null(replist$Natural_Mortality$`Beg/Mid`))
      replist$Natural_Mortality$`Beg/Mid` <- 'B'
    
    if (is.null(replist$Natural_Mortality$Era))
      replist$Natural_Mortality$Era <- 'TIME'
    
    M_at_ageDF <- replist$Natural_Mortality |>
      dplyr::filter(Sex==st, 
                    `Beg/Mid`=='B',
                    Era == 'TIME')
    
    if (is.null(M_at_ageDF$Year)) {
      M_at_ageDF$Year <- M_at_ageDF$Yr
      M_at_ageDF$Yr <- NULL
    }
    
    M_at_age <- M_at_ageDF |>
      dplyr::select(dplyr::all_of(as.character(AgeClasses))) |>
      t()
    
    dimnames(M_at_age) <- list(
      Age = AgeClasses,
      Year = YearsList$YearsHist[seq_len(ncol(M_at_age))]
    )
    
    if (YearsList$TimeUnits == "year") 
      return(M_at_age)
    
    return(
      .ConvertSSMSeasonal(M_at_age, YearsList, Ages)
    )

  }
  
  M_at_ageDF <- replist$M_at_age |> dplyr::filter(Sex == st)
  if (is.null(M_at_ageDF$Year)) {
    M_at_ageDF$Year <- M_at_ageDF$Yr
  }
  Years <- unique(M_at_ageDF$Year)
  
  M_at_age <- M_at_ageDF |>
    dplyr::filter(Sex == st) |>
    dplyr::select(dplyr::all_of(as.character(AgeClasses))) |>
    t()
  
  dimnames(M_at_age) <- list(
    Age = AgeClasses,
    Year = Years
  )

  if (all(is.na(M_at_age[nrow(M_at_age), ]))) {
    endgrowth <- replist$endgrowth |> dplyr::filter(Sex == st)
    M_at_age[nrow(M_at_age), ] <- endgrowth$M[match(max(AgeClasses), endgrowth$Age_Beg)]
  }

  if (YearsList$TimeUnits == "year") {
    return(M_at_age)
  }
  .ConvertSSMSeasonal(M_at_age, YearsList, Ages)
}

.SS2NaturalMortality <- function(st, RepList, YearsList, Ages) {
  NaturalMortality <- NaturalMortality(Pars = list())
  NaturalMortality@MeanAtAge <- purrr::map(RepList, \(replist) {
    .GetSSMAtAge(st, replist, YearsList, Ages)
  }) |>
    List2Array("Sim", pos = 1) |>
    .ArraySubsetAge(Ages = Ages@Classes) |>
    ReduceDims()

  NaturalMortality
}

.GetSSMaturityAtAge <- function(st, replist, YearsList, Ages) {
  Age_Beg <- NULL # CRAN
  endgrowth <- replist$endgrowth |> dplyr::filter(Sex == st)
  seas <- unique(endgrowth$Seas)

  if (length(seas) > 1)
    return(.GetSSMaturityAtAgeSeasonal(st, replist, YearsList, Ages))

  endgrowth <- endgrowth[endgrowth$Age_Beg %in% Ages@Classes, ]
  Mat_age <- .SSMaturityValue(endgrowth, replist)
  array(Mat_age,
    dim = c(length(Ages@Classes), 1),
    dimnames = list(
      Age = Ages@Classes,
      Year = YearsList$YearsHist[1]
    )
  )
}

.GetSSMaturityAtAgeSeasonal <- function(st, replist, YearsList, Ages) {
  Age_Beg <- NULL # CRAN

  endgrowth <- replist$endgrowth |> dplyr::filter(Sex == st)

  q_ages <- Ages@Classes
  n_ages <- length(q_ages)

  if (nrow(endgrowth) == 0L) {
    return(array(0, dim = c(n_ages, 1L),
                 dimnames = list(Age = q_ages, Year = YearsList$YearsHist[1])))
  }

  YearsHist <- YearsList$YearsHist
  endgrowth |>
    dplyr::mutate(Value = .SSMaturityValue(endgrowth, replist)) |>
    dplyr::select(Age = Age_Beg, Value) |>
    dplyr::mutate(Year = YearsHist[1]) |>
    dplyr::arrange(Age, Year) |>
    dplyr::select(Age, Year, Value) |>
    DF2Array()
}

# Maturity options 4 and 5 read fecundity-at-age into Age_Mat (Len_Mat is a placeholder):
# knife-edge maturity at the first age with positive spawning output
.SSMaturityValue <- function(endgrowth, replist) {
  if (!isTRUE(replist$Maturity_option %in% c(4, 5)))
    return(abs(endgrowth$Len_Mat) * abs(endgrowth$Age_Mat))
  Fec <- endgrowth[["Mat*Fecund"]]
  if (is.null(Fec))
    Fec <- endgrowth$Age_Mat
  if (!any(Fec > 0))
    return(rep(0, nrow(endgrowth)))
  as.numeric(endgrowth$Age_Beg >= min(endgrowth$Age_Beg[Fec > 0]))
}

.SS2Maturity <- function(st, RepList, YearsList, Ages) {
  Maturity <- Maturity(Pars = list())
  Maturity@MeanAtAge <- purrr::map(RepList, \(replist) {
    .GetSSMaturityAtAge(st, replist, YearsList, Ages)
  }) |>
    List2Array("Sim", pos = 1) |>
    .ArraySubsetAge(Ages = Ages@Classes)
  Maturity
}

.GetSSFecundity <- function(st, replist, YearsList, Ages) {

  Age_Beg <- `Mat*Fecund` <- `Mat_F_wtatage` <- Wt_Beg <- Len_Mat <- Age_Mat <- NULL
  endgrowth <- replist$endgrowth |> dplyr::filter(Sex == st)
  seas <- unique(endgrowth$Seas)

  if (length(seas) > 1) {
    return(
      .GetSSFecunditySeasonal(st, replist, YearsList, Ages)
    )
  }

  # Mat*Fecund is the SS3 spawning output per fish in either units; Age_Mat can be a -1 placeholder
  WtAtAge <- .GetSSWtAtAge(st, replist, YearsList, -2, Ages)
  if (!is.null(WtAtAge))
    return(WtAtAge)

  endgrowth <- replist$endgrowth |> dplyr::filter(Morph == 1, Sex == st, Age_Beg %in% Ages@Classes)
  if (!is.null(endgrowth[["Mat*Fecund"]])) {
    fec_age <- endgrowth |> dplyr::mutate(Fecundity = `Mat*Fecund`)
  } else if (!is.null(endgrowth$Mat_F_wtatage)) {
    fec_age <- endgrowth |> dplyr::mutate(Fecundity = Mat_F_wtatage)
  } else {
    fec_age <- endgrowth |> dplyr::mutate(Fecundity = Wt_Beg * abs(Len_Mat) * abs(Age_Mat))
  }

  array(fec_age$Fecundity,
    dim = c(length(Ages@Classes), 1),
    dimnames = list(
      Age = Ages@Classes,
      Year = YearsList$YearsHist[1]
    )
  )
}

.GetSSFecunditySeasonal <- function(st, replist, YearsList, Ages) {

  Age_Beg <- `Mat*Fecund` <- Mat_F_wtatage <- Wt_Beg <- Len_Mat <- Age_Mat <- Value <- NULL

  endgrowth <- replist$endgrowth |> dplyr::filter(Morph == 1, Sex == st)

  q_ages <- Ages@Classes
  n_ages <- length(q_ages)

  # For Sex > 1, Morph == 1 rows may not exist; return zeros (e.g. males)
  if (nrow(endgrowth) == 0L) {
    return(array(0, dim = c(n_ages, 1L),
                 dimnames = list(Age = q_ages, Year = YearsList$YearsHist[1])))
  }

  if (!is.null(endgrowth[["Mat*Fecund"]])) {
    endgrowth <- endgrowth |> dplyr::mutate(Value = `Mat*Fecund`)
  } else if (!is.null(endgrowth$Mat_F_wtatage)) {
    endgrowth <- endgrowth |> dplyr::mutate(Value = Mat_F_wtatage)
  } else {
    endgrowth <- endgrowth |> dplyr::mutate(Value = Wt_Beg * abs(Len_Mat) * abs(Age_Mat))
  }

  YearsHist <- YearsList$YearsHist
  endgrowth |>
    dplyr::select(Age = Age_Beg, Value) |>
    dplyr::mutate(Year = YearsHist[1]) |>
    dplyr::arrange(Age, Year) |>
    dplyr::select(Age, Year, Value) |>
    DF2Array()
}

.SSFecundityUnits <- function(replist, WeightUnits = 'kg') {
  if (identical(replist$SpawnOutputUnits, 'biomass')) WeightUnits else Fecundity()@Units
}

.SS2Fecundity <- function(st, RepList, YearsList, Ages) {
  # TODO import model and parameters from SS output
  # replist$FecPar1
  # replist$FecPar1name
  # replist$FecPar2
  # replist$FecType
  # replist$Fecundity_option
  # can do the same with maturity

  Fecundity <- Fecundity(Pars = list())
  Fecundity@MeanAtAge <- purrr::map(RepList, \(replist) {
    .GetSSFecundity(st, replist, YearsList, Ages)
  }) |>
    List2Array("Sim", pos = 1) |>
    .ArraySubsetAge(Ages = Ages@Classes)
  
  if (all(is.na(Fecundity@MeanAtAge)))
    return(Fecundity())
  Fecundity
}

.SS2InitialAtAge <- function(st, RepList, YearsList, Stock) {
  Ratio <- purrr::map(RepList, \(replist)
  .GetSSInitNumberRatio(replist, YearsList, Stock@Ages, st)) |>
    List2Array("Sim", pos = 1)
  InitialAtAge <- Ratio / Stock@SRR@RecDevInit
  if (all(InitialAtAge == 1))
    return(NULL)
  InitialAtAge
}

.SS2Depletion <- function(st, RepList, YearsList) {
  Depletion <- Depletion(Reference = "SB0")

  SB0 <- purrr::map(RepList, \(replist) {
    replist$timeseries |>
      dplyr::filter(Era == "VIRG") |>
      getElement("SpawnBio") |>
      sum(na.rm = TRUE)
  }) |> unlist()

  SB1 <- purrr::map(RepList, \(replist) {
    replist$timeseries |>
      dplyr::filter(Yr == YearsList$YearsHist[1]) |>
      getElement("SpawnBio") |>
      sum(na.rm = TRUE)
  }) |> unlist()

  if (!all(round(SB1 / SB0, 2) == 1)) {
    Depletion@Initial <- SB1 / SB0
  }

  # Don't populate Depletion Final or else it will optimize for q
  # if (st==1) {
  #   SBCurr <- purrr::map(RepList, \(replist) {
  #     replist$timeseries |>
  #       dplyr::filter(Yr == max(mainyrs)) |>
  #       getElement("SpawnBio") |>
  #       sum(na.rm = TRUE)
  #   }) |> unlist()
  #
  #   Depletion@Final <- SBCurr/SB0
  # }

  Depletion
}

.GetSSSRRPars <- function(replist) {
  mainyrs <- NULL  # CRAN
  # SRR Model and Parameters
  if (replist$SRRtype == 3 || replist$SRRtype == 6) { # Beverton-Holt SR
    par <- replist$parameters[grepl("steep", rownames(replist$parameters)), ]
    h_out <- par$Value
    h_out[h_out < 0.2] <- 0.2
    h_out[h_out > 0.999] <- 0.999
    return(list(h = h_out))
  } else if (replist$SRRtype == 2) {
    par <- replist$parameters[grepl("SR_Ricker", rownames(replist$parameters)), ]
    h_out <- 0.2 * exp(0.8 * par$Value)
    return(list(hR = h_out))
  } else if (replist$SRRtype == 7) {
    Value <- \(label) replist$parameters$Value[replist$parameters$Label == label]
    return(list(zfrac = Value("SR_surv_zfrac"), Beta = Value("SR_surv_Beta")))
  } else {
    mainyrs <- replist$startyr:replist$endyr
    if (length(replist$SRRtype) && nchar(replist$SRRtype)<=1) {
      cli::cli_alert_warning(
        "`replist$SRRtype` is empty. Assuming {.val Beverton-Holt SRR}"
      )
    } else {
      cli::cli_alert_warning(
      "`replist$SRRtype` ({replist$SRRtype}) is not supported. Assuming {.val Beverton-Holt SRR}"
      )
    }
    
    if (packageVersion("r4ss") == "1.24") {
      SR_ind <- match(mainyrs, replist$recruit$year)
      SSB <- replist$recruit$spawn_bio[SR_ind]
      SSB0 <- replist$derived_quants[replist$derived_quants$LABEL == "SPB_Virgin", 2]
    } else {
      SR_ind <- match(mainyrs, replist$recruit$Yr)
      SSB <- replist$recruit$SpawnBio[SR_ind]
      SSB0 <- replist$derived_quants[replist$derived_quants$Label == "SSB_Virgin", 2]
    }
    R0 <- exp(replist$parameters$Value[replist$parameters$Label == "SR_LN(R0)"])
    rec <- replist$recruit$pred_recr[SR_ind] # recruits to age 0
    
    SpR0 <- SSB0 / (R0) #  * ifelse(season_as_years, nseas, 1))
    SRrel <- 1
    h_out <- SRopt(1, SSB, rec, SpR0, plot = FALSE, type = ifelse(SRrel == 1, "BH", "Ricker"))
    h_out[h_out < 0.2] <- 0.2
    h_out[h_out > 0.999] <- 0.999
    return(list(h = h_out))
  }
}

.GetSSInitNumberRatio <- function(replist, YearsList, Ages, st) {
  
  N1 <- N0 <- Deviation <- NULL # CRAN
  
  SSAgeClasses <- .GetSSAgeClasses(replist)
  YearsHist <- YearsList$YearsHist
  Virg <- replist$natage |>
    dplyr::filter(Era == "VIRG", `Beg/Mid` == "B", Seas == 1, Sex == st) |>
    dplyr::select(as.character(SSAgeClasses), Sex) |>
    tidyr::pivot_longer(as.character(SSAgeClasses),
      names_to = "Age", values_to = "N0"
    )

  Init <- replist$natage |>
    dplyr::filter(Yr == min(YearsHist), `Beg/Mid` == "B", Seas == 1, Sex == st) |>
    dplyr::select(as.character(SSAgeClasses), Sex) |>
    tidyr::pivot_longer(as.character(SSAgeClasses),
      names_to = "Age", values_to = "N1"
    )

  Deviations <- dplyr::left_join(Virg, Init, by = dplyr::join_by(Sex, Age)) |>
    dplyr::mutate(Deviation = N1 / N0) |>
    dplyr::mutate(
      Value = ifelse(is.finite(Deviation), Deviation, 1),
      Age = as.numeric(Age)
    ) |>
    dplyr::select(Age, Value) |>
    dplyr::arrange(Age)

  .SSAgeToAgeClasses(Deviations$Value, replist, Ages)
}

.GetSSRecDevsEarly <- function(replist, YearsList, Ages) {
  SSAgeClasses <- .GetSSAgeClasses(replist)
  dev <- rep(1, length(SSAgeClasses))

  rec <- replist$recruit
  if (all(c("Yr", "era", "pred_recr", "exp_recr") %in% names(rec))) {
    init <- rec[rec$era == "Init_age", , drop = FALSE]
    ind <- match(min(YearsList$YearsHist) - init$Yr, SSAgeClasses)
    val <- init$pred_recr / init$exp_recr
    ok <- !is.na(ind) & is.finite(val)
    dev[ind[ok]] <- val[ok]
  }

  .SSAgeToAgeClasses(dev * .GetSSInitRecruitScale(replist), replist, Ages)
}

.GetSSInitRecruitScale <- function(replist) {
  db <- replist$Dynamic_Bzero
  if (is.null(db) || !all(c("Era", "SSB_nofishing") %in% names(db)))
    return(1)
  scale <- sum(db$SSB_nofishing[db$Era == "INIT"]) /
    sum(db$SSB_nofishing[db$Era == "VIRG"])
  if (length(scale) != 1 || !is.finite(scale) || scale <= 0)
    return(1)
  scale
}

.SSAgeToAgeClasses <- function(x, replist, Ages) {
  FullAgeClasses <- seq(min(.GetSSAgeClasses(replist)), by = 1 / CalcSeasons(Ages@Units), to = max(Ages@Classes))
  array(rep(x, each = replist$nseasons),
    dim = length(FullAgeClasses),
    dimnames = list(Age = FullAgeClasses)
  ) |>
    .ArraySubsetAge(Ages@Classes[-1])
}

.GetSSRecDevsRaw <- function(replist, YearsList, Ages) {
  YearsHist <- YearsList$YearsHist
  recruit   <- replist$recruit
  # SS3 keys deviations by spawn year; the OM by the year recruits first appear
  SettleAge <- .GetSSSettleAge(replist)

  Rec_main <- recruit[recruit$Yr %in% (YearsHist - SettleAge), ]

  dev <- Rec_main$pred_recr / Rec_main$exp_recr
  dev <- array(dev,
    dim = length(dev),
    dimnames = list(Year = YearsHist[match(Rec_main$Yr + SettleAge, YearsHist)])
  )

  # The OM sets the recruitment of the initial time steps (the first, and the
  # next `RecLag - 1` for seasonal models; see .CalcDynamicInitial()) to
  # R0 * RecDevHist, not to the SRR prediction at initial spawning biomass as
  # SS3 does. Where the first-year births fall in those time steps, express
  # the first deviation relative to virgin R0 so first-year recruitment equals
  # SS3's pred_recr when the model starts from a fished state (exp_recr != R0).
  # Later births (seasonal models with a birth season after the lag) come from
  # the SRR, so the deviation stays relative to exp_recr.
  # R0_virgin: total recruitment across all sexes at virgin unfished state.
  # Sum over sexes (Sex dimension) to match pred_recr which is sex-combined.
  if (is.null(replist$natage) || !.SSFirstBirthsFromR0(replist))
    return(dev)
  AgeClasses <- .GetSSAgeClasses(replist)
  birthseas  <- .GetSSBirthSeas(replist)
  R0_virgin  <- dplyr::filter(
      replist$natage,
      `Beg/Mid` == "B",
      Era == "VIRG",
      Seas == birthseas
    ) |>
    tidyr::pivot_longer(as.character(AgeClasses),
      names_to  = "Age",
      values_to = "Number"
    ) |>
    dplyr::mutate(Age = as.numeric(Age)) |>
    dplyr::filter(Age == min(Age)) |>
    dplyr::summarise(Number = sum(Number)) |>
    dplyr::pull(Number)

  if (length(R0_virgin) > 0 && is.finite(R0_virgin[1]) && R0_virgin[1] > 0) {
    dev[1] <- Rec_main$pred_recr[1] / R0_virgin[1]
  }

  dev
}

# SS3's recruitment bias-adjustment ramp (Methot & Taylor 2011) identifies
# which years are fully informed by data ("plateau": full bias
# adjustment) versus ramping up/down toward a deterministic S-R prediction
# because the model doesn't yet (or no longer) has enough age/length
# composition data to estimate that year's deviation independently. 
#
# Returns the plateau years (for AC/SD estimation) and the trailing years
# within `YearsHist` that fall after the plateau (to be generated rather
# than trusted as fitted values, the same way projection years are).
.GetSSPlateauYears <- function(replist, YearsHist) {
  rec <- replist$recruit
  if (is.null(rec) || !"biasadjuster" %in% names(rec))
    return(list(plateau = YearsHist, trailing_unsupported = integer(0)))

  maxBA <- suppressWarnings(max(rec$biasadjuster, na.rm = TRUE))
  if (!is.finite(maxBA) || maxBA <= 0)
    return(list(plateau = YearsHist, trailing_unsupported = integer(0)))

  bp <- replist$breakpoints_for_bias_adjustment_ramp
  if (!is.null(bp) && nrow(bp) >= 1) {
    bpYears    <- suppressWarnings(as.numeric(unlist(bp[1, ])))
    # some r4ss versions read the row label into the first column, shifting the names
    Shifted    <- is.na(bpYears[1])
    first_full <- ceiling(if (Shifted) bpYears[3] else as.numeric(bp$first_yr_full[1]))
    last_full  <- floor(if (Shifted) bpYears[4] else as.numeric(bp$last_yr_full[1]))
  } else {
    onPlateau  <- !is.na(rec$biasadjuster) & rec$biasadjuster >= 0.99 * maxBA
    plateauYrs <- rec$Yr[onPlateau]
    first_full <- min(plateauYrs)
    last_full  <- max(plateauYrs)
  }

  list(plateau = YearsHist[YearsHist >= first_full & YearsHist <= last_full],
       trailing_unsupported = YearsHist[YearsHist > last_full])
}

# Estimated rec-dev parameters (value, SE) by era and year
.GetSSRecDevPars <- function(replist) {
  pars <- replist$parameters
  if (is.null(pars) || !all(c("Label", "Value") %in% names(pars)))
    return(data.frame(Era = character(0), Yr = numeric(0), Value = numeric(0), SE = numeric(0)))
  pars <- pars[grepl("^(Early|Main|Late)_RecrDev_[0-9]+$", pars$Label), , drop = FALSE]
  SE <- if ("Parm_StDev" %in% names(pars)) suppressWarnings(as.numeric(pars$Parm_StDev)) else rep(NA_real_, nrow(pars))
  data.frame(Era   = sub("_RecrDev_[0-9]+$", "", pars$Label),
             Yr    = as.numeric(sub("^.*_RecrDev_", "", pars$Label)),
             Value = as.numeric(pars$Value),
             SE    = SE)
}

# SD of log rec devs sqrt(var + mean SE^2) (Methot & Taylor 2011) from Main-era devs; AC from plateau years
.GetSSRecDevStats <- function(replist, YearsList, Ages) {
  dev     <- .GetSSRecDevsRaw(replist, YearsList, Ages)
  AnnualYearsHist <- unique(floor(YearsList$YearsHist))
  plateau <- .GetSSPlateauYears(replist, AnnualYearsHist)$plateau

  logdev <- log(dev[as.character(plateau + .GetSSSettleAge(replist))])
  logdev <- logdev[is.finite(logdev)]
  AC <- if (length(logdev) < 2) 0 else stats::acf(logdev, lag.max = 1, plot = FALSE)$acf[2]

  NoSD <- list(SD = NA_real_, AC = AC, Method = "Input")

  pars <- .GetSSRecDevPars(replist)
  pars <- pars[pars$Yr %in% AnnualYearsHist & is.finite(pars$Value), , drop = FALSE]
  use <- pars[pars$Era == "Main", , drop = FALSE]
  if (nrow(use) < 2)
    use <- pars[pars$Yr %in% plateau & !duplicated(pars$Yr), , drop = FALSE]
  if (nrow(use) < 2)
    return(NoSD)

  if (all(is.finite(use$SE)))
    return(list(SD = sqrt(stats::var(use$Value) + mean(use$SE^2)), AC = AC, Method = "SE"))

  # bias adjustment b = 1 - SE^2/sigma_R^2
  sigmaR <- as.numeric(replist$sigma_R_in)[1]
  b <- replist$recruit$biasadjuster[match(use$Yr, replist$recruit$Yr)]
  if (!length(sigmaR) || !is.finite(sigmaR) || is.null(b) || any(!is.finite(b)) || max(b) <= 0)
    return(NoSD)

  SE2 <- sigmaR^2 * pmax(0, 1 - pmin(b, 1))
  list(SD = sqrt(stats::var(use$Value) + mean(SE2)), AC = AC, Method = "BiasAdj")
}

.GetSSRecDevs <- function(replist, YearsList, Ages) {
  YearsHist <- YearsList$YearsHist
  Seasons   <- YearsList$Seasons
  dev <- .GetSSRecDevsRaw(replist, YearsList, Ages)

  AnnualYearsHist <- unique(floor(YearsHist))
  trailing <- .GetSSPlateauYears(replist, AnnualYearsHist)$trailing_unsupported
  trailing <- intersect(trailing + .GetSSSettleAge(replist), AnnualYearsHist)
  if (length(trailing)) dev[as.character(trailing)] <- NA_real_

  if (Seasons == 1)
    return(dev)

  # expand for seasons
  dev <- rep(dev, each = Seasons)
  array(dev,
    dim = length(dev),
    dimnames = list(Year = YearsHist)
  )
}

# Seasonal models: SpawnLag, the time steps between SSB evaluation
# (spawn_month) and the first appearance of recruits (birthseas). NULL when it
# equals the lag implied by min(Ages@Classes), `birthseas - 1`
# (which(seq(0, by = 1/Seasons, to = MaxAge) == min(Classes)) - 1), or the
# spawning month is not available.
.GetSSSpawnLag <- function(replist) {
  Seasons <- replist$nseasons
  if (is.null(Seasons) || Seasons <= 1 || is.null(replist$Spawn_month))
    return(NULL)
  spawn_season <- ceiling(replist$Spawn_month / (12 / Seasons))
  birthseas    <- .GetSSBirthSeas(replist)
  computed_lag <- (birthseas - spawn_season) %% Seasons
  if (computed_lag != birthseas - 1L) computed_lag else NULL
}

# Do the first-year births fall in the initial time steps, where the OM sets
# recruitment to R0 * RecDevHist (the first time step and the next RecLag - 1)?
# Otherwise they come from the SRR.
.SSFirstBirthsFromR0 <- function(replist) {
  Seasons <- replist$nseasons
  if (is.null(Seasons) || Seasons <= 1) return(TRUE)
  birthseas <- .GetSSBirthSeas(replist)
  RecLag <- .GetSSSpawnLag(replist) %||% (birthseas - 1L)
  birthseas == 1L || birthseas <= RecLag
}

.GetSSBirthSeas <- function(replist) {
  # birthseas can be a vector (e.g. c(2,3) for NPSWO) but represents a single
  # shared spawning event; using the last (latest) season as the birth season.
  if (is.null(replist$birthseas)) return(1L)
  max(replist$birthseas)
}

.GetSSR0 <- function(st, replist, YearsList) {
  
  Number <- NULL # cran checks
  
  AgeClasses <- .GetSSAgeClasses(replist)
  birthseas <- .GetSSBirthSeas(replist)

  R0 <- dplyr::filter(
    replist$natage, Sex == st,
    `Beg/Mid` == "B",
    Era == "VIRG",
    Seas == birthseas
  ) |>
    tidyr::pivot_longer(as.character(AgeClasses),
      names_to = "Age",
      values_to = "Number"
    ) |>
    dplyr::mutate(Age = as.numeric(Age)) |>
    dplyr::filter(Age == min(Age)) |>
    dplyr::pull(Number)

  nSeas <- replist$natage$Seas |>
    unique() |>
    length()
  if (length(R0) != nSeas) {
    R0Vec <- rep(0, nSeas)
    R0Vec[birthseas] <- R0
    R0 <- R0Vec
  }


  YearsAll <- c(YearsList$YearsHist, YearsList$YearsProj)
  R0 <- rep(R0, length(YearsAll))
  R0 <- R0[seq_along(YearsAll)]

  array(R0, length(R0), dimnames = list(Year = YearsAll))
}

# fraction of the spawning season elapsed at spawning; r4ss leaves
# Spawn_timing_in_season NA for recent SS3 versions
.GetSSSpawnTimeFrac <- function(replist) {
  Frac <- replist$Spawn_timing_in_season
  if (length(Frac) && !is.na(Frac[1]))
    return(Frac[1])
  Month <- replist$Spawn_month
  if (!length(Month) || is.na(Month[1]))
    return(0)
  Seasons   <- replist$nseasons %||% 1
  SpawnSeas <- replist$spawnseas %||% 1
  (Month[1] - 1) / 12 * Seasons - (SpawnSeas[1] - 1)
}

.SS2SRR <- function(st, RepList, YearsList, Ages, nSim, R0Units = 1000) {
  RecDevStats <- purrr::map(RepList, \(replist) .GetSSRecDevStats(replist, YearsList, Ages))
  SD <- purrr::map_dbl(RecDevStats, "SD")
  AC <- purrr::map_dbl(RecDevStats, "AC")

  Method <- purrr::map_chr(RecDevStats, "Method")
  if (st == 1 && any(Method != "SE")) {
    Runs <- purrr::imap_chr(RepList, \(replist, i)
      if (is.null(replist$inputs$dir)) paste("run", i) else basename(replist$inputs$dir))
    BiasAdj <- Runs[Method == "BiasAdj"]
    Input <- Runs[Method == "Input"]
    Msg <- "Recruitment deviation SEs not available for some SS3 runs. {.code SRR@SD} is calculated from:"
    if (length(BiasAdj))
      Msg <- c(Msg, "*" = "SE^2 = sigma_R_in^2 * (1 - biasadjuster) for {.val {BiasAdj}}")
    if (length(Input))
      Msg <- c(Msg, "*" = "{.code sigma_R_in} for {.val {Input}}")
    cli::cli_warn(Msg)
  }

  # Input sigma_R where SD could not be calculated
  SDPrior <- purrr::map(RepList, \(replist) replist$sigma_R_in) |>
    unlist() |>
    as.numeric()
  SD[!is.finite(SD)] <- SDPrior[!is.finite(SD)]
  AC[!is.finite(AC)] <- 0

  R0 <- purrr::map(RepList, \(replist) .GetSSR0(st, replist, YearsList)) |>
    List2Array("Sim", pos = 1)

  Seasons <- YearsList$Seasons
  SpawnTimeFrac <- .GetSSSpawnTimeFrac(RepList[[1]])

  spawn_lag <- if (Seasons > 1) .GetSSSpawnLag(RepList[[1]]) else NULL

  SRR <- SRR(SD = SD, R0 = R0, SpawnTimeFrac = SpawnTimeFrac, SpawnLag = spawn_lag, Units = R0Units)

  Pars <- purrr::map(RepList, \(replist) .GetSSSRRPars(replist))
  SRR@Pars <- purrr::map(purrr::set_names(names(Pars[[1]])), \(nm) purrr::map_dbl(Pars, nm))

  SRR@RecDevInit <- purrr::map(RepList, \(replist)
  .GetSSRecDevsEarly(replist, YearsList, Ages)) |>
    List2Array("Sim", pos = 1)

  SRR@RecDevHist <- purrr::map(RepList, \(replist)
  .GetSSRecDevs(replist, YearsList, Ages)) |>
    List2Array("Sim", pos = 1)

  SRR@AC <- AC

  if (st == 2) {
    SRR@SPFrom <- 1
  }

  SRR
}


## Hermaphroditism ----

# SS3 hermaphroditism settings from `echoinput.sso`: `Option` (0 none, 1
# female to male, -1 male to female), `Season` (-1 all seasons), and `MaleSPB`
# (1 = males included in spawning biomass). NULL if the file is not available.
.ReadSSHermSettings <- function(replist) {
  dir <- replist$inputs$dir
  if (is.null(dir)) return(NULL)
  file <- file.path(dir, 'echoinput.sso')
  if (!file.exists(file)) return(NULL)
  Lines <- readLines(file, warn = FALSE)
  Value <- function(pattern) {
    line <- grep(pattern, Lines, value = TRUE)[1]
    if (is.na(line)) return(NA_real_)
    suppressWarnings(as.numeric(strsplit(trimws(line), '\\s+')[[1]][1]))
  }
  Out <- list(Option  = Value('Hermaphro_Option'),
              Season  = Value('Hermaphro_season'),
              MaleSPB = Value('Hermaphro_maleSPB'))
  if (is.na(Out$Option)) return(NULL)
  Out
}

# Spawning biomass with or without males: the candidate closer to the SS3
# virgin spawning biomass, with male numbers weighted by female fecundity
.InferSSHermMaleSPB <- function(replist) {
  Ages <- as.character(.GetSSAgeClasses(replist))
  Virg <- dplyr::filter(replist$natage, Era == 'VIRG', `Beg/Mid` == 'B', Seas == 1)
  NF <- colSums(Virg[Virg$Sex == 1, Ages, drop = FALSE])
  NM <- colSums(Virg[Virg$Sex == 2, Ages, drop = FALSE])
  eg  <- replist$endgrowth[replist$endgrowth$Sex == 1, ]
  Fec <- eg$`Mat*Fecund`[match(as.numeric(Ages), eg$Real_Age)]
  Fec[!is.finite(Fec)] <- 0
  SB0 <- sum(replist$timeseries$SpawnBio[replist$timeseries$Era == 'VIRG'], na.rm = TRUE)
  Female <- sum(NF * Fec)
  Both   <- sum((NF + NM) * Fec)
  as.numeric(abs(Both - SB0) < abs(Female - SB0))
}

# fraction remaining in the `From` sex by age (SS3 `Herma_Cum`)
.GetSSHermFrac <- function(replist, FromSex, Ages) {
  eg <- replist$endgrowth
  if (is.null(eg[['Herma_Cum']]))
    cli::cli_abort("SS3 report has no {.field Herma_Cum} column in the biology table; cannot import hermaphroditism.",
                   call = NULL)
  eg <- eg[eg$Sex == FromSex & eg$Morph == min(eg$Morph[eg$Sex == FromSex]), ]
  Cum <- eg$Herma_Cum[match(Ages@Classes, eg$Real_Age)]
  if (anyNA(Cum))
    cli::cli_abort("SS3 {.field Herma_Cum} is missing for some age classes.", call = NULL)
  Frac <- Cum / Cum[1]
  array(pmin(pmax(Frac, 0), 1), dim = length(Frac), dimnames = list(Age = Ages@Classes))
}


## Fleet ----


.GetSSApicalF <- function(st, fl, replist, YearsList) {
  AgeClasses <- .GetSSAgeClasses(replist)
  
  FInteract <- replist$fatage |>
    dplyr::filter(Sex == st, Fleet == fl, Yr %in% YearsList$YearsHist)
  
  nMorph <- FInteract$Morph |>
    unique() |>
    length()
  
  if (nMorph > 1) 
    cli::cli_abort("More than 1 Morph not currently supported")
  
  FInteract <- t(FInteract[, as.character(AgeClasses)])
  dimnames(FInteract) <- list(
    Age = AgeClasses,
    Year = YearsList$YearsHist
  )
  
  FInteractApical <- apply(FInteract, c("Year"), max) * 1 / replist$nseasons
  FInteractApical
}


.GetSSEffort <- function(st, fl, replist, YearsList, type = c("Effort", "q")) {
  type <- match.arg(type)

  # Fishing Effort is proportional to FInteract - ie the fishing mortality on
  # all fish that interact with the gear, including those that are discarded alive
  # ie don't suffer discard mortality
  FInteractApical <- .GetSSApicalF(st, fl, replist, YearsList)

  FInteractApicalTerminal <- FInteractApical
  FInteractApicalTerminal[] <- 0
  
  if (max(FInteractApical) == 0) {
    if (type == "q") 
      return(0)
    
    return(
      array(rep(0, length(YearsList$YearsHist)), 
            dimnames = list(Year=YearsList$YearsHist))
    )
  }

  ind <- which(FInteractApical > 0) |> max()
  FInteractApicalTerminal[] <- FInteractApical[ind]
  if (type == "q") 
    return(FInteractApical[ind])
  
  RelEffort <- FInteractApical / FInteractApicalTerminal
  RelEffort <- array(RelEffort, dim = c(length(RelEffort)))
  dimnames(RelEffort) <- list(Year = YearsList$YearsHist)

  RelEffort
}


.GetSSDiscardMortalityAtLength <- function(st, fl, replist, YearsList, Stock) {
  DiscardAtLength <- replist$sizeselex[replist$sizeselex$Fleet == fl &
    replist$sizeselex$Sex == st &
    replist$sizeselex$Factor == "Mort", ] |>
    dplyr::filter(Yr %in% YearsList$YearsHist)
  DiscardYears <- DiscardAtLength$Yr

  MidClasses <- suppressWarnings(as.numeric(colnames(DiscardAtLength)))
  MidClasses <- MidClasses[!is.na(MidClasses)]

  DiscardAtLength <- DiscardAtLength[, as.character(MidClasses)]
  DiscardAtLength <- t(DiscardAtLength)

  dimnames(DiscardAtLength) <- list(
    Class = .GetSSLengthClasses(replist),
    Year = DiscardYears
  )
  DiscardAtLength
}

# Detects SS3 discard_option = 3 ("all discarded fish die"), which overrides
# any length-based discard mortality curve from sizeselex's "Mort" factor.
.IsSSDiscardAllDead <- function(st, fl, replist, tol = 0.01) {
  ageselex <- replist$ageselex
  if (is.null(ageselex)) return(FALSE)

  yrs <- sort(unique(
    ageselex$Yr[ageselex$Fleet == fl & ageselex$Sex == st & ageselex$Factor == "dead_nums"]
  ))
  if (length(yrs) == 0) return(FALSE)
  yr <- yrs[length(yrs)]

  AgeCols <- names(ageselex)[suppressWarnings(!is.na(as.numeric(names(ageselex))))]

  GetFactorRow <- function(Factor) {
    row <- ageselex[ageselex$Fleet == fl & ageselex$Sex == st &
      ageselex$Factor == Factor & ageselex$Yr == yr, ]
    if (nrow(row) == 0) return(NULL)
    as.numeric(row[1, AgeCols])
  }

  Sel  <- GetFactorRow("sel_nums")
  Ret  <- GetFactorRow("sel*ret_nums")
  Dead <- GetFactorRow("dead_nums")
  if (is.null(Sel) || is.null(Ret) || is.null(Dead)) return(FALSE)

  DiscTotal <- Sel - Ret
  DiscDead  <- Dead - Ret
  valid     <- DiscTotal > 1e-6
  if (!any(valid)) return(FALSE)

  all(abs(DiscDead[valid] / DiscTotal[valid] - 1) < tol)
}


.GetSSALKAnnual <- function(st, replist, AgeClasses, LengthClasses, YearsList) {
  ALK_dim_match <- any(paste0("Seas: 1 Sub_Seas: 2 Morph: ", st) %in% dimnames(replist$ALK)[[3]])
  if (ALK_dim_match) {
    ALK <- replist$ALK[, , paste0("Seas: 1 Sub_Seas: 2 Morph: ", st)]
  } else {
    ALK <- replist$ALK[, , paste0("Seas: 1 Morph: ", (st - 1) * replist$nseasons + 1)]
  }
  if (all(!is.na(replist$lbinspop))) {
    ALK <- ALK[match(replist$lbinspop, dimnames(ALK)$Length), match(AgeClasses, dimnames(ALK)$TrueAge)]
  } else {
    lbinspop <- sort(as.numeric(dimnames(ALK)$Length))
    ALK <- ALK[match(lbinspop, dimnames(ALK)$Length), match(AgeClasses, dimnames(ALK)$TrueAge)]
  }
  ALK <- t(ALK)

  dimnames(ALK) <- list(
    Age = AgeClasses,
    Class = LengthClasses
  )

  maxALK <- apply(ALK, 1, sum)
  maxALK <- matrix(maxALK, nrow(ALK), ncol(ALK))
  ALK <- ALK / maxALK
  ALK
}

.GetSSALKSeasonal <- function(st, replist, AgeClasses, LengthClasses, YearsList) {
  nseasons <- replist$nseasons
  AgeClassesFull <- seq(0, to = max(AgeClasses), by = 1 / YearsList$Seasons)

  ALK_Out <- array(NA,
    dim = c(
      length(AgeClassesFull),
      length(LengthClasses)
    ),
    dimnames = list(
      Age = AgeClassesFull,
      Class = LengthClasses
    )
  )
  for (seas in 1:nseasons) {
    ALK <- replist$ALK[, , paste0("Seas: ", seas, " Sub_Seas: 2 Morph: ", st)]
    lbinspop <- sort(as.numeric(dimnames(ALK)$Length))
    ALK <- ALK[match(lbinspop, dimnames(ALK)$Length), ] |> t()
    names(dimnames(ALK))[1] <- "Age"

    ages <- AgeClassesFull[seq(from = seas, by = YearsList$Seasons, length.out = nrow(ALK))]
    dimnames(ALK)$Age <- ages

    rowind <- match(ages, AgeClassesFull)
    ALK_Out[rowind, ] <- ALK
  }
  .ArraySubsetAge(ALK_Out, AgeClasses)
}


.GetSSALK <- function(st, replist, AgeClasses, LengthClasses, YearsList) {
  if (YearsList$Seasons == 1) {
    return(.GetSSALKAnnual(st, replist, AgeClasses, LengthClasses, YearsList))
  }

  .GetSSALKSeasonal(st, replist, AgeClasses, LengthClasses, YearsList)
}


.GetSSSelectivityAtAge <- function(st, fl, replist, YearsList, Stock, Type = "Asel2", Scale = TRUE) {
  
  Factor <- NULL # CRAN checks
  
  AgeClasses   <- Stock@Ages@Classes
  SSAgeClasses <- as.character(.GetSSAgeClasses(replist))
  YearsHist    <- YearsList$YearsHist
  nSeas        <- YearsList$Seasons
  YearsAll     <- c(YearsList$YearsHist, YearsList$YearsProj)
  
  year_to_ind <- setNames(seq_along(YearsAll), as.character(YearsAll))
  
  AgeSel_df <- replist$ageselex |>
    dplyr::filter(
      Fleet == fl,
      Sex %in% st,
      Factor == Type,
      Yr %in% YearsHist
    )
  
  #  Non-seasonal
  if (replist$nseasons == 1) {
    AgeSelect <- AgeSel_df |>
      dplyr::select(dplyr::all_of(SSAgeClasses)) |>
      as.matrix() |>
      t()
    
    dimnames(AgeSelect) <- list(Age = AgeClasses, Year = YearsHist)
    if (!Scale) return(AgeSelect)
    col_max <- apply(AgeSelect, 2, max)
    return(sweep(AgeSelect, 2, col_max, "/"))
  }
  
  # Seasonal 
  nAge <- length(AgeClasses)
  
  age_vals     <- as.numeric(SSAgeClasses)
  SeasonalAges <- seq(min(age_vals), max(age_vals) + (nSeas - 1) / nSeas, by = 1 / nSeas)
  
  age_ind <- match(SeasonalAges, AgeClasses, nomatch = 0L)
  valid   <- age_ind > 0L
  age_ind <- age_ind[valid]
  
  MeanAtAge <- matrix(
    NA_real_,
    nrow     = nAge,
    ncol     = length(YearsHist),
    dimnames = list(Age = AgeClasses, Year = YearsHist)
  )
  
  AgeSel_long <- AgeSel_df |>
    dplyr::select(Yr, Seas, dplyr::all_of(SSAgeClasses)) |>
    tidyr::pivot_longer(
      cols      = dplyr::all_of(SSAgeClasses),
      names_to  = "Age",
      values_to = "V"
    ) |>
    dplyr::mutate(Age = as.numeric(Age)) |>
    dplyr::arrange(Yr, Age, Seas)  
  
  AgeSel_split <- split(AgeSel_long, AgeSel_long$Yr)
  
  for (yr in names(AgeSel_split)) {
    vals <- AgeSel_split[[yr]]$V[valid]
    seas <- AgeSel_split[[yr]]$Seas[valid]
    ind1 <- year_to_ind[[yr]]
    col_ind <- ind1 + seas - 1L
    MeanAtAge[cbind(age_ind, col_ind)] <- vals
  }

  # The plus group occupies the oldest class in every season, not only the
  # season whose age it matches: classes above SS3's maximum age take that
  # age's selectivity for the season.
  plus_rows <- which(AgeClasses >= max(age_vals) - 1e-8)
  if (length(plus_rows) > 1) {
    for (j in seq_len(ncol(MeanAtAge))) {
      v <- MeanAtAge[plus_rows, j]
      known <- which(!is.na(v))
      if (length(known)) MeanAtAge[plus_rows[-seq_len(max(known))], j] <- v[max(known)]
    }
  }

  MeanAtAge[is.na(MeanAtAge)] <- 0
  if (!Scale) return(MeanAtAge)

  col_max <- apply(MeanAtAge, 2, max, na.rm = TRUE)
  col_max[col_max == 0] <- 1
  sweep(MeanAtAge, 2, col_max, "/")
}

.GetSSSelectivityAtLength <- function(st, fl, replist, YearsList, Stock) {
  YearsHist <- YearsList$YearsHist

  Sel_df <- replist$sizeselex[replist$sizeselex$Fleet == fl &
    replist$sizeselex$Sex == st &
    replist$sizeselex$Factor == "Lsel" &
    replist$sizeselex$Yr %in% YearsHist, ]

  SelectYears <- Sel_df$Yr

  MidClasses <- suppressWarnings(as.numeric(colnames(Sel_df)))
  MidClasses <- MidClasses[!is.na(MidClasses)]

  SelectAtLength <- as.matrix(Sel_df[, as.character(MidClasses)])
  SelectAtLength <- t(SelectAtLength)

  dimnames(SelectAtLength) <- list(
    Class = .GetSSLengthClasses(replist),
    Year  = SelectYears
  )

  sweep(SelectAtLength, 2, apply(SelectAtLength, 2, max), "/")
}

.SS2Selectivity <- function(st, fl, RepList, YearsList, Stock) {
  # TODO - ideally import SS3 selectivity models and parameters

  Selectivity <- Selectivity(Pars = list())
  Selectivity@MeanAtAge <- purrr::map(RepList, \(replist)
  .GetSSSelectivityAtAge(
    st, fl, replist,
    YearsList, Stock
  )) |>
    List2Array("Sim", pos = 1)

  # LEN_SELEX report turned off in starter/control: at-age schedules only
  if (is.null(RepList[[1]]$sizeselex)) {
    Selectivity@isAtLength <- FALSE
    return(Selectivity)
  }

  Selectivity@MeanAtLength <- purrr::map(RepList, \(replist)
  .GetSSSelectivityAtLength(
    st, fl, replist,
    YearsList, Stock
  )) |>
    List2Array("Sim", pos = 1) 
  Selectivity@Classes <- as.numeric(dimnames(Selectivity@MeanAtLength)$Class)
  Selectivity
}

# end-year retention or discard mortality at age from ageselex's sel/ret/dead numbers
.GetSSAgeRatio <- function(st, fl, replist, YearsList, Stock,
                           type = c("Retention", "DiscardMortality")) {
  Factor <- Fleet <- NULL # CRAN checks
  type <- match.arg(type)
  AgeClasses <- Stock@Ages@Classes
  SSAgeCols  <- as.character(.GetSSAgeClasses(replist))
  ageselex   <- dplyr::filter(replist$ageselex, Fleet == fl, Sex == st)

  GetFactor <- function(fac) {
    rows <- dplyr::filter(ageselex, Factor == fac)
    if (!nrow(rows))
      return(rep(0, length(SSAgeCols)))
    as.numeric(rows[which.max(rows$Yr), SSAgeCols])
  }
  Sel  <- GetFactor("sel_nums")
  Ret  <- GetFactor("sel*ret_nums")
  Dead <- GetFactor("dead_nums")

  Ratio <- rep(1, length(SSAgeCols))
  if (type == "Retention") {
    ok <- Sel > 1e-12
    Ratio[ok] <- Ret[ok] / Sel[ok]
  } else {
    ok <- Sel - Ret > 1e-12
    Ratio[ok] <- (Dead[ok] - Ret[ok]) / (Sel[ok] - Ret[ok])
  }
  Ratio <- pmin(pmax(Ratio, 0), 1)[match(floor(AgeClasses + 1e-8), as.numeric(SSAgeCols))]

  array(Ratio, c(length(AgeClasses), length(YearsList$YearsHist)),
        dimnames = list(Age = AgeClasses, Year = YearsList$YearsHist))
}


.GetSSRetentionAtLength <- function(st, fl, replist, YearsList) {
  RetainAtLength <- replist$sizeselex[
    replist$sizeselex$Fleet    == fl &
      replist$sizeselex$Sex    == st &
      replist$sizeselex$Factor == "Ret", ] |>
    dplyr::filter(Yr %in% YearsList$YearsHist)

  RetainYears <- RetainAtLength$Yr

  MidClasses <- suppressWarnings(as.numeric(colnames(RetainAtLength)))
  MidClasses <- MidClasses[!is.na(MidClasses)]

  RetainAtLength <- RetainAtLength[, as.character(MidClasses)] |> t()
  dimnames(RetainAtLength) <- list(
    Class = .GetSSLengthClasses(replist),
    Year  = RetainYears
  )
  RetainAtLength
}


# names of the surveys with index or composition data
.SSSurveyNames <- function(Data) {
  CompNames <- purrr::map(c("SurveyAtAge", "SurveyAtSize"), \(sl)
    purrr::map(.SlotElements(slot(Data, sl), "Complex"), \(cd) cd@Name)) |> unlist()
  unique(c(Data@Survey@Name, CompNames))
}

.ProcessSurveyObsSelectivity <- function(OM, RepList) {
  SurveyNames <- .SSSurveyNames(OM@Data[[1]])
  if (!length(SurveyNames)) return(OM)

  # SS3 fleet number of each survey index; fleets may be in any order
  SSFleets <- match(SurveyNames, RepList[[1]]$FleetNames)
  if (anyNA(SSFleets))
    cli::cli_abort("Survey index {.val {SurveyNames[is.na(SSFleets)]}} not found in the SS3 fleet names.")

  YearsList <- .GetSSYears(RepList[[1]], pYear = 1)

  SSUnits <- as.character(RepList[[1]]$survey_units[SSFleets])
  SSUnits[!SurveyNames %in% OM@Data[[1]]@Survey@Name] <- NA

  Units <- OM@Data[[1]]@Survey@Units[match(SurveyNames, OM@Data[[1]]@Survey@Name)]

  for (i in seq_along(SurveyNames)) {
    # SS3 special survey types do not use the fleet's selectivity
    OM@Obs[[1]][[SurveyNames[i]]]@Survey@Selectivity <- switch(
      SSUnits[i] %||NA% "",
      "30" = "SBiomass",
      "33" = "Biomass",
      purrr::map(seq_len(nStock(OM)), \(st) {
        Sel <- .SS2Selectivity(st, SSFleets[i], RepList, YearsList, Stock = OM@Stock[[st]])@MeanAtAge
        Ratio <- if (identical(Units[i] %||NA% "Biomass", "Biomass"))
          .SSSurveyWeightRatio(st, SSFleets[i], RepList, YearsList, OM@Stock[[st]])
        if (is.null(Ratio)) Sel else ArrayMultiply(Sel, Ratio)
      }) |> stats::setNames(StockNames(OM))
    )
  }
  OM
}

# weight-at-age of the fish selected by an SS3 survey relative to the weight-at-age of the stock.
# SS3 reports the body weight of the selected fish (`bodywt`) at mid-season, so only a survey at
# mid-season uses it; NULL otherwise or when SS3 does not report it
.SSSurveyWeightRatio <- function(st, fl, RepList, YearsList, Stock) {
  Reported <- vapply(RepList, \(replist)
    any(replist$ageselex$Factor == "bodywt" & replist$ageselex$Fleet == fl & replist$ageselex$Sex == st) &&
      .SSMidSeasonSurvey(fl, replist),
    logical(1))
  if (!all(Reported)) return(NULL)

  Weight <- purrr::map(RepList, \(replist)
    .GetSSSelectivityAtAge(st, fl, replist, YearsList, Stock, Type = "bodywt", Scale = FALSE)) |>
    List2Array("Sim", pos = 1)
  Reference <- .ArraySubsetYear(Stock@Weight@MeanAtAge, YearsList$YearsHist)
  if (!"Sim" %in% names(dimnames(Reference)))
    Reference <- AddDimension(Reference, "Sim", pos = 1)
  Ratio <- ArrayDivide(Weight, Reference)
  Ratio[!is.finite(Ratio)] <- 0
  Ratio
}

# are all observations of SS3 survey `fl` at mid-season?
.SSMidSeasonSurvey <- function(fl, replist) {
  Obs <- replist$cpue[replist$cpue$Fleet == fl, , drop = FALSE]
  if (!nrow(Obs)) return(FALSE)
  Duration <- replist$seasdurations %||% 1
  Start    <- c(0, cumsum(Duration))[Obs$Seas]
  Frac     <- (Obs$Time - floor(Obs$Time) - Start) / Duration[Obs$Seas]
  all(abs(Frac - 0.5) < 0.1)
}


# ---- Other Useful Stuff ----

.DropXXCols <- function(array) {
  ind <- which(names(array) != "XX")
  array[, ind]
}


.GetSSNatAge <- function(replist, OM, yrs = NULL, sex = 1) {
  Yr <- Time <- Seas <- NULL # CRAN
  
  if (is.null(yrs)) {
    yrs <- replist$natage |>
      dplyr::filter(Era == "TIME") |>
      dplyr::distinct(Yr) |>
      dplyr::pull(Yr)
  }

  AgeClasses <- OM@Stock[[1]]@Ages@Classes
  AgeClassesFull <- seq(0, to = max(AgeClasses), by = 1 / OM@Seasons)
  HistYears <- Years(OM, "H")

  SSN <- replist$natage |>
    dplyr::filter(Yr %in% yrs, `Beg/Mid` == "B", Sex == sex) |>
    dplyr::select(Yr, Time, Seas, as.character(.GetSSAgeClasses(replist))) |>
    tidyr::pivot_longer(as.character(.GetSSAgeClasses(replist))) |>
    dplyr::mutate(Age = as.numeric(name)) |>
    dplyr::arrange(Age)

  SSN_Ages <- SSN$Age
  Seas <- unique(SSN$Seas)
  SSN$Age <- AgeClassesFull

  SSN <- SSN |>
    dplyr::arrange(Yr, Age) |>
    dplyr::filter(Age %in% AgeClasses)


  nSeas <- length(Seas)
  nTS <- length(yrs) * nSeas
  Yrs <- SSN$Yr |> unique()

  Initial <- array(NA, c(length(AgeClasses), nTS),
    dimnames = list(
      Age = AgeClasses,
      Year = HistYears[1:nTS]
    )
  )

  i <- 0
  for (yr in Yrs) {
    for (sea in 1:nSeas) {
      i <- i + 1
      n <- SSN |> dplyr::filter(Seas == sea, Yr < yr + 1 & Yr >= yr)
      temp <- array(n$value,
        dim = c(nrow(n), 1),
        dimnames = list(
          Age = n$Age,
          Year = HistYears[i]
        )
      )
      ArrayFill(Initial) <- temp
    }
  }

  Initial
}


#' Get Reference Points from Stock Synthesis Output
#'
#' Reads biological reference points from one or more Stock Synthesis (SS3)
#' model outputs and returns the requested quantities from the
#' `derived_quants` table.
#'
#' @param SSDir One of:
#'   - A character string giving the path to an SS3 output directory,
#'     passed to [ImportSSReport()].
#'   - A `RepList` object returned by [ImportSSReport()].
#'   - A plain list in `RepList` format, i.e. `RepList[[1]]`.
#' @param Labels Character vector of `derived_quants` labels to extract.
#'   Defaults to a standard set of F, catch, and biomass reference points:
#'
#'   - `"annF_F01"`, `"Dead_Catch_F01"` — F0.1 fishing mortality and dead catch.
#'   - `"SSB_SPR"`, `"annF_SPR"`, `"Dead_Catch_SPR"` — SSB, F, and dead catch
#'     at the SPR target.
#'   - `"SSB_MSY"`, `"SPR_MSY"`, `"annF_MSY"`, `"Dead_Catch_MSY"`,
#'     `"Ret_Catch_MSY"` — SSB, SPR, F, dead catch, and retained catch at MSY.
#'
#'   Labels from older SS3 versions (`Fstd_`, `TotYield_`, `RetYield_`) are
#'   returned under their current names (`annF_`, `Dead_Catch_`, `Ret_Catch_`).
#'
#' @return If `SSDir` contains a single model, a data frame with columns:
#'
#'   - `Label` — the `derived_quants` label.
#'   - `Value` — the point estimate, rounded to 2 decimal places.
#'   - `StdDev` — the standard deviation, rounded to 2 decimal places.
#'
#'   If `SSDir` contains multiple models, a list of such data frames, one
#'   per model.
#'
#' @seealso [ImportSSReport()]
#' @export
GetSSRefPoints <- function(SSDir, Labels = c("annF_F01",
                                                 "Dead_Catch_F01",
                                                 "SSB_SPR",
                                                 "annF_SPR",
                                                 "Dead_Catch_SPR",
                                                 "SSB_MSY",
                                                 "SPR_MSY",
                                                 "annF_MSY",
                                                 "Dead_Catch_MSY",
                                                 "Ret_Catch_MSY")) {
  if (is.character(SSDir)) {
    RepList <- ImportSSReport(SSDir)
  } else if (inherits(SSDir, 'RepList')) {
    RepList <- SSDir
  } else if (is.list(SSDir)) {
    RepList <- list(SSDir)
  } else {
    cli::cli_abort(c('x'='`SSDir` must be a path to SS3 output or a `RepList` object returned by `ImportSSReport`'))
  }

  # older SS3 versions use Fstd_, TotYield_ and RetYield_ labels
  NewLabel <- function(x) {
    x <- sub("^Fstd_", "annF_", x)
    x <- sub("^TotYield_", "Dead_Catch_", x)
    sub("^RetYield_", "Ret_Catch_", x)
  }
  Labels <- NewLabel(Labels)

  out <- purrr::map(RepList, \(replist) {
    replist$derived_quants |> dplyr::mutate(Label = NewLabel(Label)) |>
      dplyr::filter(Label %in% Labels) |>
      dplyr::select(Label, Value, StdDev) |>
      dplyr::mutate(Value = round(Value, 2), StdDev = round(StdDev, 2))
  })

  if (length(out) == 1)
    return(out[[1]])
  out
}

## --- Assessment reference ----

# Absolute rounding error of values printed in SS3 reports (6 significant digits)
.SSPrintTolerance <- function(x) ifelse(x == 0, 0, 0.5 * 10^(floor(log10(abs(x))) - 5))

# SS3 numbers-at-age and reported time series stored in OM@Misc$Assessment
# for CompareImport(). Catch is reported for all stocks (sexes) combined.
.SS2AssessOutput <- function(RepList, YearsList, StockName, FleetNames, Source = NULL,
                             WeightUnits = 'kg', R0Units = 1000) {
  replist <- RepList[[1]]
  Years <- YearsList$YearsHist
  HistYears <- replist$startyr:replist$endyr
  AgeClasses <- .GetSSAgeClasses(replist)
  AgeCols <- as.character(AgeClasses)
  BirthSeas <- .GetSSBirthSeas(replist)
  nSim <- length(RepList)
  SSFleets <- .SSFishFleets(replist)$SS

  SimArray <- function(List, dn) {
    out <- array(unlist(List), dim = c(lengths(dn)[-1], nSim))
    out <- aperm(out, c(length(dim(out)), seq_len(length(dim(out)) - 1)))
    dimnames(out) <- c(list(Sim = seq_len(nSim)), dn[-1])
    out
  }
  AtAge <- function(r, table, st) {
    df <- r[[table]]
    df <- df[df$Yr %in% HistYears & df$`Beg/Mid` == 'B' & df$Sex == st, , drop = FALSE]
    key <- df$Yr * 100 + df$Seas
    m <- rowsum(as.matrix(df[, AgeCols]), key, reorder = TRUE)
    t(m)
  }
  TimeSeries <- function(r, cols, Fun = identity) {
    ts <- r$timeseries
    ts <- ts[ts$Yr %in% HistYears, , drop = FALSE]
    m <- as.matrix(ts[, cols, drop = FALSE])
    m[is.na(m)] <- 0
    m[] <- Fun(m)
    rowsum(m, ts$Yr * 100 + ts$Seas, reorder = TRUE)
  }

  Number <- Reported <- MakeNamedList(StockName)
  for (st in seq_along(StockName)) {
    dnA <- list(Sim = 1, Age = AgeClasses, Year = Years)
    NList <- lapply(RepList, function(r) AtAge(r, 'natage', st))
    BList <- lapply(RepList, function(r) colSums(AtAge(r, 'batage', st)))
    Number[[st]] <- SimArray(NList, dnA)
    Seas <- rep_len(seq_len(YearsList$Seasons), length(Years))
    RList <- lapply(NList, function(n) ifelse(Seas == BirthSeas, n[1, ], 0))
    dnY <- list(Sim = 1, Year = Years)
    Reported[[st]] <- list(Recruits = SimArray(RList, dnY),
                           Biomass = SimArray(BList, dnY))
  }

  dnF <- list(Sim = 1, Year = Years, Fleet = FleetNames)
  Catch <- function(prefix, Fun = identity) {
    cols <- paste0(prefix, SSFleets)
    if (!all(cols %in% names(replist$timeseries))) return(NULL)
    SimArray(lapply(RepList, function(r) TimeSeries(r, cols, Fun)), dnF)
  }
  Land <- Catch('retain(B):_')
  Dead <- Catch('dead(B):_')
  if (!is.null(Land)) {
    attr(Land, 'AllStocks') <- TRUE
    Reported[[1]]$Landings <- Land
    if (!is.null(Dead)) {
      Disc <- Dead - Land
      if (any(abs(Disc) > 0)) {
        Tol <- Catch('dead(B):_', .SSPrintTolerance) + Catch('retain(B):_', .SSPrintTolerance)
        attr(Disc, 'AllStocks') <- TRUE
        attr(Disc, 'Tolerance') <- array(as.numeric(Tol), dim(Tol), dimnames(Tol))
        Reported[[1]]$Discards <- Disc
      }
    }
  }

  .AssessOutput(Name = replist$inputs$dir,
                Framework = 'SS3',
                Source = Source,
                Version = replist$SS_version,
                Years = Years,
                Seasons = YearsList$Seasons,
                Stocks = StockName,
                Fleets = FleetNames,
                Areas = as.character(seq_len(replist$nareas %||% 1)),
                Units = list(Weight = WeightUnits, Number = R0Units),
                Number = Number,
                Reported = Reported)
}
