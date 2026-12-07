
#' Apply a Management Procedure if in a Management Year
#'
#' Checks whether `Year` falls in a scheduled management year. If not,
#' the previous advice is carried forward unchanged. If so, the MP is
#' applied via `.CalcAdvice()` and a new nested list of `Advice` objects
#' is returned.
#'
#' @param Year              Integer. Current projection year.
#' @param ManagementYears   Integer vector. Years in which the MP is applied,
#'                          as computed by `.CalcManagementYears`.
#' @param LastAdviceSimList Nested list of `Advice` objects from the most
#'                          recent management year. Returned unchanged in
#'                          non-management years.
#' @param LastAggBagLimitSimList Nested list of `aggbaglimit` objects (one
#'                          list per sim, possibly empty) from the most
#'                          recent management year. Returned unchanged in
#'                          non-management years.
#' @param MPName            Character. Name of the management procedure.
#' @param MPfunction        Function. The MP to apply; must accept a `Data`
#'                          object and return an `Advice` object (or, for
#'                          `mmp`-class MPs, a `DataList` and return an
#'                          `AdviceList`/`AggregateBagLimit` structure - see
#'                          `.CalcAdviceSimMMP()`).
#' @param DataSimList       Nested list of `Data` objects, one per sim and
#'                          stock, trimmed to the current data year.
#' @param Proj              `Hist` object containing the current operating
#'                          model state.
#' @param YearsProj         Integer vector. All projection years.
#' @param mp                Integer. Index of the MP within the `MSE` object.
#' @param FleetNames        Character vector. Fleet names.
#' @param Areas             Integer vector. Area indices.
#' @param Interval          Numeric. Management interval (years) resolved for
#'                          this MP; passed to MPs as `Data@@Misc$Interval`.
#'
#' @return A list with elements `AdviceSimList` (nested list of `Advice`
#'   objects) and `AggBagLimitSimList` (nested list of `aggbaglimit`
#'   objects) - either newly computed by `.CalcAdvice` if `Year` is a
#'   management year, or both carried forward unchanged otherwise.
#'
#' @keywords internal
.ApplyMP <- function(Year,
                     ManagementYears,
                     LastAdviceSimList,
                     LastAggBagLimitSimList,
                     MPName,
                     MPfunction,
                     DataSimList,
                     Proj,
                     YearsProj,
                     mp,
                     FleetNames,
                     Areas,
                     Interval = NULL) {

  MPStartYear <- Proj@OM@MPStartYear
  if (!is.null(MPStartYear) && floor(Year) < MPStartYear)
    return(.BuildInterimAdvice(Proj, Year, YearsProj, FleetNames, Areas))

  if (!Year %in% ManagementYears)
    return(list(AdviceSimList      = LastAdviceSimList,
                AggBagLimitSimList = LastAggBagLimitSimList))

  MPYears <- ManagementYears
  if (!is.null(MPStartYear)) MPYears <- MPYears[floor(MPYears) >= MPStartYear]
  FirstAdvice <- isTRUE(abs(Year - min(MPYears)) < 1e-6)
  DataSimList <- purrr::map(DataSimList, \(DataList) purrr::map(DataList, \(Data) {
    Data@Misc$FirstAdvice <- FirstAdvice
    Data
  }))

  .CalcAdvice(
    MPName,
    MPfunction,
    DataSimList,
    Year,
    Proj,
    YearsProj,
    mp,
    FleetNames,
    Areas,
    Interval
  )
}

#' Calculate MP Advice for All Simulations
#'
#' Runs a management procedure (`MP`) across all simulations in `DataSimList`
#' and returns a nested list of `Advice` objects for each simulation and stock/complex.
#'
#' @param MPName Name of the management procedure (MP) to run.
#' @param MPfunction MP Function, taken from `MSE@MPS[[MPName]]`
#' @param DataSimList Nested list of `Data` objects length nSim, then length nStock/nComplex
#' @param Year Numeric year for which advice is calculated.
#' @param Proj `Hist` object containing population dynamics up to `Year`-1
#' @param YearsProj Numeric vector of projected years
#' @param Interval Numeric management interval (years), or `NULL`.
#'
#' @return A list with elements `AdviceSimList` (a list of length
#'   `length(DataSimList)`, each element a named list of `Advice` objects
#'   for the stocks/complexes), `AggBagLimitSimList` (a list of the same
#'   length, each element a list of `aggbaglimit` objects returned by an
#'   `mmp`-class MP, or `NULL`) and `DebugSimList` (a list of the same
#'   length, each element the debug records of the failed MP calls of that
#'   sim, see `.SplitMPDebug()`).
#'
#' @keywords internal
#'
.CalcAdvice <- function(MPName, MPfunction, DataSimList, Year, Proj, YearsProj, mp,
                       FleetNames, Areas, Interval = NULL) {
  nSim <- length(DataSimList)

  if (nSim != Proj@OM@nSim)
    cli::cli_abort("Mismatch in number of simulations", .internal=TRUE)

  is_mmp <- inherits(MPfunction, 'mmp')

  AdviceSimList      <- MakeNamedList(1:nSim)
  AggBagLimitSimList <- MakeNamedList(1:nSim)
  DebugSimList       <- MakeNamedList(1:nSim)

  for (sim in seq_along(AdviceSimList)) {
    DataList <- DataSimList[[sim]]

    if (is_mmp) {
      result <- try(
        .CalcAdviceSimMMP(sim = sim,
                          MPName = MPName,
                          MPfunction = MPfunction,
                          DataList = DataList,
                          Year = Year,
                          Proj = Proj,
                          YearsProj = YearsProj,
                          mp = mp,
                          FleetNames = FleetNames,
                          Areas = Areas,
                          Interval = Interval),
        silent = TRUE
      )
      if (inherits(result, 'try-error')) {
        AdviceSimList[[sim]] <- result
      } else {
        AdviceSimList[[sim]]      <- result$AdviceList
        AggBagLimitSimList[[sim]] <- result$AggBagLimit
      }
    } else {
      AdviceSimList[[sim]] <- try(
        .CalcAdviceSimMP(sim = sim,
                         MPName = MPName,
                         MPfunction = MPfunction,
                         DataList = DataList,
                         Year = Year,
                         Proj = Proj,
                         YearsProj = YearsProj,
                         mp = mp,
                         FleetNames = FleetNames,
                         Areas = Areas,
                         Interval = Interval),
        silent=TRUE
      )
    }
    Split <- .SplitMPDebug(AdviceSimList[[sim]])
    AdviceSimList[sim] <- list(Split$Value)
    DebugSimList[sim]  <- list(Split$Debug)
  }

  list(AdviceSimList = AdviceSimList, AggBagLimitSimList = AggBagLimitSimList,
       DebugSimList = DebugSimList)
}

#' Calculate MP Advice for a Single Simulation
#'
#' Runs a management procedure (MP) for a single simulation across all stocks/complexes
#' and returns a list of `Advice` objects.
#'
#' @param sim Simulation index (integer) identifying which simulation to run.
#' @param MPName Name of the management procedure (MP).
#' @param MPfunction Function object corresponding to `MPName`.
#' @param DataList List of stock/complex data objects for this simulation.
#' @param Year Numeric year for which advice is calculated.
#' @param Proj Projection object containing OM and control settings.
#' @param YearsProj Numeric vector of projected years (default = `YearsProj` from parent scope).
#' @param Interval Numeric management interval (years), or `NULL`.
#'
#' Each `Data` object passed to the MP has `Data@@Misc$MPName`,
#' `Data@@Misc$StockName`, `Data@@Misc$AdviceYear` (the time step the advice
#' is first applied in), `Data@@Misc$FirstAdvice` (`TRUE` on the MP's first
#' call of the projection) and `Data@@Misc$Interval` set.
#'
#' `Data@@Misc$DataOM` is populated with the `hist` slots resolved for the
#' MP from `OM@@Control$DataOM` and the MP's `DataOM` attribute; see
#' [OMControl].
#'
#' @return A named list of `Advice` objects for each stock/complex.
#'
#' @keywords internal
.CalcAdviceSimMP <- function(sim,
                              MPName, 
                              MPfunction, 
                              DataList, 
                              Year, 
                              Proj,
                              YearsProj,
                              mp, 
                              FleetNames, 
                              Areas,
                              Interval = NULL) {
  
  AdviceList <- MakeNamedList(names(DataList))
  DataOM <- .ResolveDataOM(Proj@OM@Control$DataOM, MPName, MPfunction)
  PopDyn <- .BuildDataOM(Proj, sim, Year, YearsProj, DataOM)

  # loop over stocks/complexes
  nms <- names(DataList)
  for (i in seq_along(DataList)) {
    Data <- DataList[[i]] |> .AddPopDyn(Proj, sim, Year, YearsProj, mp, DataOM = DataOM, PopDyn = PopDyn) |>
      .MPDataAreas(MPfunction)
    if (!is.null(attr(MPfunction, 'LegacyMP')))
      Data <- .AddLegacyReference(Data, Proj, sim, nms[i])

    Data@Misc$MPName     <- MPName
    Data@Misc$StockName  <- names(DataList)[i]
    Data@Misc$AdviceYear <- Year
    Data@Misc$Interval   <- Interval
    Result <- .TryMP(.WithMPSeed(MPfunction(Data=Data), Proj@OM@Seed, .GlobalSim(Proj@OM, sim), Year, nms[i]))
    Warnings <- attr(Result, 'MPWarnings')
    attr(Result, 'MPWarnings') <- NULL
    Advice <- .CheckAdvice(Result, Proj, FleetNames, Areas, sim, name=nms[i])
    Advice <- .LogMPWarnings(list(Advice), Warnings)[[1]]
    Advice <- .LogMPError(Advice, MPName, Data, Sim=sim, Year)
    if (!inherits(Advice, 'advice'))
      attr(Advice, 'Debug') <- .MPDebugRecord(MPName, MPfunction, Data, nms[i], Proj, sim, Year,
                                              Key = nms[i], Result = Result)
    AdviceList[[i]] <- Advice
  }
  AdviceList
}

#' Calculate MP Advice for a Single Simulation, `mmp`-Class MPs
#'
#' Runs an `mmp`-class management procedure for a single simulation. Unlike
#' `.CalcAdviceSimMP()`, the MP function is called once, with `Data`
#' objects for every stock/complex passed together as `DataList`, so the MP
#' can coordinate advice across stocks (e.g. an aggregate bag limit).
#'
#' The MP function must return either:
#' - a bare named list of `Advice` objects (one per stock/complex, same
#'   names as `DataList`) - i.e. everything an ordinary MP could express,
#'   just computed jointly; or
#' - `list(Advice = <the same named list>, AggregateBagLimit = <a list of
#'   `AggregateBagLimit()` objects, or NULL>)` when at least one aggregate
#'   bag limit is being declared.
#'
#' @inheritParams .CalcAdviceSimMP
#'
#' @return A list with elements `AdviceList` (a named list of `Advice`
#'   objects, one per stock/complex) and `AggBagLimit` (a list of
#'   `aggbaglimit` objects, or `NULL`).
#'
#' @keywords internal
.CalcAdviceSimMMP <- function(sim,
                               MPName,
                               MPfunction,
                               DataList,
                               Year,
                               Proj,
                               YearsProj,
                               mp,
                               FleetNames,
                               Areas,
                               Interval = NULL) {

  nms <- names(DataList)
  DataOM <- .ResolveDataOM(Proj@OM@Control$DataOM, MPName, MPfunction)
  PopDyn <- .BuildDataOM(Proj, sim, Year, YearsProj, DataOM)

  DataList <- purrr::imap(DataList, \(Data, nm) {
    Data <- Data |> .AddPopDyn(Proj, sim, Year, YearsProj, mp, DataOM = DataOM, PopDyn = PopDyn) |>
      .MPDataAreas(MPfunction)
    Data@Misc$MPName     <- MPName
    Data@Misc$StockName  <- nm
    Data@Misc$AdviceYear <- Year
    Data@Misc$Interval   <- Interval
    Data
  })

  result <- .TryMP(.WithMPSeed(MPfunction(DataList = DataList), Proj@OM@Seed, .GlobalSim(Proj@OM, sim), Year, "mmp"))
  Warnings <- attr(result, 'MPWarnings')
  attr(result, 'MPWarnings') <- NULL
  Debug  <- \(Stock = '') .MPDebugRecord(MPName, MPfunction, DataList, Stock, Proj, sim, Year,
                                         Key = "mmp", Result = result)
  if (inherits(result, 'try-error'))
    return(structure(result, Debug = Debug()))

  Checked <- try(.CheckMMPResult(result, MPName, nms), silent = TRUE)
  if (inherits(Checked, 'try-error'))
    return(structure(Checked, Debug = Debug()))
  AdviceList  <- Checked$AdviceList
  AggBagLimit <- Checked$AggBagLimit

  AdviceList <- purrr::imap(AdviceList, \(Advice, nm) {
    Advice <- .CheckAdvice(Advice, Proj, FleetNames, Areas, sim, name = nm)
    Advice <- .LogMPError(Advice, MPName, DataList[[nm]], Sim = sim, Year)
    if (!inherits(Advice, 'advice'))
      attr(Advice, 'Debug') <- Debug(nm)
    Advice
  })

  list(AdviceList = .LogMPWarnings(AdviceList, Warnings), AggBagLimit = AggBagLimit)
}

# splits an mmp result into its Advice list and aggregate bag limits
.CheckMMPResult <- function(result, MPName, nms) {
  is_bare <- is.list(result) && length(result) &&
    all(vapply(result, inherits, logical(1), what = "advice"))

  if (is_bare) {
    AdviceList  <- result
    AggBagLimit <- NULL
  } else if (is.list(result) && "Advice" %in% names(result)) {
    AdviceList  <- result$Advice
    AggBagLimit <- result$AggregateBagLimit
  } else {
    cli::cli_abort(
      c("`mmp` function {.val {MPName}} returned an unrecognised structure.",
        "i" = "Must return either a named list of `Advice` objects, or ",
        "i" = "`list(Advice = <named list of Advice objects>, AggregateBagLimit = <list, optional>)`."),
      call = NULL
    )
  }

  if (!is.list(AdviceList) || !setequal(names(AdviceList), nms))
    cli::cli_abort(
      "`mmp` function {.val {MPName}} must return `Advice` for exactly the stocks/complexes it was given",
      call = NULL
    )

  list(AdviceList = AdviceList[nms], AggBagLimit = AggBagLimit)
}

#' Add Population Dynamics Data to a Data Object
#'
#' Populates `Data@Misc$DataOM` with the requested slots of `Hist` for
#' simulation `sim`. During projections (`Year` supplied), time-series slots
#' are trimmed to time steps before `Year`. Invalid slot names are ignored
#' (they are reported by `.CheckDataOM()`).
#'
#' @param Data A `Data` S4 object.
#' @param Hist A [Hist()] object containing population dynamics.
#' @param sim Integer. Current simulation index.
#' @param Year Numeric or `NULL`. Current projection time step. `NULL` for
#'   historical data (no trimming).
#' @param Years Numeric vector or `NULL`. All projection time steps. Used to
#'   gate one-time warnings.
#' @param mp Integer. Current MP index. Not currently used.
#' @param DataOM `NULL`, `TRUE`, or a character vector of `hist` slot paths,
#'   as returned by `.ResolveDataOM()`.
#' @param PopDyn Optional result of `.BuildDataOM()` for the same arguments,
#'   reused across stocks.
#'
#' @return The `Data` object, with `Data@Misc$DataOM` set to a [hist-class]
#'   object, or removed if `DataOM` is `NULL`.
#' @keywords internal
.AddPopDyn <- function(Data, Hist, sim, Year=NULL, Years=NULL, mp=1, DataOM=NULL,
                       PopDyn = .BuildDataOM(Hist, sim, Year, Years, DataOM)) {
  Data@Misc$DataOM <- PopDyn
  Data
}

# hist object holding the DataOM slot paths for one sim, or NULL
.BuildDataOM <- function(Hist, sim, Year=NULL, Years=NULL, DataOM=NULL) {
  if (!length(DataOM))
    return(NULL)

  Tree <- if (isTRUE(DataOM)) {
    sapply(.DataOMSlots(), \(x) TRUE, simplify = FALSE)
  } else {
    .DataOMTree(DataOM)
  }
  Tree <- Tree[intersect(names(Tree), .DataOMSlots())]

  if (!isTRUE(DataOM) && 'Reference' %in% names(Tree)) {
    Missing <- .RefPointsMissingSims(Hist@Reference, nSim(Hist))
    if (length(Missing) && !is.null(Year) && sim == 1 && Year == min(Years))
      cli::cli_alert_warning(
        "MSY reference points ({.field Hist@Reference@MSY@FMSY}) are not available for {length(Missing)} of {nSim(Hist)} simulations. Reference MP(s) that require them return no advice where they are missing."
      )
    if (sim %in% Missing)
      Tree$Reference <- NULL
  }

  TimeSeries <- setdiff(methods::slotNames('timeseries'), 'Misc')
  PopDyn <- new('hist')
  for (nm in names(Tree)) {
    val <- slot(Hist, nm)
    if (!isTRUE(Tree[[nm]])) {
      val <- .PruneDataOM(val, Tree[[nm]])
      # sim keys for .SubsetSim()
      if (inherits(val, 'om')) {
        val@nSim <- Hist@OM@nSim
        val@Misc$SimIDs <- Hist@OM@Misc$SimIDs
      }
    }
    val <- .SubsetSim(val, Sims = sim, nSim = nSim(Hist))
    if (!is.null(Year) && nm %in% TimeSeries)
      val <- .DropYearsFrom(val, Year)
    slot(PopDyn, nm) <- val
  }
  PopDyn
}

# Drop time steps >= `Year` from every array with a `Year` dimension
.DropYearsFrom <- function(object, Year) {
  if (is.list(object)) {
    object[] <- lapply(object, .DropYearsFrom, Year = Year)
    return(object)
  }
  if (!is.array(object))
    return(object)
  TSind <- match("Year", names(dimnames(object)))
  if (is.na(TSind))
    return(object)
  idx <- as.numeric(dimnames(object)[[TSind]]) < Year
  if (all(idx) || !any(idx))
    return(object)
  do.call(`[`, c(list(object), .MakeDimIndex(idx, object, TSind), list(drop = FALSE)))
}

.RefPointsMissingSims <- function(Reference, nSim) {
  fmsy <- Reference@MSY@FMSY
  if (!length(fmsy)) return(seq_len(nSim))
  Avail <- apply(!is.na(fmsy), match('Sim', names(dimnames(fmsy))), any)
  which(!rep_len(Avail, nSim))
}
