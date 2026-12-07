#' Backtest Management Procedures over the Historical Period
#'
#' `Backtest()` moves the end of the historical period of a [hist-class]
#' object back to an earlier year. The historical years after `CurrentYear`
#' become projection years, so management procedures projected with
#' [Project()] start from `CurrentYear` and their outcomes can be compared
#' with the realised historical dynamics.
#'
#' `RealisedMP()` returns a management procedure that sets the realised
#' historical effort of each fleet in every time step. Projected alongside
#' other MPs from a backtested `hist` object, it reproduces the realised
#' historical dynamics, so the realised history can be compared with the
#' other MPs using the usual extractors, plots and performance metrics.
#'
#' @param Hist A [hist-class] object returned by [Simulate()]. For
#'   `RealisedMP()`, either the original object or one returned by
#'   `Backtest()`.
#' @param CurrentYear Numeric. The new final historical year: a whole
#'   calendar year from the first historical year up to the current final
#'   historical year. For seasonal operating models all seasons of the years
#'   after `CurrentYear` are moved to the projection period.
#' @param pYear Optional number of projection years. Defaults to the number
#'   of years from `CurrentYear` to the end of the original projection
#'   period. Smaller values shorten the projection period; larger values are
#'   not allowed.
#'
#' @details
#' The backtested object keeps the realised values of the operating model for
#' the years moved to the projection period:
#'
#' - Biological, fleet, spatial and catchability inputs keep their values for
#'   those years.
#' - The realised recruitment deviations of those years become the first
#'   projection recruitment deviations, followed by the original projection
#'   deviations.
#' - Simulated observations in those years use the stored historical
#'   observation errors, so the data generated under the realised management
#'   match the historical data. Composition data are sampled from the
#'   projected catch.
#' - The increase in index catchability (`qInc` of [IndicesObs()]) starts
#'   after the original final historical year.
#'
#' Historical dynamics and historical data are cut at `CurrentYear`.
#' Observed data supplied in `OM@@Data` for the years after `CurrentYear`
#' are removed, except for years after the original final historical year.
#' The life-history and exploitation observations are regenerated for
#' `CurrentYear`. TAC, effort and seasonal allocations that were derived
#' from the recent historical catch or effort are derived again from the
#' years up to `CurrentYear` when the object is projected.
#' `MPStartYear` and `InterimAdvice` are removed when `MPStartYear` is after
#' the first new projection year. The apical fishing mortality used by the
#' reference MPs (`Reference@@MSY@@Misc$FCurrent`) is recalculated for
#' `CurrentYear`. The other reference points are kept.
#'
#' The operating model was conditioned on the full historical period, so
#' estimated quantities such as catchability, index calibration and
#' reference points include information from the years after `CurrentYear`.
#'
#' `RealisedMP()` advises absolute effort, so the realised effort in a
#' projection time step is the advised effort after any implementation
#' error in the operating model. In projection years after the realised
#' period the effort of the last realised time step is kept.
#'
#' @return `Backtest()` returns a [hist-class] object with final historical
#'   year `CurrentYear`. `RealisedMP()` returns a function of class `mp`.
#'
#' @seealso [Project()], [Subset()]
#' @example man-examples/Backtest.R
#' @export
Backtest <- function(Hist, CurrentYear, pYear = NULL) {
  Hist <- UpdateObject(Hist)
  .CheckClass(Hist, 'hist', 'Hist')
  .CheckHistYears(Hist)

  OM        <- Hist@OM
  YearsHist <- as.numeric(Years(Hist, 'Historical'))
  YearsAll  <- as.numeric(Years(Hist))
  OrigLast  <- max(YearsHist)
  nMove     <- .CheckBacktestYear(CurrentYear, OM@CurrentYear, YearsHist)
  pYearMax  <- OM@pYear + nMove
  pYear     <- .CheckBacktestPYear(pYear, pYearMax)

  if (nMove == 0 && pYear == OM@pYear)
    return(Hist)

  LastStep <- max(YearsHist[floor(YearsHist) <= CurrentYear])

  Hist <- .RecordBacktest(Hist, LastStep, OrigLast)

  for (sl in setdiff(slotNames('timeseries'), 'Misc'))
    slot(Hist, sl) <- .DropDataYearsAfter(slot(Hist, sl), LastStep)

  for (st in seq_along(Hist@OM@Stock)) {
    Hist@OM@Stock[[st]]@SRR <- .BacktestRecDevs(Hist@OM@Stock[[st]]@SRR, LastStep, OrigLast)
    Hist@OM@Stock[[st]]@ProcessError <- .BacktestNDev(Hist@OM@Stock[[st]]@ProcessError, LastStep, OrigLast)
  }

  Hist@Data <- purrr::map(Hist@Data, \(DataSim) purrr::map(DataSim, .BacktestData, LastStep = LastStep))
  if (length(Hist@OM@Data))
    Hist@OM@Data <- purrr::map(Hist@OM@Data, \(Data)
      if (is.null(Data)) Data else .BacktestData(Data, LastStep, Until = OrigLast))

  Hist@OM <- .SetBacktestYears(Hist@OM, OM@nYear - nMove, pYear, CurrentYear)
  NewEnd <- max(as.numeric(Years(Hist)))
  if (NewEnd < max(YearsAll)) {
    Hist@OM <- .DropDataYearsAfter(Hist@OM, NewEnd)
    Hist@Unfished <- .DropDataYearsAfter(Hist@Unfished, NewEnd)
  }

  Hist@OM <- .ResetDerivedAllocations(Hist@OM)
  if (!is.null(Hist@OM@MPStartYear) && Hist@OM@MPStartYear > CurrentYear + 1) {
    Hist@OM@MPStartYear   <- NULL
    Hist@OM@InterimAdvice <- NULL
  }

  Hist <- .BacktestObservedData(Hist)
  .BacktestFCurrent(Hist, LastStep)
}

#' @rdname Backtest
#' @export
RealisedMP <- function(Hist) {
  .CheckClass(Hist, 'hist', 'Hist')
  Effort <- .RealisedEffort(Hist)
  EffortYears <- round(as.numeric(dimnames(Effort)$Year), 4)
  EffortSims  <- dimnames(Effort)$Sim

  MP <- function(Data) {
    ts <- match(round(Data@Misc$AdviceYear, 4), EffortYears)
    if (is.na(ts))
      return(Advice())
    sim <- if (length(EffortSims) == 1) 1L else match(as.character(Data@Misc$Sim), EffortSims)
    if (is.na(sim))
      cli::cli_abort("Simulation {Data@Misc$Sim} is not in the {.cls hist} object passed to {.fn RealisedMP}.")
    Advice(Effort = Effort[sim, ts, ], EffType = 'Abs')
  }
  class(MP) <- 'mp'
  attr(MP, 'EverySeason') <- TRUE
  MP
}

# ---- internal ----

# number of calendar years moved to the projection period
.CheckBacktestYear <- function(CurrentYear, OldCurrentYear, YearsHist) {
  First <- floor(min(YearsHist))
  if (!is.numeric(CurrentYear) || length(CurrentYear) != 1 || !is.finite(CurrentYear) ||
      CurrentYear %% 1 != 0)
    cli::cli_abort("{.arg CurrentYear} must be a single whole year.", call = NULL)
  if (CurrentYear < First || CurrentYear > OldCurrentYear)
    cli::cli_abort(c(
      "{.arg CurrentYear} ({CurrentYear}) must be within the historical period ({First}-{OldCurrentYear}).",
      "i" = "At least one historical year must remain."
    ), call = NULL)
  OldCurrentYear - CurrentYear
}

.CheckBacktestPYear <- function(pYear, pYearMax) {
  if (is.null(pYear))
    return(pYearMax)
  if (!is.numeric(pYear) || length(pYear) != 1 || !is.finite(pYear) || pYear %% 1 != 0 || pYear < 1)
    cli::cli_abort("{.arg pYear} must be a single positive whole number.", call = NULL)
  if (pYear > pYearMax)
    cli::cli_abort(c(
      "{.arg pYear} ({pYear}) extends past the end of the projection period of {.arg Hist} ({pYearMax} year{?s} from {.arg CurrentYear}).",
      "i" = "Increase {.code pYear} in the {.cls om} object and re-run {.fn Simulate} for a longer projection period."
    ), call = NULL)
  pYear
}

# original final historical time step and the realised effort of the moved time steps
.RecordBacktest <- function(Hist, LastStep, OrigLast) {
  Prev   <- Hist@OM@Misc$Backtest
  Moved  <- .KeepYearsAfter(Hist@Effort, LastStep)
  Effort <- Moved
  if (!is.null(Prev$Effort)) {
    n <- max(dim(Moved)[1], dim(Prev$Effort)[1])
    Effort <- abind::abind(ExtendSims(Moved, n), ExtendSims(Prev$Effort, n), along = 2, use.dnns = TRUE)
  }
  Hist@OM@Misc$Backtest <- list(CurrentYear  = Prev$CurrentYear %||% Hist@OM@CurrentYear,
                                LastTimeStep = Prev$LastTimeStep %||% OrigLast,
                                Effort       = Effort)
  Hist
}

.KeepYearsAfter <- function(array, LastYear) {
  TSind <- match("Year", names(dimnames(array)))
  idx <- as.numeric(dimnames(array)[[TSind]]) > LastYear + 1e-8
  do.call(`[`, c(list(array), .MakeDimIndex(idx, array, TSind), list(drop = FALSE)))
}

# realised recruitment deviations of the moved time steps go before the projection deviations
.BacktestRecDevs <- function(SRR, LastStep, OrigLast) {
  Hist <- .DropDataYearsAfter(SRR@RecDevHist, OrigLast)
  Proj <- SRR@RecDevProj
  n    <- max(dim(Hist)[1], dim(Proj)[1])
  Hist <- ExtendSims(Hist, n)
  Moved <- .KeepYearsAfter(Hist, LastStep)
  SRR@RecDevHist <- .DropDataYearsAfter(Hist, LastStep)
  SRR@RecDevProj <- if (is.null(Proj)) Moved else
    abind::abind(Moved, ExtendSims(Proj, n), along = 2, use.dnns = TRUE)
  SRR
}

# realised numbers-at-age deviations of the moved time steps go before the projection deviations
.BacktestNDev <- function(PE, LastStep, OrigLast) {
  if (is.null(PE@NDevHist)) return(PE)
  Hist <- .DropDataYearsAfter(PE@NDevHist, OrigLast)
  Proj <- PE@NDevProj
  n    <- max(dim(Hist)[1], dim(Proj)[1])
  Hist <- ExtendSims(Hist, n)
  Moved <- .KeepYearsAfter(Hist, LastStep)
  PE@NDevHist <- .DropDataYearsAfter(Hist, LastStep)
  PE@NDevProj <- if (is.null(Proj)) Moved else
    abind::abind(Moved, ExtendSims(Proj, n), along = 3, use.dnns = TRUE)
  PE
}

# `Until`: observations after it (projection years supplied in OM@Data) are kept
.BacktestData <- function(Data, LastStep, Until = Inf) {
  if (length(Data@Years))
    Data@Years <- Data@Years[Data@Years <= LastStep + 1e-8 | Data@Years > Until + 1e-8]
  Data <- .DropDataYearsAfter(Data, LastStep, Until)
  if (!is.null(Data@YearLH) && Data@YearLH > LastStep)
    Data@YearLH <- floor(LastStep)
  Data
}

.SetBacktestYears <- function(OM, nYear, pYear, CurrentYear) {
  OM@nYear       <- nYear
  OM@pYear       <- pYear
  OM@CurrentYear <- CurrentYear
  YearsAll <- CalcYears(nYear, pYear, CurrentYear, OM@Seasons)
  OM@Years <- YearsAll
  SetYears <- \(x) {
    x@nYear       <- nYear
    x@pYear       <- pYear
    x@CurrentYear <- CurrentYear
    x@Years       <- YearsAll
    x
  }
  OM@Stock <- purrr::map(OM@Stock, SetYears)
  OM@Fleet <- purrr::map(OM@Fleet, \(FleetList) purrr::map(FleetList, SetYears))
  OM
}

# allocations derived from recent history are derived again when projected
.ResetDerivedAllocations <- function(OM) {
  Derived <- OM@Misc$DerivedAllocation
  for (sl in names(Derived)) {
    Alloc <- methods::slot(OM, sl)
    Reset <- intersect(Derived[[sl]], names(Alloc))
    if (!length(Reset)) next
    Alloc[Reset] <- list(NULL)
    methods::slot(OM, sl) <- Alloc
  }
  OM
}

# life-history/exploitation snapshots for the new final historical year; DataOM rebuilt from the cut dynamics
.BacktestObservedData <- function(Hist) {
  HistYears <- Years(Hist, 'Historical')
  Observed  <- .GenerateObservedBiology(Hist, HistYears)
  Complexes <- Hist@OM@Complexes
  StockNms  <- StockNames(Hist@OM)
  FleetNms  <- FleetNames(Hist@OM)
  nSim      <- Hist@OM@nSim
  DataOM    <- .ResolveDataOM(Hist@OM@Control$DataOM)

  for (x in seq_along(Hist@Data)) {
    for (i in seq_along(Hist@Data[[x]])) {
      Data <- Hist@Data[[x]][[i]]
      if (!is.null(Observed$LH) || !is.null(Observed$Ex)) {
        Base   <- if (length(Hist@OM@Data) >= i && !is.null(Hist@OM@Data[[i]])) Hist@OM@Data[[i]] else new('data')
        Stocks <- StockNms[Complexes[[i]]]
        Data@LifeHistory  <- .GenHistDataLifeHistory(x, Base, Observed$LH[[i]], Stocks, nSim)
        Data@Exploitation <- .GenHistDataExploitation(x, Base, Observed$Ex[[i]], Stocks, FleetNms, nSim)
      }
      if (!is.null(Data@Misc$DataOM))
        Data <- .AddPopDyn(Data, Hist, x, DataOM = DataOM)
      Hist@Data[[x]][[i]] <- Data
    }
  }
  Hist
}

.BacktestFCurrent <- function(Hist, LastStep) {
  if (is.null(Hist@Reference@MSY) || is.null(Hist@Reference@MSY@Misc$FCurrent))
    return(Hist)
  RefYears <- Hist@OM@Control$RefYears
  if (is.null(RefYears) || any(RefYears > LastStep + 1e-8))
    RefYears <- LastStep
  Hist@Reference@MSY@Misc$FCurrent <- .FCurrentApical(Hist, RefYears) |> ReduceDims()
  Hist
}

# realised effort [Sim, Year, Fleet] of the historical and backtested time steps; Sim labelled by global sim
.RealisedEffort <- function(Hist) {
  Effort <- Hist@Effort
  Stored <- Hist@OM@Misc$Backtest$Effort
  n <- max(dim(Effort)[1], if (!is.null(Stored)) dim(Stored)[1])
  Effort <- ExtendSims(Effort, n)
  if (!is.null(Stored))
    Effort <- abind::abind(Effort, ExtendSims(Stored, n), along = 2, use.dnns = TRUE)
  if (n > 1)
    dimnames(Effort)$Sim <- .GlobalSim(Hist@OM, seq_len(n))
  Effort
}

# index qInc counts from the final historical time step, the original one for a backtested object
.qIncElapsed <- function(OM, Year) {
  Base <- OM@Misc$Backtest$LastTimeStep %||% max(Years(OM, 'Historical'))
  pmax(0, Year - Base)
}
