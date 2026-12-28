#' Import a conditioned operating model
#'
#' Creates an operating model from the result of `SAMtool::Condition()`. [Import()] calls this function for objects of class
#' `conditioned`.
#'
#' The operating model is the one provided to `Condition()`, or has the `Data`, `Stock` and `Fleet` objects provided to it. Only the
#' components that were estimated or set in the fit are replaced:
#'
#' - unfished recruitment, historical recruitment deviations, and initial numbers-at-age;
#' - steepness, natural mortality, and the hinge of the hockey-stick stock-recruitment relationship, if they were estimated;
#' - the autocorrelation of the recruitment deviations, if it was not specified;
#' - fishing effort, catchability, and selectivity of each fleet;
#' - selectivity of each index in the observation model;
#' - the `ESS` of the compositions in the observation model (see [CompObs()]), if it was set in `SAMtool::ConditionControl()` and the
#'   observation model does not have one.
#'
#' The final depletion is an outcome of the fit, so `Final` in [Depletion()] is removed. Retention and discard mortality are not part
#' of the fit, and all catch is retained.
#'
#' The parameters sampled for each simulation are those used in the fit.
#'
#' @param x An object returned by `SAMtool::Condition()`.
#' @param nSim Number of simulations. Default is that of the inputs to `Condition()`. If the model was fitted once for each simulation, it
#' cannot be larger than the number of fits.
#' @param pYear Number of projection years. Default is that of the inputs to `Condition()`.
#' @param silent Logical, whether to hide messages.
#' @return An [om()][om-class] object. The estimates are in `OM@Misc$Assessment`, for [CompareImport()].
#' @seealso [Import()], [CompareImport()]
#' @export
ImportCondition <- function(x, nSim = NULL, pYear = NULL, silent = FALSE) {
  .WithImportError('ImportCondition', {
    if (!inherits(x, 'conditioned'))
      cli::cli_abort('{.arg x} must be the object returned by {.fn SAMtool::Condition}.', call = NULL)
    Output <- x@Output
    nFit <- dim(Output$Number[[1]])[1]
    if (nFit > 1 && !is.null(nSim) && nSim > nFit)
      cli::cli_abort(c('x' = '{.arg nSim} ({nSim}) is larger than the number of fits ({nFit}).',
                       'i' = 'Each simulation has its own fit. Set {.arg nSim} in {.fn Condition}.'), call = NULL)
    OM <- .ConditionInputs(x, if (nFit == 1) nSim, pYear)
    Est <- ImportAssess(Output[setdiff(names(Output), 'Data')], nSim = nSim(OM), pYear = pYear(OM), Seed = OM@Seed,
                        populate = FALSE, silent = TRUE)

    if (!silent)
      cli::cli_alert_info('Creating the operating model from the inputs and the estimates of {.fn Condition}.')
    .WarnMaximumEffort(OM)
    for (st in StockNames(OM)) {
      OM@Stock[[st]] <- .ReplaceEstimatedStock(OM@Stock[[st]], Est@Stock[[st]], Output, st)
      OM@Fleet[[st]] <- .ReplaceEstimatedFleets(OM@Fleet[[st]], Est@Fleet[[st]], FleetNames(Est))
    }
    OM <- .SetConditionIndexSel(OM, Output$Misc, nSim(OM))
    OM <- .SetConditionESS(OM, Output$Misc)
    OM@maxF <- max(OM@maxF, Est@maxF)
    OM@Misc$Assessment <- Est@Misc$Assessment

    OM <- if (nStock(OM) > 1 && !length(OM@Herm)) {
      StandardizeEffort(OM, populate = TRUE, record_assumption = FALSE)
    } else {
      PopulateOM(OM, silent = TRUE)
    }
    .CheckConditionInputs(OM, Output)
    if (nFit > 1 && !is.null(nSim) && nSim < nFit) {
      OM@Misc$Assessment <- NULL
      OM <- Subset(OM, Sims = seq_len(nSim))
      OM@Misc$Assessment <- .SubsetOutputSims(Est@Misc$Assessment, nSim)
    }
    OM
  })
}

.ConditionInputs <- function(x, nSim, pYear) {
  OM <- x@OM
  if (!is.null(nSim)) OM@nSim <- nSim
  if (!is.null(pYear)) OM@pYear <- pYear
  Stocks <- StockNames(OM)
  Fleets <- x@Output$Fleets
  OM@Stock <- .ConvertToList(OM@Stock) |> stats::setNames(Stocks)
  OM@Fleet <- lapply(stats::setNames(seq_along(Stocks), Stocks), function(i) {
    FleetList <- .ConvertToList(OM@Fleet)
    if (!isS4(FleetList[[1]])) FleetList <- .ConvertToList(FleetList[[min(i, length(FleetList))]])
    stats::setNames(FleetList, Fleets)
  })
  class(OM@Stock) <- 'StockList'
  class(OM@Fleet) <- 'StockFleetList'
  for (st in Stocks) {
    OM@Stock[[st]]@nSim <- OM@nSim
    OM@Stock[[st]]@pYear <- OM@pYear
    class(OM@Fleet[[st]]) <- 'FleetList'
  }
  OM
}

# The output for the first simulations: arrays with a Sim dimension, and stock-recruit parameters by simulation
.SubsetOutputSims <- function(x, nSim) {
  First <- \(v) if (is.null(dim(v))) utils::head(v, nSim) else v
  x <- .SubsetSim(x, seq_len(nSim))
  x$SRR <- lapply(x$SRR, function(S) {
    S$Pars <- lapply(S$Pars, First)
    for (nm in c('R0', 'SD', 'AC'))
      if (!is.null(S[[nm]])) S[[nm]] <- First(S[[nm]])
    S
  })
  x
}

.ReplaceEstimatedStock <- function(Stock, Est, Output, st) {
  Estimated <- Output$Misc$Estimated[[st]]
  SRR <- Stock@SRR
  AlphaBeta <- .HasAlphaBeta(SRR)
  if (AlphaBeta || Estimated$h || Estimated$Shape)
    SRR@Pars <- Est@SRR@Pars
  SRR@R0 <- Est@SRR@R0
  SRR@RecDevInit <- Est@SRR@RecDevInit
  SRR@RecDevHist <- Est@SRR@RecDevHist
  if (is.null(SRR@AC))
    SRR@AC <- Est@SRR@AC
  if (is.null(SRR@SPFrom))
    SRR@SPFrom <- Est@SRR@SPFrom
  Stock@SRR <- SRR
  if (Estimated$M)
    Stock@NaturalMortality <- Est@NaturalMortality
  Stock@Depletion@Final <- NULL
  Stock@Depletion@Misc$InitialAtAge <- Est@Depletion@Misc$InitialAtAge
  # an unfished initial state is that of the fit
  if (length(Stock@Depletion@Initial) && all(Stock@Depletion@Initial >= 1))
    Stock@Depletion@Initial <- NULL
  Stock
}

.ReplaceEstimatedFleets <- function(FleetList, Est, FleetNames) {
  for (fl in FleetNames) {
    fleet <- FleetList[[fl]]
    fleet@Effort@Effort <- Est[[fl]]@Effort@Effort
    fleet@Catchability@Efficiency <- Est[[fl]]@Catchability@Efficiency
    fleet@Selectivity <- Est[[fl]]@Selectivity
    fleet@Retention <- methods::new('retention')
    fleet@DiscardMortality <- methods::new('discardmortality')
    if (length(fleet@WeightFleetSelected))
      fleet@WeightFleetRetained <- fleet@WeightFleetSelected
    FleetList[[fl]] <- fleet
  }
  FleetList
}

.SetConditionIndexSel <- function(OM, Misc, nSim) {
  for (u in names(Misc$Indices)) {
    for (Index in Misc$Indices[[u]]) {
      Sel <- Index$Selectivity
      if (is.null(Sel)) next
      IndexSelectivity(OM, Index$Name, Type = Index$Type, Complex = Misc$Complex[[u]]) <- Sel
    }
  }
  OM
}

# The effective sample size used in the fit, unless the observation model has its own
.SetConditionESS <- function(OM, Misc) {
  if (!length(unlist(Misc$ESS))) return(OM)
  Complexes <- .AddIndexComplexes(OM)
  if (EmptyObject(OM@Obs))
    OM@Obs <- MakeNamedList(names(Complexes), MakeNamedList(FleetNames(OM), new('obs')))
  AddESS <- \(x, Value) {
    if (is.null(x@ESS) || (!is.null(x@Misc$UserSupplied) && !.UserSupplied(x, 'ESS')))
      x@ESS <- Value
    x
  }
  for (u in names(Misc$ESS)) {
    cx <- Misc$Complex[[u]]
    for (type in names(Misc$ESS[[u]])) {
      Values <- Misc$ESS[[u]][[type]]
      for (nm in names(Values)) {
        obs <- OM@Obs[[cx]][[nm]] %||% Obs(Name = nm)
        x <- slot(obs, type)
        slot(obs, type) <- if (is.list(x)) lapply(x, AddESS, Values[[nm]]) else AddESS(x, Values[[nm]])
        OM@Obs[[cx]][[nm]] <- obs
      }
    }
  }
  OM
}

# The effort of the fit replaces that of the inputs
.WarnMaximumEffort <- function(OM) {
  Fleets <- unique(unlist(lapply(OM@Fleet, function(FleetList) {
    Set <- vapply(FleetList, \(fleet) any(!is.na(fleet@Effort@Maximum)), logical(1))
    names(FleetList)[Set]
  })))
  if (length(Fleets))
    cli::cli_warn(c('!' = '{.arg Maximum} effort of {.val {Fleets}} is relative to the estimated effort, which is 1 in the last year with fishing.',
                    'i' = 'Check the value with {.fn Maximum}.'), call = NULL)
  invisible(Fleets)
}

# The sampled biology must be that of the fit
.CheckConditionInputs <- function(OM, Output) {
  HistYears <- as.numeric(Output$Years)
  for (st in StockNames(OM)) {
    for (sl in c('Weight', 'Maturity', 'Fecundity', 'NaturalMortality')) {
      InOM <- Extend(slot(OM@Stock[[st]], sl)@MeanAtAge, nSim = nSim(OM), Years = HistYears) |> .ArraySubsetYear(HistYears)
      InFit <- Extend(Output[[sl]][[st]], nSim = nSim(OM), Years = HistYears) |> .ArraySubsetYear(HistYears)
      if (!isTRUE(all.equal(as.numeric(InOM), as.numeric(InFit), tolerance = 1e-6)))
        cli::cli_abort('{sl}-at-age of stock {.val {st}} differs between the operating model and the fit.', call = NULL)
    }
  }
  invisible(OM)
}
