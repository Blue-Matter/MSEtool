
#' Condition Observed Catch for a Stock or Stock Complex
#'
#' Internal function to condition observation error from observed catch (landings or
#' discards).
#'
#' Computes simulated catch in number or biomass across stocks and fleets,
#' derives fleet-specific bias and observation error, and generates
#' lognormal observation error for projection years.
#'
#'
#' @param Hist A [Hist()] object populated with historical fishery dynamics.
#' @param FisheryData A [Data()] object with real fishery data
#' @param HistYears Numeric vector of historical years
#' @param ProjYears Numeric vector of projection years
#' @param stocks Integer vector of stock indices in the complex
#' @param i Integer index of observed data set
#' @param type Character, either `Landings` or `Discards`
#'
#' @keywords internal
.ConditionObsCatch <- function(Hist,
                               FisheryData, 
                               HistYears,
                               ProjYears, 
                               stocks,    # stocks in this complex
                               i,         # observe data set number
                               type=c('Landings', 'Discards')) {
  
  type <- match.arg(type, c('Landings', 'Discards'))
  
  nHistTS <- length(HistYears)
  nProjTS <- length(ProjYears)
  nFleet <- nFleet(Hist)
  nSim <- nSim(Hist)
  
  fleetnames <- FleetNames(Hist)
  
  ObservedCatch_Fleet <- slot(FisheryData, type)@Value |> .AlignObsHistYears(HistYears)
  
  if (is.null(ObservedCatch_Fleet)) return(Hist)

  # catch number [stock] sim, age, year, fleet, area
  Sim_Catch_Number_List <- slot(Hist, paste0(type,'AtAge'))[stocks]
  
  # catch biomass - sim, year, fleet
  Sim_Catch_Biomass <- slot(Hist, type)[, stocks, , , drop = FALSE] |>
    .ArraySubsetYear(HistYears) |>
    apply(c('Sim', 'Year', 'Fleet'), sum)
  
  # catch number - sim, stock, year, fleet
  Sim_Catch_Number <- purrr::map(Sim_Catch_Number_List, \(catch_n_at_age_area) {
    
    # sum over areas
    catch_n_at_age <- SumOverArea(catch_n_at_age_area)
    # sum over ages
    SumOverAge(catch_n_at_age)
    
  }) |> List2Array('Stock', pos=2) |>
    apply(c('Sim', 'Year', 'Fleet'), sum)
  
  # Fleet Units 
  FleetUnits <- slot(FisheryData,type)@Units
  if (is.null(FleetUnits)) FleetUnits <- 'Biomass'
  nCol <- NCOL(ObservedCatch_Fleet)
  if (length(FleetUnits) != nCol) FleetUnits <- rep(FleetUnits, nCol)[seq_len(nCol)]
  
  # Loop over fleets and assign values to `Obs`
  for (fl in 1:nFleet) {
    fleet_name <-  fleetnames[fl]
    fl_ind <- match(fleet_name, colnames(ObservedCatch_Fleet))
    if (is.na(fl_ind)) next
    
    ObservedCatch <- ObservedCatch_Fleet[,fl_ind]
    if (all(is.na(ObservedCatch))) next
    CatchObs <- slot(Hist@OM@Obs[[i]][[fleet_name]], type)
   
    Units <- FleetUnits[fl_ind]
    if (is.na(Units))
      Units <- 'Biomass'
    CatchObs@Units <- Units

    if (.CatchUnitType(Units)=='Biomass') {
      SimValue <- Sim_Catch_Biomass[,,fl, drop=FALSE] |> abind::adrop(3)  
    } else {
      SimValue <- Sim_Catch_Number[,,fl, drop=FALSE] |> abind::adrop(3)  
    }

    CatchObs <- .ConditionBiasError(CatchObs, ObservedCatch, SimValue, HistYears, ProjYears, nSim,
                                    Label = paste(type, "of fleet", fleet_name),
                                    DataCV = .ObsDataCV(slot(FisheryData, type), fleet_name, HistYears))
    if (is.null(CatchObs)) next
    Hist <- .LogFallbackCV(Hist, CatchObs, paste(type, "of fleet", fleet_name), '.ConditionObsCatch')
    slot(Hist@OM@Obs[[i]][[fl]], type) <- CatchObs
  }
  
  Hist
}

# [HistYears x Fleet] observed values; NA in years with no row
.AlignObsHistYears <- function(Value, HistYears) {
  if (is.null(Value)) return(NULL)
  RowYears <- rownames(Value) %||% HistYears[seq_len(nrow(Value))]
  Out <- matrix(NA_real_, length(HistYears), ncol(Value),
                dimnames = list(Year = HistYears, Fleet = colnames(Value)))
  ind <- match(round(HistYears, 6), round(as.numeric(RowYears), 6))
  Out[!is.na(ind), ] <- Value[ind[!is.na(ind)], , drop = FALSE]
  Out
}

# [HistYears] CV reported with a real catch/effort series; NULL if none
.ObsDataCV <- function(DataObj, fleet_name, HistYears) {
  CV <- .AlignObsHistYears(DataObj@CV, HistYears)
  if (is.null(CV) || !fleet_name %in% colnames(CV)) return(NULL)
  CV[, fleet_name]
}

.NegligibleFraction <- 0.01

# values large enough relative to the series mean to condition on
.NonNegligible <- function(x, Fraction = .NegligibleFraction) x >= Fraction * mean(x)

# Bias, CV and [Sim x Year] Error of a catch/effort obs object; NULL if no years to condition on
.ConditionBiasError <- function(object, ObservedValue, SimValue, HistYears, ProjYears, nSim,
                                Label = class(object)[1], DataCV = NULL) {
  nHistTS  <- length(HistYears)
  SimValue <- .ArraySubsetYear(SimValue, HistYears)
  SimValue[SimValue < 0] <- 0

  CondInd <- which(!is.na(ObservedValue) & ObservedValue > 0)
  if (!is.null(object@Years))
    CondInd <- intersect(CondInd, which(round(HistYears, 6) %in% round(as.numeric(object@Years), 6)))
  if (!length(CondInd)) return(NULL)
  Keep <- .NonNegligible(ObservedValue[CondInd]) &
    .NonNegligible(colMeans(SimValue[, CondInd, drop = FALSE]))
  CondInd <- CondInd[Keep]
  object@Years <- HistYears[CondInd]

  ObsMat <- matrix(ObservedValue, nSim, nHistTS, byrow = TRUE)
  Ratio  <- ObsMat[, CondInd, drop = FALSE] / SimValue[, CondInd, drop = FALSE]
  Ratio[!is.finite(Ratio) | Ratio < 0.001] <- NA
  Bias <- rowMeans(Ratio, na.rm = TRUE)
  Bias[!is.finite(Bias)] <- 1

  if (.UserSupplied(object, "Bias")) {
    CondBias <- Bias
    Bias <- .SimValues(object@Bias, nSim)
    object@Misc$ConditionedBias <- .NameSims(CondBias, nSim)
    .WarnBiasMismatch(Bias, CondBias, Label)
  } else {
    object@Bias <- .NameSims(Bias, nSim)
  }

  ErrorHist <- ObsMat / (SimValue * Bias)
  ErrorHist[!is.finite(ErrorHist)] <- NA
  dimnames(ErrorHist) <- list(Sim = seq_len(nSim), Year = HistYears)

  LogError <- log(ErrorHist[, CondInd, drop = FALSE])
  LogError[!is.finite(LogError)] <- NA
  SD <- apply(LogError, 1, stats::sd, na.rm = TRUE)
  SD[!is.finite(SD)] <- 1E-6

  if (.UserSupplied(object, "CV")) {
    SD <- sdconv(1, .SimValues(object@CV, nSim))
  } else if (length(CondInd) < 2) {
    CV <- .FallbackCV(DataCV, CondInd)
    SD <- rep(sdconv(1, CV), nSim)
    object@CV <- .NameSims(rep(CV, nSim), nSim)
    object@Misc$CVSource <- if (CV > 0) 'data CV' else 'none'
  } else {
    object@CV <- .NameSims(sqrt(exp(SD^2) - 1), nSim)
  }

  ErrorProj <- .ProjObsError(object, SD, nSim, ProjYears)
  object@Error <- abind::abind(ErrorHist, ErrorProj, along = 2, use.dnns = TRUE)
  .RecordFilled(object)
}

.BiasTolerance <- 0.1

# CV of a series with one conditioned year: the reported data CV in that year, else over the series, else 0
.FallbackCV <- function(DataCV, CondInd) {
  CV <- DataCV[CondInd]
  if (!any(is.finite(CV) & CV > 0)) CV <- DataCV
  CV <- CV[is.finite(CV) & CV > 0]
  if (length(CV)) return(mean(CV))
  0
}

.LogFallbackCV <- function(Hist, object, Label, name) {
  Source <- object@Misc$CVSource
  if (is.null(Source)) return(Hist)
  CV <- signif(stats::median(object@CV), 3)
  Msg <- if (Source == 'data CV') {
    cli::format_inline("{Label}: one year of real data to condition on; the observation error {.field CV} ({CV}) is the CV reported with the data.")
  } else {
    cli::format_inline("{Label}: one year of real data to condition on and no CV reported with the data; projected data have no observation error ({.field CV} = 0). Set {.field CV} on the observation object to add it.")
  }
  .CaptureLog(Hist, string = Msg, name = name, type = 'assumption')
}

# a user Bias kept for projections changes the scale of the data from the conditioned history
.WarnBiasMismatch <- function(UserBias, CondBias, Label, Tolerance = .BiasTolerance) {
  Ratio <- UserBias / CondBias
  Off   <- is.finite(Ratio) & abs(Ratio - 1) > Tolerance
  if (!any(Off)) return(invisible(FALSE))
  cli::cli_warn(c(
    "!" = "{Label}: the user-supplied {.field Bias} differs from the {.field Bias} conditioned on the real data by more than {Tolerance * 100}% in {sum(Off)}/{length(Off)} simulation{?s} (median {signif(stats::median(UserBias[Off]), 3)} vs {signif(stats::median(CondBias[Off]), 3)}).",
    "i" = "The user-supplied value is used for projection years, so projected data change scale from the historical data. Leave {.field Bias} empty to use the conditioned value."
  ))
  invisible(TRUE)
}

# projection-year catch/effort observation error: user-supplied `Error`, else lognormal with log-scale `SD`
.ProjObsError <- function(object, SD, nSim, ProjYears) {
  if (.UserSupplied(object, "Error"))
    return(.ProjYearValues(object@Error, nSim, ProjYears))
  nProjTS <- length(ProjYears)
  SD <- rep_len(as.numeric(SD), nSim)
  ErrorProj <- exp(.SimDraws(\(i, n) stats::rnorm(n, -(SD[i]^2) / 2, SD[i]), nSim, nProjTS))
  dimnames(ErrorProj) <- list(Sim = seq_len(nSim), Year = ProjYears)
  ErrorProj
}
