#' Generate Fishery Data for a single projection time step
#'
#' Internal wrapper function to generate projection fishery data
#' for a single timestep. Existing data will not be replaced with simulated data
#'
#'
#' @param Proj A `hist` object populated with fishery dynamics up to `Year`
#' @param Year The 'current' year when the function is being called
#' @param YearsHist Numeric vector of historical years
#' @param YearsProj Numeric vector of projection years
#' @param DataYear The year to generate data for. Defaults to the time-step
#'   before `Year`.
#'
#' By default, generates data up to the time-step before `Year`:
#'
#'  * `YearsAll <- c(YearsHist, YearsProj)`
#'  * `TSIndex <- match(Year, YearsAll) - 1`
#'  * `DataYear <- YearsAll[TSIndex]`
#'
#' @return Updated `hist` object with `Hist@Data` updated with the simulated data
#'
#' @keywords internal
.GenerateProjectionData <- function(Proj, Year, YearsHist, YearsProj, DataYear = NULL) {

  YearsAll <- c(YearsHist, YearsProj)
  if (is.null(DataYear))
    DataYear <- YearsAll[match(Year, YearsAll) - 1]

  nSim <- Proj@OM@nSim
  nArea <- nArea(Proj)

  FleetNames <- FleetNames(Proj@OM)
  StockNames <- StockNames(Proj@OM)

  # replicate if only 1 sim for historical
  if (length(Proj@Data) == 1) {
    Proj@Data <- replicate(nSim, Proj@Data)
    names(Proj@Data) <- seq_len(nSim)
  }

  if (!length(Proj@Data)) return(Proj)

  Complexes <- Proj@OM@Complexes

  for (i in seq_along(Complexes)) {
    stocks <- Complexes[[i]]
    Data1  <- Proj@Data[[1]][[i]]

    # data already exists for this time step
    if (max(Data1@Years) >= DataYear) next

    NewYear <- !DataYear %in% Data1@Years
    AreaViews <- if (.DataHasArea(Data1)) .HistAreaViews(Proj)

    EffortAll   <- .GenProjByArea(Proj, AreaViews, i, 'Effort', \(P, a)
      .GenProjDataEffort(P, DataYear, YearsAll, i, nSim))
    LandingsAll <- .GenProjByElement(Proj, i, stocks, 'Landings', \(P, st)
      .GenProjByArea(P, AreaViews, i, 'Landings', \(PA, a)
        .GenProjDataCatch(PA, DataYear, YearsAll, i, st, nSim, type = 'Landings')))
    DiscardsAll <- .GenProjByElement(Proj, i, stocks, 'Discards', \(P, st)
      .GenProjByArea(P, AreaViews, i, 'Discards', \(PA, a)
        .GenProjDataCatch(PA, DataYear, YearsAll, i, st, nSim, type = 'Discards')))
    CPUEAll     <- .GenProjByElement(Proj, i, stocks, 'CPUE', \(P, st)
      .GenProjDataIndex(P, DataYear, YearsAll, i, st, StockNames, FleetNames, nSim, type = 'CPUE'))
    SurveyAll   <- .GenProjByElement(Proj, i, stocks, 'Survey', \(P, st)
      .GenProjDataIndex(P, DataYear, YearsAll, i, st, StockNames, FleetNames, nSim, type = 'Survey'))
    CompTypes <- c('LandingsAtAge', 'DiscardsAtAge', 'LandingsAtSize', 'DiscardsAtSize',
                   'SurveyAtAge', 'SurveyAtSize')
    CompAll   <- purrr::map(CompTypes, \(type) .GenProjByArea(Proj, AreaViews, i, type, \(P, a)
      .GenProjDataComp(P, DataYear, YearsAll, i, stocks, nSim, type, Area = a))) |>
      stats::setNames(CompTypes)

    for (x in seq_len(nSim)) {
      Data <- Proj@Data[[x]][[i]]

      if (NewYear) Data@Years <- c(Data@Years, DataYear)

      Data@Effort         <- EffortAll[[x]]
      Data@Landings       <- LandingsAll[[x]]
      Data@Discards       <- DiscardsAll[[x]]
      Data@CPUE           <- CPUEAll[[x]]
      Data@Survey         <- SurveyAll[[x]]
      for (type in CompTypes)
        slot(Data, type) <- CompAll[[type]][[x]]

      Proj@Data[[x]][[i]] <- Data
    }
  }  # end loop over stocks/complexes

  Proj
}



