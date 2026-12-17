
#' Condition Observation Error for Fishery Data
#'
#' Internal wrapper to condition all observed fishery data associated with
#' an operating model `Hist` object.
#'
#' Iterates over stock complexes and observed data sets, conditioning
#' life history, exploitation, landings, discards, CPUE, and survey indices
#' for historical years and generating observation error for projection years.
#'
#' @param Hist Operating model history object
#' @param silent Logical; if `TRUE`, suppress progress bars and status messages
#' @param EstimateBeta Logical. Estimate the index hyperstability/
#'   hyperdepletion parameter `Beta` by regression? If `FALSE` (default),
#'   `Beta` is fixed at `1` for indices without a user-supplied `Beta`.
#' @param CompRecentYears Number of most recent years with composition data
#'   used for the composition `Shift` and projection `ESS`; see [SimControl()].
#' @param CompShift `"AR1"` or `"constant"`; see [SimControl()].
#'
#' @keywords internal
.ConditionObs <- function(Hist, silent=FALSE, EstimateBeta=FALSE, CompRecentYears=10, CompShift='AR1') {

  HistYears <- Years(Hist,'H')
  ProjYears <- Years(Hist,'P')
  nSim <- Hist@OM@nSim

  Saved <- .SaveRNG()
  on.exit(.RestoreRNG(Saved), add = TRUE)

  FisheryDataList <- Hist@OM@Data
  nData <- length(FisheryDataList)

  if (nData < 1) return(Hist)

  Complexes <- Hist@OM@Complexes

  .MsgStep("Conditioning observation error to fishery data",
           "Conditioned observation error to fishery data for {.complex {names(FisheryDataList)}}", silent)

  nms <- ""
  show <- .MsgShowProgress(silent)
  if (show)
    id <- cli::cli_progress_bar(
      total  = nData,
      format = "Conditioning observation error [{cli::pb_current}/{cli::pb_total}]: {.complex {nms}}"
    )

  for (i in seq_along(FisheryDataList)) {

    nms         <- names(FisheryDataList)[i]
    stocks      <- Complexes[[i]]
    FisheryData <- FisheryDataList[[i]]
    .SetSeed(.ComplexDataSeed(Hist@OM, i, 'ConditionObs'))

    Hist <- .ConditionObsLifeHistory(Hist, FisheryData, HistYears, stocks, i)
    Hist <- .ConditionObsExploitation(Hist, FisheryData, HistYears, stocks, i)

    Hist <- .ConditionByArea(Hist, FisheryData, i, 'Effort', \(H, D)
      .ConditionObsEffort(H, D, HistYears, ProjYears, stocks, i), 'Effort')

    for (type in c('Landings', 'Discards'))
      Hist <- .ConditionByElement(Hist, FisheryData, i, stocks, type, \(H, D, st)
        .ConditionByArea(H, D, i, type, \(HA, DA)
          .ConditionObsCatch(HA, DA, HistYears, ProjYears, st, i, type = type), paste(st, collapse = '-')))

    for (type in c('CPUE', 'Survey'))
      Hist <- .ConditionByElement(Hist, FisheryData, i, stocks, type, \(H, D, st)
        .ConditionObsIndex(H, D, HistYears, ProjYears, st, i, type = type,
                           EstimateBeta = EstimateBeta, silent = silent))

    for (type in c('LandingsAtAge', 'DiscardsAtAge', 'LandingsAtSize', 'DiscardsAtSize',
                   'SurveyAtAge', 'SurveyAtSize'))
      Hist <- .ConditionByArea(Hist, FisheryData, i, type, \(H, D)
        .ConditionObsComp(H, D, HistYears, ProjYears, stocks, i, type,
                          RecentYears = CompRecentYears, ShiftMode = CompShift), 'Comp')

    if (show)
      cli::cli_progress_update(id=id)
  }

  Hist

}
