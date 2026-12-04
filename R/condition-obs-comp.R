#' Condition Composition Observation Error from Observed Data
#'
#' Internal function to condition [compobs-class] observation error parameters
#' from observed age or size composition data. Populates `Shift` (per-bin
#' systematic log-proportion residual), `ESS` (effective sample size), and
#' `SampleSize` for each fleet or survey where observed composition data are
#' available.
#'
#' @param Hist A [Hist()] object populated with historical fishery dynamics.
#' @param FisheryData A [Data()] object containing real fishery composition
#'   data.
#' @param HistYears Numeric vector of historical years.
#' @param ProjYears Numeric vector of projection years.
#' @param stocks Integer vector of stock indices in the complex.
#' @param i Integer index of the observed data set.
#' @param type Character; one of `"LandingsAtAge"`, `"DiscardsAtAge"`,
#'   `"LandingsAtSize"`, `"DiscardsAtSize"`, `"SurveyAtAge"`, or
#'   `"SurveyAtSize"`.
#' @param RecentYears Number of most recent calendar years with observed data
#'   used to estimate `Shift` and the projection `ESS`
#'   (`SimControl(CompRecentYears)`); all time steps of those years are used.
#'
#' @details
#'
#' ## OM-Predicted Compositions
#'
#' True catch-at-age or catch-at-size is aggregated over the stocks of the
#' data element and over areas (see [GenDataComp]); survey compositions are
#' predicted from the survey's selected numbers. The prediction is summed
#' into the bins of the data (`Classes`; see the Bins section of
#' [CompData()]). In each year, the first and last bins with observations
#' (non-`NA`) hold the tails: the predicted classes below the first are added
#' to it and those above the last to it, as for compositions with
#' accumulated tails (e.g. SS3 tail compression). Bins with `NA` between them
#' have no fish.
#'
#' Predicted proportions \eqn{\hat{p}_{s,t,b}} are computed by normalising
#' within each simulation and year.
#'
#' ## Shift and ESS
#'
#' Per simulation, `Shift` is constant over years:
#' \eqn{\mathrm{Shift}_b = \log(\sum_t w_t o_{t,b} / \sum_t w_t \hat{p}_{t,b})}
#' over the last `RecentYears` years with observed data, where \eqn{o} are the
#' observed proportions and \eqn{w_t} the effective sample size of year
#' \eqn{t}. The effective sample size of each year is the McAllister-Ianelli
#' estimate
#' \eqn{\sum_b e_b (1 - e_b) / \sum_b (o_b - e_b)^2}, capped at the year's
#' sample size, where \eqn{e} is the prediction tilted by `Shift`
#' (\eqn{e_b \propto \hat{p}_b \exp(\mathrm{Shift}_b)}). `Shift` is first
#' estimated with equal weights, then once more with the resulting effective
#' sample sizes.
#'
#' `SampleSize` in projection years is the sample size of the last year with
#' observed data. `ESS` in projection years is `SampleSize` times the ratio
#' \eqn{r = \sum_t \sum_b e_{t,b} (1 - e_{t,b}) / n_t \, / \sum_t \sum_b (o_{t,b} - e_{t,b})^2}
#' over the last `RecentYears` years with observed data (\eqn{n_t} the sample
#' size), capped at 1. User-supplied `SampleSize`, `ESS`,
#' or `Shift` replace these values in projection years.
#'
#' `Theta` is set to 1 in every year where `ESS` is estimated, i.e. all
#' historical years and, unless `ESS` is user-supplied, all projection years.
#' A user `Theta` that is dropped is kept in `Misc$UserTheta` and reported as
#' a warning.
#'
#' ## Stock-specific data
#'
#' When the composition slot of `FisheryData` is a list named by the complex
#' and/or stocks (see [data-class]), each element is conditioned against the
#' predicted composition of its stocks, and the [compobs-class] slot of the
#' `obs` object becomes a list with the same names. A fleet that is `Joint` in
#' several stock elements is conditioned as one sample over the classes of all
#' those elements: `SampleSize` and `ESS` are shared, and `Shift` is split back
#' to each element.
#'
#' @return `Hist` with `SampleSize`, `Shift`, `ESS` and `Theta` populated in the
#'   relevant [compobs-class] slots of `Hist@OM@Obs[[i]]` for each fleet or
#'   survey where observed composition data are available.
#'
#' @keywords internal
.ConditionObsComp <- function(Hist,
                              FisheryData,
                              HistYears,
                              ProjYears,
                              stocks,
                              i,
                              type = c('LandingsAtAge', 'DiscardsAtAge',
                                       'LandingsAtSize', 'DiscardsAtSize',
                                       'SurveyAtAge', 'SurveyAtSize'),
                              RecentYears = 10) {

  type     <- match.arg(type)
  Complex  <- names(Hist@OM@Complexes)[i]
  DataEls  <- .SlotElements(slot(FisheryData, type), Complex)
  DataEls  <- DataEls[!purrr::map_lgl(DataEls, EmptyObject)]
  if (!length(DataEls))
    return(Hist)

  isAge    <- .CompIsAge(type)
  BinDim   <- if (isAge) 'Age' else 'Class'
  nSim     <- nSim(Hist)
  YearsAll <- c(HistYears, ProjYears)
  StockNms <- StockNames(Hist@OM)
  ElNames  <- purrr::map(DataEls, \(cd) dimnames(cd@Value)[[2]] %||% cd@Name)
  Names    <- intersect(unique(unlist(ElNames)), names(Hist@OM@Obs[[i]]))

  for (nm in Names) {
    ObsSlot <- slot(Hist@OM@Obs[[i]][[nm]], type)
    ElsNm   <- names(DataEls)[purrr::map_lgl(ElNames, \(x) nm %in% x)]
    BaseObs <- purrr::map(ElsNm, \(el) .ElementObs(ObsSlot, el) %||% new('compobs')) |>
      stats::setNames(ElsNm)
    Units   <- .CompSampleUnits(ElsNm, purrr::map_lgl(ElsNm, \(el) .IsJointData(DataEls[[el]], nm)),
                                Complex)
    Conditioned <- list()

    for (Unit in Units) {
      CompObs   <- BaseObs[[Unit[1]]]
      CondYears <- intersect(CompObs@Years %||% HistYears, HistYears)
      if (!length(CondYears)) next

      Pred <- purrr::map(Unit, \(el) {
        elStocks <- .ElementStocks(el, Complex, StockNms, stocks)
        .TrueComp(Hist, type, elStocks, nm, CondYears, seq_len(nSim),
                  Classes = .CompClasses(DataEls[[el]], nm))
      }) |> stats::setNames(Unit)
      if (any(purrr::map_lgl(Pred, is.null))) next
      nBin <- purrr::map_int(Pred, \(p) dim(p)[2])

      ObsCounts <- purrr::map(Unit, \(el) {
        Value <- DataEls[[el]]@Value
        yr <- match(as.character(CondYears), dimnames(Value)[[1]])
        matrix(Value[yr, match(nm, ElNames[[el]]), seq_len(nBin[[el]])], nrow = length(CondYears))
      }) |> stats::setNames(Unit)
      # the first and last reported bins of a year hold the tails (e.g. SS3 tail compression)
      Pred <- purrr::imap(Pred, \(p, el) .LumpCompTails(p, .CompTailRange(ObsCounts[[el]])))
      ObsCounts <- do.call(cbind, unname(ObsCounts))
      PredAll   <- abind::abind(Pred, along = 2, use.dnns = TRUE)
      BinNames  <- unlist(purrr::map(Pred, \(p) dimnames(p)[[2]]), use.names = FALSE)
      dimnames(ObsCounts) <- list(Year = CondYears, Bin = BinNames)

      UnitObs <- .ConditionCompUnit(CompObs, ObsCounts, PredAll, CondYears, ProjYears, YearsAll,
                                    BinNames, BinDim, nSim, RecentYears,
                                    Label = paste(type, "of", nm))
      if (is.null(UnitObs)) next

      Split <- rep(Unit, nBin)
      for (el in Unit) {
        ObsEl <- BaseObs[[el]]
        ObsEl@SampleSize <- UnitObs@SampleSize
        ObsEl@ESS        <- UnitObs@ESS
        ObsEl@Theta      <- UnitObs@Theta
        ObsEl@Misc$UserTheta <- UnitObs@Misc$UserTheta
        ObsEl@Shift      <- UnitObs@Shift[, , Split == el, drop = FALSE]
        if (length(Unit) > 1) ObsEl@Joint <- TRUE
        Conditioned[[el]] <- ObsEl
      }
    }
    if (!length(Conditioned)) next

    if (!is.list(ObsSlot) && identical(names(Conditioned), Complex) && length(DataEls) == 1) {
      ObsSlot <- Conditioned[[1]]
    } else {
      Others  <- if (is.list(ObsSlot)) ObsSlot[setdiff(names(ObsSlot), names(Conditioned))] else list()
      ObsSlot <- c(Conditioned, Others)
    }
    slot(Hist@OM@Obs[[i]][[nm]], type) <- ObsSlot
  }

  Hist
}

# SampleSize, Shift and ESS of one sample of compositions:
# ObsCounts [nCondYear x nBin], PredCatch [nSim x nBin x nCondYear]
.ConditionCompUnit <- function(CompObs, ObsCounts, PredCatch, CondYears, ProjYears, YearsAll,
                               BinNames, BinDim, nSim, RecentYears = 10,
                               Label = "Compositions") {
  nProjTS    <- length(ProjYears)
  nYearsAll  <- length(YearsAll)
  nCondYears <- length(CondYears)
  nBin       <- length(BinNames)

  UserSS    <- if (.UserSupplied(CompObs, "SampleSize")) .ProjYearValues(CompObs@SampleSize, nSim, ProjYears)
  UserESS   <- if (.UserSupplied(CompObs, "ESS")) .ProjYearValues(CompObs@ESS, nSim, ProjYears)
  UserShift <- if (.UserSupplied(CompObs, "Shift")) CompObs@Shift

  ObsTotals <- rowSums(ObsCounts, na.rm = TRUE)
  valid_yrs <- which(ObsTotals > 0 & !is.na(ObsTotals))
  if (length(valid_yrs) == 0) return(NULL)
  # classes not reported in a sampled year have no fish
  ObsCounts[valid_yrs, ][is.na(ObsCounts[valid_yrs, ])] <- 0

  # Projection years hold the last year with observed data unless user-supplied
  ProjSS <- UserSS %||% matrix(ObsTotals[max(valid_yrs)], 1, nProjTS)
  CompObs@SampleSize <- cbind(matrix(ObsTotals, nrow(ProjSS), nCondYears, byrow = TRUE), ProjSS)
  dimnames(CompObs@SampleSize) <- list(Sim = seq_len(nrow(ProjSS)), Year = c(CondYears, ProjYears))

  ObsProp <- ObsCounts / ObsTotals
  ObsProp[ObsTotals == 0 | is.na(ObsTotals), ] <- NA

  PredTotals <- apply(PredCatch, c(1, 3), sum)
  PredTotals[PredTotals <= 0 | !is.finite(PredTotals)] <- NA
  PredProp   <- sweep(PredCatch, c(1, 3), PredTotals, '/')

  Shift  <- matrix(NA_real_, nSim, nBin)
  NHat   <- matrix(NA_real_, nSim, nCondYears)
  ESSRat <- rep(NA_real_, nSim)
  for (s in seq_len(nSim)) {
    Use <- intersect(valid_yrs, which(!is.na(PredTotals[s, ])))
    if (!length(Use)) next
    YearOf <- .CalendarYear(as.numeric(CondYears[Use]))
    Window <- Use[YearOf %in% utils::tail(unique(YearOf), RecentYears)]
    Fit    <- .CompShiftESS(ObsProp[Use, , drop = FALSE],
                            matrix(PredProp[s, , Use], nBin),
                            ObsTotals[Use], match(Window, Use))
    Shift[s, ]   <- Fit$Shift
    NHat[s, Use] <- Fit$NHat
    ESSRat[s]    <- Fit$Ratio
  }

  ShiftArray <- array(rep(Shift, each = nYearsAll), dim = c(nYearsAll, nSim, nBin)) |>
    aperm(c(2, 1, 3))
  dimnames(ShiftArray) <- stats::setNames(list(seq_len(nSim), YearsAll, BinNames),
                                          c('Sim', 'Year', BinDim))
  ProjInd <- match(as.character(ProjYears), as.character(YearsAll))
  if (!is.null(UserShift))
    ShiftArray[, ProjInd, ] <- .PopulateObsShift(UserShift, nSim, YearsAll, BinNames,
                                                 BinDim)[, ProjInd, , drop = FALSE]
  CompObs@Shift <- ShiftArray

  yr_ind_all <- match(as.character(CondYears), as.character(YearsAll))
  ESSArray <- array(NA_real_, dim = c(nSim, nYearsAll),
                    dimnames = list(Sim = seq_len(nSim), Year = YearsAll))
  ESSArray[, yr_ind_all] <- NHat
  # Years without an estimate take the nearest earlier valid year, else the first valid year
  ESSArray[] <- t(apply(ESSArray, 1, \(ess) rev(.CarryForwardLOCF(rev(.CarryForwardLOCF(ess))))))
  ESSArray[, ProjInd] <- if (!is.null(UserESS)) {
    UserESS
  } else {
    ProjSS[pmin(seq_len(nSim), nrow(ProjSS)), , drop = FALSE] * ESSRat
  }
  CompObs@ESS <- ESSArray

  # a conditioned ESS is already the realised effective sample size
  Theta <- .PopulateObsScalar(CompObs@Theta %||% 1, nSim, YearsAll, "Theta")
  Theta <- Theta[pmin(seq_len(nSim), nrow(Theta)), , drop = FALSE]
  dimnames(Theta) <- list(Sim = seq_len(nSim), Year = YearsAll)
  CondInd <- if (is.null(UserESS)) seq_len(nYearsAll) else setdiff(seq_len(nYearsAll), ProjInd)
  if (any(Theta[, CondInd] != 1)) {
    CompObs@Misc$UserTheta <- Theta
    .WarnThetaDropped(Label)
  }
  Theta[, CondInd] <- 1
  CompObs@Theta <- Theta
  CompObs
}

.WarnThetaDropped <- function(Label) {
  cli::cli_warn(c(
    "!" = "{Label}: {.field Theta} is not applied in years where {.field ESS} is estimated from the real data.",
    "i" = "Supply {.field ESS} to set the effective sample size of projection years; {.field Theta} then multiplies it."
  ))
  invisible(TRUE)
}

# ObsProp [nYear x nBin], PredProp [nBin x nYear], N [nYear]; ESS-weighted Shift over `Window`
.CompShiftESS <- function(ObsProp, PredProp, N, Window) {
  Obs  <- t(ObsProp)
  CalcShift <- function(w) {
    w <- w[Window]
    log(pmax(Obs[, Window, drop = FALSE] %*% w, 1e-8)) -
      log(pmax(PredProp[, Window, drop = FALSE] %*% w, 1e-8))
  }
  CalcExp <- function(Shift) {
    Exp <- PredProp * exp(as.numeric(Shift))
    sweep(Exp, 2, colSums(Exp), '/')
  }
  CalcNHat <- function(Exp) {
    NHat <- colSums(Exp * (1 - Exp)) / colSums((Obs - Exp)^2)
    NHat[!is.na(NHat) & NHat <= 0] <- NA
    pmin(NHat, N)
  }
  Shift <- CalcShift(rep(1, length(N)))
  NHat  <- CalcNHat(CalcExp(Shift))
  w     <- NHat
  w[!is.finite(w)] <- 0
  if (sum(w[Window]) > 0) {
    Shift <- CalcShift(w)
    NHat  <- CalcNHat(CalcExp(Shift))
  }
  # ratio of sums: the mean of per-year ratios is biased upward
  Exp   <- CalcExp(Shift)[, Window, drop = FALSE]
  Num   <- sum(colSums(Exp * (1 - Exp)) / N[Window], na.rm = TRUE)
  Den   <- sum((Obs[, Window, drop = FALSE] - Exp)^2, na.rm = TRUE)
  Ratio <- if (Den > 0) min(Num / Den, 1) else 1
  list(Shift = as.numeric(Shift), NHat = NHat, Ratio = Ratio)
}
