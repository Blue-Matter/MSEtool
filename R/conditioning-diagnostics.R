#' Summarize Observation Error Conditioned on Real Data
#'
#' Tabulates the observation error statistics estimated from the real fishery
#' data in `OM@Data` (see [Simulate()]), one block of rows per data series,
#' with the value used to generate data in the projection period and where it
#' came from. With an [mse-class] object, the statistics realised by the
#' historical data and by the data generated in the projection period are
#' added, so the two periods can be compared.
#'
#' @param object A [hist-class] or [mse-class] object.
#' @param type Character vector of data types to include: any of `"Landings"`,
#'   `"Discards"`, `"Effort"`, `"CPUE"`, `"Survey"`, `"LandingsAtAge"`,
#'   `"DiscardsAtAge"`, `"LandingsAtSize"`, `"DiscardsAtSize"`,
#'   `"SurveyAtAge"`, `"SurveyAtSize"`. Default `NULL` (all).
#' @param Fleets Character vector. Restrict to these fleet or survey names.
#'   Default `NULL` (all).
#' @param Complex Character vector. Restrict to these stock complexes
#'   (`names(object@OM@Complexes)`). Default `NULL` (all).
#'
#' @details
#' Each data series is compared with the operating model prediction of the same
#' quantity in the historical years that have observations. The statistics are:
#'
#' **Catch and effort** (`Landings`, `Discards`, `Effort`). The observation
#' model is \eqn{C^{obs}_t = b \, C_t \, \epsilon_t}, where \eqn{C_t} is the
#' operating model catch (or effort) and \eqn{\epsilon_t} is lognormal with mean
#' 1.
#' - `Bias` (\eqn{b}): mean of \eqn{C^{obs}_t / C_t} over the conditioned years.
#' - `CV`: the coefficient of variation of \eqn{\epsilon_t}.
#' - `AC`: lag-1 autocorrelation of \eqn{\log \epsilon_t}. Projection errors are
#'   independent, so the value used is `0`.
#'
#' **Indices** (`CPUE`, `Survey`). The observation model is
#' \eqn{I_t = q \, N_t^\beta \, \epsilon_t}, where \eqn{N_t} is the operating
#' model biomass or numbers selected by the index (see [IndicesObs()]).
#' - `q` (`Efficiency`): fitted by log-linear regression and multiplied by the
#'   mean of \eqn{\exp(\log \text{residual})}, so the historical errors have
#'   mean 1.
#' - `Beta` (\eqn{\beta}): fixed at 1 or estimated (see [EstimateBeta()]).
#' - `CV` and `AC`: from the standard deviation and lag-1 autocorrelation of the
#'   log residuals (see [CalcResidualStats()]). Projection errors are a
#'   lognormal AR(1) process with these values.
#'
#' **Compositions**. Projected compositions are sampled around the expected
#' proportions \eqn{e_{t,b} \propto \hat{p}_{t,b} \exp(\mathrm{Shift}_{t,b})},
#' where \eqn{\hat{p}_{t,b}} is the operating model proportion in bin \eqn{b}
#' (see [CompObs()]). For each year with observations, the effective sample
#' size is \eqn{\hat{N}_t = \sum_b e_{t,b}(1-e_{t,b}) / \sum_b (p_{t,b} -
#' e_{t,b})^2} (McAllister and Ianelli 1997), where \eqn{p_{t,b}} are the
#' observed proportions, capped at the number of fish sampled.
#' - `SampleSize`: number of fish sampled.
#' - `ESS`: effective sample size.
#' - `Shift AC` (time-varying `Shift` only; see [CompObs()]): lag-1
#'   autocorrelation of the scores of the yearly deviations on the `Shift`
#'   loading. `Value` is the AR(1) coefficient used for projection years,
#'   `Hist` the autocorrelation of the historical scores, and `Proj` that of
#'   the scores of the generated compositions on the same loading.
#' - `Shift AC noise 95%`: 95th percentile of the autocorrelation of the
#'   first principal component scores of compositions resampled with no time
#'   variation (around the constant `Shift` with each year's
#'   \eqn{\hat{N}_t}; 100 replicates for up to 10 simulations). A `Hist`
#'   value above it indicates persistent deviations.
#'
#' The columns are:
#' - `Value`: the value used to generate data in the projection period (median
#'   `[min, max]` across simulations when it varies).
#' - `Source`: `conditioned` (estimated from the real data), `user` (set on
#'   the `obs` object; it overrides the conditioned value), `fixed`, or
#'   `estimated`.
#' - `Hist` (`mse` only): the statistic realised by the historical data in the
#'   conditioned years.
#' - `Proj` (`mse` only): the statistic realised by the data generated in the
#'   projection period, calculated in the same way against the true operating
#'   model values of each simulation and management procedure.
#'
#' For catch, effort and indices, the realised `CV` is
#' \eqn{\sqrt{\exp(\sigma^2) - 1}}, where \eqn{\sigma} is the standard
#' deviation of the log ratio of the observed to the predicted value. For
#' compositions, the realised `ESS` is the mean \eqn{\hat{N}_t}.
#'
#' @return A `data.frame` with columns `Complex`, `Type`, `Fleet`, `Element`
#'   (the stock or complex the data belong to), `Years` (first-last year and
#'   number of years conditioned), `Statistic`, `Value`, `Source`, and, for an
#'   [mse-class] object, `Hist` and `Proj`. Returns `NULL` invisibly if no data
#'   series were conditioned.
#'
#' @references
#' McAllister, M.K. and Ianelli, J.N. 1997. Bayesian stock assessment using
#' catch-age data and the sampling-importance resampling algorithm. Canadian
#' Journal of Fisheries and Aquatic Sciences 54: 284-300.
#'
#' @seealso [PlotConditioning()], [ConditioningReport()], [IndexFitTable()]
#' @examples
#' \dontrun{
#' OM   <- Import("path/to/assessment")
#' Hist <- Simulate(OM)
#' ConditioningTable(Hist)
#'
#' MSE <- Project(Hist, MPs = "refFCurr")
#' ConditioningTable(MSE, type = "Survey")
#' }
#' @export
ConditioningTable <- function(object, type = NULL, Fleets = NULL, Complex = NULL) {
  .CheckClass(object, c('hist', 'mse'), 'object')
  object <- UpdateObject(object)
  Cond   <- .CondObjects(object)
  Series <- .CondSeries(Cond$Hist@OM, type, Fleets, Complex)
  if (is.null(Series)) {
    cli::cli_alert_info("No observation error was conditioned on real data.")
    return(invisible(NULL))
  }

  Out <- purrr::map_dfr(seq_len(nrow(Series)), \(r) {
    s <- Series[r, ]
    C <- .CondAreaView(Cond, s$Area)
    Rows <- switch(.CondClass(s$Type),
                   catch = .CondTableTS(C, s, .CondCatchRows),
                   index = .CondTableTS(C, s, .CondIndexRows),
                   comp  = .CondTableComp(C, s))
    if (is.null(Rows)) return(NULL)
    data.frame(Complex = s$Complex, Type = s$Type, Fleet = .CondFleetLabel(s), Element = s$Element,
               Rows, stringsAsFactors = FALSE)
  })
  if (is.null(Cond$MSE))
    Out <- Out[, setdiff(names(Out), c('Hist', 'Proj')), drop = FALSE]
  if (all(Out$Element == Out$Complex))
    Out$Element <- NULL
  rownames(Out) <- NULL
  Out
}

# ---- series and objects ----

.CondCatchTypes <- c('Landings', 'Discards', 'Effort')
.CondIndexTypes <- c('CPUE', 'Survey')
.CondCompTypes  <- c('LandingsAtAge', 'DiscardsAtAge', 'LandingsAtSize', 'DiscardsAtSize',
                     'SurveyAtAge', 'SurveyAtSize')

.CondClass <- function(type) {
  if (type %in% .CondCatchTypes) return('catch')
  if (type %in% .CondIndexTypes) return('index')
  'comp'
}

# the hist object (historical data and conditioned obs) and, for an mse, the mse
.CondObjects <- function(object) {
  if (methods::is(object, 'mse'))
    return(list(Hist = Hist(object), MSE = object))
  list(Hist = object, MSE = NULL)
}

# one row per conditioned data series, and per area for data held by area; joint compositions are one series
.CondSeries <- function(OM, type = NULL, Fleets = NULL, Complex = NULL) {
  Types <- c(.CondCatchTypes, .CondIndexTypes, .CondCompTypes)
  if (!is.null(type)) {
    bad <- setdiff(type, Types)
    if (length(bad))
      cli::cli_abort(c("{.val {bad}} {?is/are} not a data type.", "i" = "Available: {.val {Types}}."))
    Types <- type
  }
  CxNames <- names(OM@Complexes)
  if (!is.null(Complex)) {
    bad <- setdiff(Complex, CxNames)
    if (length(bad))
      cli::cli_abort(c("{.val {bad}} {?is/are} not a stock complex.", "i" = "Available: {.val {CxNames}}."))
  }

  Rows <- list()
  for (i in seq_along(OM@Data)) {
    cx <- CxNames[i]
    if (!is.null(Complex) && !cx %in% Complex) next
    for (ty in Types) {
      Els <- .SlotElements(slot(OM@Data[[i]], ty), cx)
      for (el in names(Els)) {
        D <- Els[[el]]
        if (EmptyObject(D) || is.null(D@Value)) next
        Areas <- if (.HasDataArea(D)) as.numeric(dimnames(D@Value)$Area) else NA
        for (a in Areas) for (fl in .CondDataNames(if (is.na(a)) D else .DataAreaSlice(D, a))) {
          if (!is.null(Fleets) && !fl %in% Fleets) next
          if (is.null(OM@Obs[[i]][[fl]])) next
          O <- .ElementObs(slot(OM@Obs[[i]][[fl]], ty), el)
          if (!is.na(a)) O <- .ObsAreaSlice(O, a)
          if (!.CondIsConditioned(O, ty)) next
          Joint <- .CondClass(ty) == 'comp' && .IsJointObs(O) && el != cx
          Rows[[length(Rows) + 1]] <- data.frame(i = i, Complex = cx, Type = ty, Fleet = fl,
                                                 Element = el, Joint = Joint, Area = a)
        }
      }
    }
  }
  if (!length(Rows)) return(NULL)
  Rows <- do.call(rbind, Rows)

  Key <- ifelse(Rows$Joint, paste(Rows$i, Rows$Type, Rows$Fleet, Rows$Area), seq_len(nrow(Rows)))
  Rows <- do.call(rbind, lapply(split(Rows, factor(Key, unique(Key))), \(g) {
    g$Element[1] <- paste(g$Element, collapse = '+')
    g[1, ]
  }))
  rownames(Rows) <- NULL
  Rows
}

.CondDataNames <- function(D) {
  if (length(dim(D@Value)) == 3) return(.ResolveFleetNames(D))
  colnames(D@Value) %||% D@Name
}

.CondIsConditioned <- function(O, type) {
  if (is.null(O) || EmptyObject(O)) return(FALSE)
  switch(.CondClass(type),
         catch = length(O@Bias) > 0 && !is.null(O@Error) && length(O@Years) > 0,
         index = !is.null(O@Stats),
         comp  = !is.null(O@ESS) && !is.null(O@Shift))
}

.CondElements <- function(s) strsplit(s$Element, '+', fixed = TRUE)[[1]]

.CondData <- function(OM, s, el = .CondElements(s)[1]) .SlotElements(slot(OM@Data[[s$i]], s$Type), s$Complex)[[el]]

.CondObs <- function(OM, s, el = .CondElements(s)[1]) .ElementObs(slot(OM@Obs[[s$i]][[s$Fleet]], s$Type), el)

.CondStocks <- function(OM, s, el) .ElementStocks(el, s$Complex, StockNames(OM), OM@Complexes[[s$i]])

# hist-like object holding the projection time series of one MP
.CondProjObject <- function(MSE, mp) {
  P <- Hist(MSE)
  for (sl in setdiff(methods::slotNames('timeseries'), 'Misc'))
    methods::slot(P, sl) <- .CondDropMP(methods::slot(MSE, sl), mp)
  P@OM@Fleet <- .MPFleetOM(MSE, mp)@Fleet
  P
}

.CondDropMP <- function(x, mp) {
  if (is.list(x)) return(lapply(x, .CondDropMP, mp = mp))
  if (!is.array(x) || !'MP' %in% names(dimnames(x))) return(x)
  .ArraySubsetMP(x, mp) |> DropDimension('MP', warn = FALSE)
}

# observed values of a catch, effort or index series in `Years`, by year
.CondObserved <- function(D, Fleet, Years) {
  Value <- D@Value
  Col   <- match(Fleet, .CondDataNames(D))
  Out   <- rep(NA_real_, length(Years))
  Row   <- match(round(as.numeric(Years), 6), round(as.numeric(rownames(Value)), 6))
  Out[!is.na(Row)] <- Value[Row[!is.na(Row)], Col]
  Out[!is.finite(Out) | Out <= 0] <- NA
  Out
}

.CondExpand <- function(Sims, Years) expand.grid(Sim = Sims, Year = Years, KEEP.OUT.ATTRS = FALSE)

# ---- catch, effort and index time series ----

# Observed, Predicted (OM value on the observation scale) and Residual (log ratio) by Sim, Year
.CondTSHist <- function(Hist, s) {
  O <- .CondObs(Hist@OM, s)
  D <- .CondData(Hist@OM, s)
  HistYears <- Years(Hist, 'H')
  Observed  <- .CondObserved(D, s$Fleet, HistYears)
  Error     <- .ArraySubsetYear(O@Error, HistYears)
  nSim      <- nSim(Hist)
  df <- .CondExpand(seq_len(nSim), HistYears)
  df$Observed  <- Observed[match(df$Year, HistYears)]
  df$Error     <- Error[cbind(pmin(df$Sim, nrow(Error)), match(df$Year, HistYears))]
  df$Predicted <- df$Observed / df$Error
  df$Residual  <- log(df$Error)
  df$Conditioned <- round(df$Year, 6) %in% round(as.numeric(O@Years), 6)
  df$MP     <- 'Historical'
  df$Period <- 'Historical'
  df[is.finite(df$Residual), setdiff(names(df), 'Error')]
}

# projection-period data of every MP against the true OM values
.CondTSProj <- function(MSE, s, ProjObjects) {
  OM        <- MSE@OM
  O         <- .CondObs(OM, s)
  ProjYears <- Years(MSE, 'P')
  PPD       <- .DropPaddedPPDYears(MSE@PPD)
  purrr::imap_dfr(ProjObjects, \(P, mp) {
    True <- .CondTrueTS(P, s, O, ProjYears)
    if (is.null(True)) return(NULL)
    Observed <- t(vapply(seq_len(nrow(True)), \(x) {
      D <- .SlotElements(slot(PPD[[mp]][[x]][[s$i]], s$Type), s$Complex)[[.CondElements(s)[1]]]
      if (is.null(D) || EmptyObject(D)) return(rep(NA_real_, length(ProjYears)))
      .CondObserved(D, s$Fleet, ProjYears)
    }, numeric(length(ProjYears))))
    df <- .CondExpand(seq_len(nrow(True)), ProjYears)
    Ind <- cbind(df$Sim, match(df$Year, ProjYears))
    df$Observed    <- matrix(Observed, nrow(True))[Ind]
    df$Predicted   <- True[Ind]
    df$Residual    <- log(df$Observed / df$Predicted)
    df$Conditioned <- FALSE
    df$MP     <- mp
    df$Period <- 'Projection'
    df[is.finite(df$Residual), ]
  })
}

# [Sim x Year] true OM values on the observation scale (Bias, or q * N^Beta * qInc)
.CondTrueTS <- function(P, s, O, Years) {
  nSim <- nSim(P)
  Sims <- seq_len(nSim)
  el   <- .CondElements(s)[1]
  stocks <- .CondStocks(P@OM, s, el)

  if (s$Type == 'Effort') {
    fl <- match(s$Fleet, FleetNames(P@OM))
    True <- .ArraySubsetYear(P@Effort, Years)[, , fl, drop = FALSE] |> abind::adrop(3) |>
      ExtendSims(nSim)
    return(True * .SimValues(O@Bias, nSim))
  }

  if (s$Type %in% c('Landings', 'Discards')) {
    fl <- match(s$Fleet, FleetNames(P@OM))
    Units <- .CatchUnitType(O@Units %||NA% 'Biomass')
    True <- if (Units == 'Biomass') {
      slot(P, s$Type)[, stocks, , fl, drop = FALSE] |> .ArraySubsetYear(Years) |>
        apply(c('Sim', 'Year'), sum)
    } else {
      purrr::map(slot(P, paste0(s$Type, 'AtAge'))[stocks], \(a)
        .ArraySubsetYear(a, Years)[, , , fl, , drop = FALSE] |> apply(c('Sim', 'Year'), sum)) |>
        Reduce(f = `+`)
    }
    return(ExtendSims(True, nSim) * .SimValues(O@Bias, nSim))
  }

  D      <- .CondData(P@OM, s)
  Col    <- match(s$Fleet, D@Name)
  timing <- if (length(D@Timing) >= Col) D@Timing[Col] else NA_real_
  if (is.null(O@Areas)) O@Areas <- seq_len(nArea(P))
  Nom <- .CalcNomIndex(P@Number[stocks], P, stocks, s$Fleet, O, Years, timing = timing,
                       Units = O@Units %||NA% 'Biomass', type = s$Type)
  Nom <- ExtendSims(Nom, nSim)
  True <- .NomIndexPower(Nom, .SimValues(O@Beta %||NA% 1, nSim)) * .SimValues(O@Efficiency, nSim)
  if (!is.null(O@qInc)) {
    Elapsed <- matrix(Years - max(Years(P@OM, 'Historical')), nSim, length(Years), byrow = TRUE)
    True <- True * .qIncMultiplier(.SimValues(O@qInc, nSim), Elapsed)
  }
  True
}

# all historical and projection rows of a catch, effort or index series
.CondTS <- function(Cond, s, ProjObjects = NULL) {
  df <- .CondTSHist(Cond$Hist, s)
  if (!is.null(Cond$MSE)) {
    ProjObjects <- ProjObjects %||% Cond$Proj %||% .CondProjObjects(Cond$MSE)
    df <- rbind(df, .CondTSProj(Cond$MSE, s, ProjObjects))
  }
  df
}

.CondProjObjects <- function(MSE) {
  MPs <- dimnames(MSE@Landings)$MP
  stats::setNames(lapply(MPs, \(mp) .CondProjObject(MSE, mp)), MPs)
}

# SD and AC of log residuals per sim (and MP), as in conditioning
.CondResidStats <- function(df, nSeasons = 1) {
  Groups <- split(df, interaction(df$Sim, df$MP, drop = TRUE))
  do.call(rbind, lapply(Groups, \(g) {
    g <- g[order(g$Year), ]
    St <- suppressWarnings(CalcResidualStats(matrix(g$Residual, 1), nSeasons = nSeasons))
    data.frame(Sim = g$Sim[1], MP = g$MP[1], SD = St$SD, AC = St$AC,
               Ratio = mean(g$Observed / g$Predicted), n = nrow(g))
  }))
}

.CondCV <- function(SD) sqrt(exp(SD^2) - 1)

# ---- table ----

.CondYearsLabel <- function(Years) {
  if (!length(Years)) return(NA_character_)
  sprintf('%g-%g (%d)', min(Years), max(Years), length(Years))
}

.CondTableTS <- function(Cond, s, RowFun) {
  Hist <- Cond$Hist
  O    <- .CondObs(Hist@OM, s)
  df   <- .CondTS(Cond, s)
  HistDF <- df[df$Period == 'Historical' & df$Conditioned, ]
  Realised <- list(Hist = .CondResidStats(HistDF, Seasons(Hist)))
  if (!is.null(Cond$MSE))
    Realised$Proj <- .CondResidStats(df[df$Period == 'Projection', ], Seasons(Hist))
  Rows <- RowFun(O, Realised, nSim(Hist))
  Rows$Years <- .CondYearsLabel(unique(HistDF$Year))
  Rows[, c('Years', 'Statistic', 'Value', 'Source', 'Hist', 'Proj')]
}

.CondSource <- function(O, slot) {
  if (.UserSupplied(O, slot)) return('user')
  if (slot == 'CV' && !is.null(O@Misc$CVSource)) return(O@Misc$CVSource)
  'conditioned'
}

.CondRealised <- function(Realised, period, fun) {
  x <- Realised[[period]]
  if (is.null(x) || !nrow(x)) return(NA_character_)
  .SummarizeParam(fun(x))
}

# realised scale: the value used (Bias or q) times mean(observed / predicted)
.CondRealisedScale <- function(Realised, period, Scale, nSim) {
  x <- Realised[[period]]
  if (is.null(x) || !nrow(x)) return(NA_character_)
  .SummarizeParam(x$Ratio * .SimValues(Scale, nSim)[x$Sim])
}

.CondRealisedRows <- function(Realised, period, Scale, nSim, Beta = FALSE) {
  c(.CondRealisedScale(Realised, period, Scale, nSim),
    if (Beta) NA_character_,
    .CondRealised(Realised, period, \(x) .CondCV(x$SD)),
    .CondRealised(Realised, period, \(x) x$AC))
}

.CondCatchRows <- function(O, Realised, nSim) {
  data.frame(
    Statistic = c('Bias', 'CV', 'AC'),
    Value  = c(.SummarizeParam(O@Bias), .SummarizeParam(O@CV), '0'),
    Source = c(.CondSource(O, 'Bias'), .CondSource(O, 'CV'), 'fixed'),
    Hist   = .CondRealisedRows(Realised, 'Hist', O@Bias, nSim),
    Proj   = .CondRealisedRows(Realised, 'Proj', O@Bias, nSim),
    stringsAsFactors = FALSE
  )
}

.CondBetaSource <- function(O) {
  if (.UserSupplied(O, 'Beta')) return('user')
  Status <- O@Misc$BetaFit$Status
  if (any(Status == 'estimated')) return('estimated')
  'fixed'
}

.CondIndexRows <- function(O, Realised, nSim) {
  data.frame(
    Statistic = c('q', 'Beta', 'CV', 'AC'),
    Value  = c(.SummarizeParam(O@Efficiency), .SummarizeParam(O@Beta %||NA% 1),
               .SummarizeParam(O@CV), .SummarizeParam(O@AC)),
    Source = c('conditioned', .CondBetaSource(O), .CondSource(O, 'CV'), .CondSource(O, 'AC')),
    Hist   = .CondRealisedRows(Realised, 'Hist', O@Efficiency, nSim, Beta = TRUE),
    Proj   = .CondRealisedRows(Realised, 'Proj', O@Efficiency, nSim, Beta = TRUE),
    stringsAsFactors = FALSE
  )
}

# ---- compositions ----

# McAllister-Ianelli effective sample size of each year, capped at the sample size
.CondNHat <- function(ObsProp, PredProp, Totals) {
  Num <- rowSums(PredProp * (1 - PredProp), na.rm = TRUE)
  Den <- rowSums((ObsProp - PredProp)^2, na.rm = TRUE)
  NHat <- Num / Den
  NHat[!is.finite(Num) | Num <= 0 | !(Totals > 0)] <- NA
  pmin(NHat, Totals)
}

# observed counts [Year x Bin] of one fleet in a composition data element
.CondCompCounts <- function(D, Fleet, Years) {
  Col  <- match(Fleet, .CondDataNames(D))
  nBin <- length(.CompClasses(D, Fleet) %||% dimnames(D@Value)[[3]])
  Row  <- match(round(as.numeric(Years), 6), round(as.numeric(dimnames(D@Value)[[1]]), 6))
  Out  <- matrix(NA_real_, length(Years), nBin,
                 dimnames = list(Year = Years, Bin = dimnames(D@Value)[[3]][seq_len(nBin)]))
  Out[!is.na(Row), ] <- D@Value[Row[!is.na(Row)], Col, seq_len(nBin)]
  Out
}

.CondCompBins <- function(Counts, els) {
  if (length(els) == 1) return(unlist(lapply(Counts, colnames), use.names = FALSE))
  unlist(purrr::imap(Counts, \(x, el) paste(el, colnames(x))), use.names = FALSE)
}

# element (stock) and data class of each bin
.CondCompBinInfo <- function(OM, s, Counts) {
  purrr::imap_dfr(Counts, \(x, el) {
    Classes <- .CompClasses(.CondData(OM, s, el), s$Fleet) %||% colnames(x)
    data.frame(Element = el, Class = format(Classes[seq_len(ncol(x))], trim = TRUE))
  })
}

# proportions of each row; years with no fish are NA
.CondCompProp <- function(Counts) {
  Totals <- rowSums(Counts, na.rm = TRUE)
  Counts[Totals > 0, ][is.na(Counts[Totals > 0, ])] <- 0
  Prop <- Counts / Totals
  Prop[!(Totals > 0), ] <- NA
  list(Prop = Prop, Totals = Totals)
}

# predicted proportions [Sim x Year x Bin] in `Years`; each element's tails lumped into
# the first and last bins reported in `Counts` (all sims share the reported range)
.CondCompPred <- function(object, s, Years, Counts, Sims = seq_len(nSim(object))) {
  els  <- .CondElements(s)
  Pred <- lapply(els, \(el) {
    nBin <- ncol(Counts[[el]])
    Tr <- .TrueComp(object, s$Type, .CondStocks(object@OM, s, el), s$Fleet, Years, Sims,
                    Classes = .CompClasses(.CondData(object@OM, s, el), s$Fleet))
    if (is.null(Tr)) return(NULL)
    Tr <- .LumpCompTails(Tr[, seq_len(nBin), , drop = FALSE], .CondTailRange(Counts[[el]]))
    aperm(Tr, c(1, 3, 2))
  })
  if (any(purrr::map_lgl(Pred, is.null))) return(NULL)
  Pred <- abind::abind(Pred, along = 3)
  Pred / as.vector(apply(Pred, c(1, 2), sum))
}

# expected proportions of the sampling distribution: prediction tilted by Shift [Sim x Year x Bin]
.CondCompExpected <- function(Pred, Shift) {
  Shift <- Shift[pmin(seq_len(dim(Pred)[1]), dim(Shift)[1]), , , drop = FALSE]
  Exp <- Pred * exp(Shift)
  Exp / as.vector(apply(Exp, c(1, 2), sum))
}

.CondCompShift <- function(OM, s, Years) {
  Sh <- lapply(.CondElements(s), \(el) {
    D    <- .CondData(OM, s, el)
    nBin <- length(.CompClasses(D, s$Fleet) %||% dimnames(D@Value)[[3]])
    .ArraySubsetYear(.CondObs(OM, s, el)@Shift, Years)[, , seq_len(nBin), drop = FALSE]
  })
  abind::abind(Sh, along = 3)
}

.CondCompNHatSims <- function(Obs, Exp, Totals) {
  NHat <- vapply(seq_len(dim(Exp)[1]), \(x) .CondNHat(Obs, matrix(Exp[x, , ], dim(Exp)[2]), Totals),
                 numeric(nrow(Obs)))
  matrix(NHat, dim(Exp)[1], nrow(Obs), byrow = TRUE)
}

# observed, predicted and expected proportions and effective sample sizes of the conditioned years
.CondCompHist <- function(Hist, s) {
  OM        <- Hist@OM
  HistYears <- Years(Hist, 'H')
  els       <- .CondElements(s)
  Counts <- lapply(els, \(el) .CondCompCounts(.CondData(OM, s, el), s$Fleet, HistYears)) |>
    stats::setNames(els)
  Op    <- .CondCompProp(do.call(cbind, unname(Counts)))
  Valid <- which(Op$Totals > 0)
  Years <- HistYears[Valid]
  Bins  <- .CondCompBins(Counts, els)
  Counts <- lapply(Counts, \(x) x[Valid, , drop = FALSE])
  Obs   <- Op$Prop[Valid, , drop = FALSE]
  dimnames(Obs) <- list(Year = Years, Bin = Bins)
  Pred  <- .CondCompPred(Hist, s, Years, Counts)
  Exp   <- .CondCompExpected(Pred, .CondCompShift(OM, s, Years))
  NHat  <- .CondCompNHatSims(Obs, Exp, Op$Totals[Valid])
  dimnames(NHat) <- list(Sim = seq_len(nrow(NHat)), Year = Years)
  ShiftAR <- .CondShiftAR(OM, s)
  list(Years = Years, Bins = Bins, BinInfo = .CondCompBinInfo(OM, s, Counts),
       Obs = Obs, Pred = Pred, Exp = Exp, NHat = NHat,
       SampleSize = Op$Totals[Valid], O = .CondObs(OM, s, els[1]),
       ShiftAR = ShiftAR)
}

# AR(1) terms of a time-varying Shift with the bins of all elements of the sample; NULL for a constant Shift
.CondShiftAR <- function(OM, s) {
  AR <- lapply(.CondElements(s), \(el) .CondObs(OM, s, el)@Misc$ShiftAR)
  if (any(vapply(AR, is.null, logical(1)))) return(NULL)
  Out <- AR[[1]]
  for (nm in c('Constant', 'Loading', 'Center', 'Weight'))
    Out[[nm]] <- do.call(cbind, lapply(AR, `[[`, nm))
  Out
}

# score of each year's log deviation from the constant-Shift expectation on the Shift loading
.CondShiftScore <- function(Obs, Pred, Totals, ShiftAR, x) {
  x   <- min(x, nrow(ShiftAR$Loading))
  Exp <- t(.CompExpected(t(Pred), ShiftAR$Constant[x, ]))
  Bins <- ShiftAR$Loading[x, ] != 0
  Dev <- .CompShiftDev(Obs, Exp, Totals, Bins)
  Dev[!is.finite(Dev)] <- 0
  w <- ShiftAR$Weight[x, Bins]
  as.numeric(sweep(Dev, 2, ShiftAR$Center[x, Bins]) %*% (ShiftAR$Loading[x, Bins] * w^2))
}

.CondLagAC <- function(x, nSeasons = 1)
  suppressWarnings(CalcResidualStats(matrix(x, 1), nSeasons)$AC)

# 95th percentile of the lag-1 AC of the first principal component score of compositions sampled
# with no time variation: around the constant-Shift expectation with each year's N-hat
.CondShiftNoiseAC <- function(H, Sims, nRep = 100) {
  .SimDraws(\(i, n) {
    x  <- Sims[i]
    Ok <- which(stats::complete.cases(matrix(H$Pred[x, , ], length(H$Years))))
    if (length(Ok) < 10) return(rep(NA_real_, n))
    Pred <- matrix(H$Pred[x, Ok, ], length(Ok))
    Exp  <- t(.CompExpected(t(Pred), H$ShiftAR$Constant[min(x, nrow(H$ShiftAR$Constant)), ]))
    N    <- pmax(round(.CondNHat(H$Obs[Ok, , drop = FALSE], Exp, H$SampleSize[Ok])), 2)
    N[!is.finite(N)] <- 2
    vapply(seq_len(n), \(r) {
      Sim <- t(vapply(seq_along(Ok), \(t) as.numeric(stats::rmultinom(1, N[t], Exp[t, ])) / N[t],
                      numeric(ncol(Exp))))
      PC <- .CompShiftPC(Sim, Exp, N)
      if (is.null(PC)) NA_real_ else .CondLagAC(PC$Scores)
    }, numeric(1))
  }, length(Sims), nRep, Key = 'CondShiftNoise', Sims = Sims) |>
    apply(1, stats::quantile, probs = 0.95, na.rm = TRUE)
}

# realised effective sample size of the projected compositions of every MP
.CondCompProj <- function(MSE, s, ProjObjects) {
  OM        <- MSE@OM
  ProjYears <- Years(MSE, 'P')
  els       <- .CondElements(s)
  PPD       <- .DropPaddedPPDYears(MSE@PPD)
  nSim      <- nSim(MSE)
  Shift     <- .CondCompShift(OM, s, ProjYears)
  ShiftAR   <- .CondShiftAR(OM, s)

  Res <- purrr::imap(ProjObjects, \(P, mp) {
    Rows <- list()
    SumObs <- SumPred <- SumExp <- 0
    for (x in seq_len(nSim)) {
      Counts <- lapply(els, \(el) {
        D <- .SlotElements(slot(PPD[[mp]][[x]][[s$i]], s$Type), s$Complex)[[el]]
        .CondCompCounts(D, s$Fleet, ProjYears)
      }) |> stats::setNames(els)
      Op    <- .CondCompProp(do.call(cbind, unname(Counts)))
      Valid <- which(Op$Totals > 0)
      if (!length(Valid)) next
      Counts <- lapply(Counts, \(c) c[Valid, , drop = FALSE])
      Pred <- .CondCompPred(P, s, ProjYears[Valid], Counts, Sims = x)
      if (is.null(Pred)) next
      Exp  <- .CondCompExpected(Pred, Shift[min(x, dim(Shift)[1]), Valid, , drop = FALSE])
      Obs  <- Op$Prop[Valid, , drop = FALSE]
      Rows[[length(Rows) + 1]] <- data.frame(
        Sim = x, Year = ProjYears[Valid], MP = mp,
        NHat = .CondNHat(Obs, matrix(Exp[1, , ], length(Valid)), Op$Totals[Valid]),
        SampleSize = Op$Totals[Valid],
        Score = if (is.null(ShiftAR)) NA_real_ else
          .CondShiftScore(Obs, matrix(Pred[1, , ], length(Valid)), Op$Totals[Valid], ShiftAR, x))
      SumObs  <- SumObs + colSums(Obs)
      SumPred <- SumPred + colSums(matrix(Pred[1, , ], length(Valid)))
      SumExp  <- SumExp + colSums(matrix(Exp[1, , ], length(Valid)))
    }
    if (!length(Rows)) return(NULL)
    n <- sum(vapply(Rows, nrow, integer(1)))
    list(NHat = do.call(rbind, Rows),
         Mean = data.frame(MP = mp, Bin = seq_along(SumObs), Observed = SumObs / n,
                           Predicted = SumPred / n, Expected = SumExp / n))
  }) |> purrr::compact()
  if (!length(Res)) return(NULL)
  list(NHat = do.call(rbind, lapply(Res, `[[`, 'NHat')),
       Mean = do.call(rbind, lapply(Res, `[[`, 'Mean')))
}

# first and last reported bins of each year (all bins in years without data)
.CondTailRange <- function(Counts) {
  Range <- .CompTailRange(Counts)
  Range[is.na(Range[, 1]), ] <- rep(c(1, ncol(Counts)), each = sum(is.na(Range[, 1])))
  Range
}

.CondTableComp <- function(Cond, s) {
  Hist <- Cond$Hist
  H    <- .CondCompHist(Hist, s)
  O    <- H$O
  nSim <- nSim(Hist)
  ProjYears <- Years(Hist, 'P')
  ProjSS  <- rowMeans(.ArraySubsetYear(O@SampleSize, ProjYears), na.rm = TRUE)
  ProjESS <- rowMeans(.ArraySubsetYear(O@ESS, ProjYears), na.rm = TRUE)

  AR <- H$ShiftAR
  HistRows <- c(.SummarizeParam(mean(H$SampleSize)), .SummarizeParam(rowMeans(H$NHat, na.rm = TRUE)))
  ProjRows <- c(NA_character_, NA_character_)
  HistAC <- ProjAC <- NA_character_
  if (!is.null(AR)) {
    HistYears <- as.character(Years(Hist, 'H'))
    HistAC <- .SummarizeParam(apply(AR$Scores[, HistYears, drop = FALSE], 1, .CondLagAC,
                                    nSeasons = Seasons(Hist)))
  }
  if (!is.null(Cond$MSE)) {
    Pr <- .CondCompProj(Cond$MSE, s, Cond$Proj %||% .CondProjObjects(Cond$MSE))
    if (!is.null(Pr)) {
      ByRun <- split(Pr$NHat, interaction(Pr$NHat$Sim, Pr$NHat$MP, drop = TRUE))
      ProjRows <- c(.SummarizeParam(vapply(ByRun, \(g) mean(g$SampleSize), numeric(1))),
                    .SummarizeParam(vapply(ByRun, \(g) mean(g$NHat, na.rm = TRUE), numeric(1))))
      if (!is.null(AR))
        ProjAC <- .SummarizeParam(vapply(ByRun, \(g) .CondLagAC(g$Score[order(g$Year)]),
                                         numeric(1)))
    }
  }
  Out <- data.frame(
    Years = .CondYearsLabel(H$Years),
    Statistic = c('SampleSize', 'ESS'),
    Value  = c(.SummarizeParam(ProjSS), .SummarizeParam(ProjESS)),
    Source = c(if (.UserSupplied(O, 'SampleSize')) 'user' else 'last observed', .CondSource(O, 'ESS')),
    Hist = HistRows, Proj = ProjRows,
    stringsAsFactors = FALSE
  )
  if (is.null(AR)) return(Out)
  Noise <- .CondShiftNoiseAC(H, which(!is.na(AR$AC))[seq_len(min(sum(!is.na(AR$AC)), 10))])
  rbind(Out, data.frame(
    Years = .CondYearsLabel(H$Years),
    Statistic = c('Shift AC', 'Shift AC noise 95%'),
    Value  = c(.SummarizeParam(AR$AC[!is.na(AR$AC)]), .SummarizeParam(Noise)),
    Source = c(if (.UserSupplied(O, 'Shift')) 'user' else 'conditioned', 'bootstrap'),
    Hist = c(HistAC, NA_character_), Proj = c(ProjAC, NA_character_),
    stringsAsFactors = FALSE
  ))
}

# fleet of a series, with its area for data held by area
.CondFleetLabel <- function(s) {
  Area <- s$Area %||% rep(NA, nrow(s))
  ifelse(is.na(Area), s$Fleet, paste0(s$Fleet, ' (Area ', Area, ')'))
}
