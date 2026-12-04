#' Plot How Observation Error Was Conditioned on Real Data
#'
#' Shows, for each real data series in `OM@Data`, how the observation error
#' statistics reported by [ConditioningTable()] were calculated: the observed
#' data against the operating model prediction, the residuals, and the
#' statistics estimated from them. With an [mse-class] object, the data
#' generated in the projection period are added, to show whether they keep the
#' scale and error properties of the historical data.
#'
#' @param object A [hist-class] or [mse-class] object.
#' @param type Character vector of data types to plot (see
#'   [ConditioningTable()]). Default `NULL` (all).
#' @param Fleets Character vector. Restrict to these fleet or survey names.
#'   Default `NULL` (all).
#' @param Complex Character vector. Restrict to these stock complexes. Default
#'   `NULL` (all).
#' @param Sim Integer. Simulation to plot. Default `1`.
#' @param MP Character. Management procedure whose projection is plotted
#'   ([mse-class] objects only). Default `NULL` (the first).
#'
#' @details
#' **Catch, effort and indices.** Four panels show the historical period:
#' - *Observed and predicted*: the observed data (filled points in the
#'   conditioned years) and the operating model prediction on the observation
#'   scale (`Bias` times the operating model catch or effort; `q` times the
#'   index-selected biomass or numbers to the power `Beta`).
#' - *Log residuals*: \eqn{\log(\text{observed}/\text{predicted})} in the
#'   conditioned years, with \eqn{\pm} one standard deviation and the `CV` and
#'   `AC` calculated from them.
#' - *Residual distribution*: histogram of the log residuals with the normal
#'   density of the same mean and standard deviation.
#' - *Lag-1 residuals*: each residual against the previous one; the slope of
#'   the line is the lag-1 autocorrelation `AC`.
#'
#' With an [mse-class] object, two more panels show the historical and
#' projected data of `MP` for simulation `Sim` with the true operating model
#' values on the observation scale, and the log residuals of both periods with
#' the `CV` and `AC` of each (the projection values are the median across
#' simulations).
#'
#' **Compositions.** Four panels show the historical period:
#' - *Mean composition*: observed, predicted and expected (predicted
#'   multiplied by `exp(Shift)`) proportions averaged over the conditioned
#'   years.
#' - *Effective sample size*: \eqn{\hat{N}_t} of each year (see
#'   [ConditioningTable()]), the number of fish sampled, and the `ESS` used in
#'   projection years.
#' - *Log residuals*: \eqn{\log(p_{t,b}/\hat{p}_{t,b})} of observed to
#'   predicted proportions by year and bin.
#' - *Shift used in projections*: the `Shift` applied to the predicted
#'   composition of projection years.
#'
#' With an [mse-class] object, the effective sample size panel adds the
#' \eqn{\hat{N}_t} of the projected compositions, calculated in the same way,
#' and a further panel compares the mean projected composition with the
#' predicted and expected compositions.
#'
#' @return A `patchwork` object for a single data series, otherwise a named
#'   list of them. `NULL` invisibly if no data series were conditioned.
#'
#' @seealso [ConditioningTable()], [ConditioningReport()], [PlotIndexFit()]
#' @examples
#' \dontrun{
#' OM   <- Import("path/to/assessment")
#' Hist <- Simulate(OM)
#' PlotConditioning(Hist, type = "Survey")
#'
#' MSE <- Project(Hist, MPs = "refFCurr")
#' PlotConditioning(MSE, type = "Landings")
#' }
#' @export
PlotConditioning <- function(object, type = NULL, Fleets = NULL, Complex = NULL, Sim = 1, MP = NULL) {
  .CheckClass(object, c('hist', 'mse'), 'object')
  object <- UpdateObject(object)
  Cond   <- .CondObjects(object)
  Series <- .CondSeries(Cond$Hist@OM, type, Fleets, Complex)
  if (is.null(Series)) {
    cli::cli_alert_info("No observation error was conditioned on real data.")
    return(invisible(NULL))
  }
  if (Sim < 1 || Sim > nSim(Cond$Hist))
    cli::cli_abort("{.arg Sim} must be between 1 and {nSim(Cond$Hist)}.")

  ProjObjects <- NULL
  if (!is.null(Cond$MSE)) {
    MPs <- dimnames(Cond$MSE@Landings)$MP
    MP  <- MP %||% MPs[1]
    if (!MP %in% MPs)
      cli::cli_abort(c("{.val {MP}} is not a management procedure in {.arg object}.", "i" = "Available: {.val {MPs}}."))
    ProjObjects <- list(.CondProjObject(Cond$MSE, MP)) |> stats::setNames(MP)
  }

  Plots <- lapply(seq_len(nrow(Series)), \(r) {
    s <- Series[r, ]
    if (.CondClass(s$Type) == 'comp')
      .PlotCondComp(Cond, s, Sim, ProjObjects)
    else
      .PlotCondTS(Cond, s, Sim, ProjObjects)
  })
  names(Plots) <- .CondSeriesTitle(Series)
  if (length(Plots) == 1) return(Plots[[1]])
  Plots
}

.CondSeriesTitle <- function(Series) {
  Lab <- paste(Series$Type, '-', Series$Fleet)
  Multi <- length(unique(Series$Complex)) > 1
  Elem  <- Series$Element != Series$Complex
  Lab[Elem]  <- paste0(Lab[Elem], ' (', Series$Element[Elem], ')')
  if (Multi) Lab <- paste0(Series$Complex, ': ', Lab)
  Lab
}

.CondTheme <- function() {
  ggplot2::theme_bw() +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 11),
                   plot.subtitle = ggplot2::element_text(size = 9, colour = 'grey30'),
                   legend.position = 'bottom')
}

.CondStatLabel <- function(SD, AC) {
  sprintf('CV = %s, AC = %s', format(signif(.CondCV(SD), 3)), format(signif(AC, 3)))
}

.CondScaleLabel <- function(O, type, Sim) {
  if (.CondClass(type) == 'catch')
    return(sprintf('Predicted = Bias x operating model %s; Bias = %s', tolower(type),
                   format(signif(.SimValues(O@Bias, Sim)[Sim], 3))))
  sprintf('Predicted = q x N^Beta; q = %s, Beta = %s',
          format(signif(.SimValues(O@Efficiency, Sim)[Sim], 3)),
          format(signif(.SimValues(O@Beta %||NA% 1, Sim)[Sim], 3)))
}

# ---- catch, effort and index ----

.PlotCondTS <- function(Cond, s, Sim, ProjObjects) {
  Hist <- Cond$Hist
  O    <- .CondObs(Hist@OM, s)
  df   <- .CondTSHist(Hist, s)
  HistSim <- df[df$Sim == min(Sim, max(df$Sim)), ]
  CondSim <- HistSim[HistSim$Conditioned, ]
  CondSim <- CondSim[order(CondSim$Year), ]
  St <- .CondResidStats(CondSim, Seasons(Hist))

  pA <- ggplot2::ggplot(HistSim, ggplot2::aes(x = .data$Year)) +
    ggplot2::geom_line(ggplot2::aes(y = .data$Predicted, colour = 'Predicted'), na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(y = .data$Observed, colour = 'Observed',
                                     shape = .data$Conditioned), na.rm = TRUE) +
    ggplot2::scale_colour_manual(NULL, values = c(Observed = 'black', Predicted = 'steelblue')) +
    ggplot2::scale_shape_manual('Conditioned', values = c(`TRUE` = 16, `FALSE` = 1)) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(y = s$Type, title = 'Observed and predicted',
                  subtitle = .CondScaleLabel(O, s$Type, Sim)) +
    .CondTheme()

  SD <- St$SD
  pB <- ggplot2::ggplot(CondSim, ggplot2::aes(x = .data$Year, y = .data$Residual)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$Residual > 0), show.legend = FALSE, na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0) +
    ggplot2::geom_hline(yintercept = c(-1, 1) * SD, linetype = 2, colour = 'grey40') +
    ggplot2::scale_fill_manual(values = c(`TRUE` = 'steelblue', `FALSE` = 'firebrick')) +
    ggplot2::labs(y = 'log(observed / predicted)', title = 'Log residuals',
                  subtitle = .CondStatLabel(St$SD, St$AC)) +
    .CondTheme()

  Range <- max(abs(CondSim$Residual), 3 * SD, na.rm = TRUE)
  pC <- ggplot2::ggplot(CondSim, ggplot2::aes(x = .data$Residual)) +
    ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)),
                            bins = max(5, min(20, nrow(CondSim) %/% 2)),
                            fill = 'grey70', colour = 'white') +
    ggplot2::stat_function(fun = stats::dnorm, colour = 'steelblue',
                           args = list(mean = mean(CondSim$Residual), sd = max(SD, 1e-8))) +
    ggplot2::coord_cartesian(xlim = c(-Range, Range)) +
    ggplot2::labs(x = 'log(observed / predicted)', y = 'Density', title = 'Residual distribution',
                  subtitle = sprintf('Mean = %s, SD = %s', format(signif(mean(CondSim$Residual), 3)),
                                     format(signif(SD, 3)))) +
    .CondTheme()

  Lag <- data.frame(Previous = utils::head(CondSim$Residual, -1), Current = utils::tail(CondSim$Residual, -1))
  pD <- ggplot2::ggplot(Lag, ggplot2::aes(x = .data$Previous, y = .data$Current)) +
    ggplot2::geom_hline(yintercept = 0, colour = 'grey70') +
    ggplot2::geom_vline(xintercept = 0, colour = 'grey70') +
    ggplot2::geom_point(na.rm = TRUE) +
    ggplot2::geom_abline(slope = St$AC %||NA% 0, intercept = 0, colour = 'steelblue') +
    ggplot2::labs(x = 'Previous residual', y = 'Residual', title = 'Lag-1 residuals',
                  subtitle = sprintf('AC = %s', format(signif(St$AC, 3)))) +
    .CondTheme()

  Panels <- list(pA, pB, pC, pD)
  if (!is.null(ProjObjects))
    Panels <- c(Panels, .PlotCondTSProj(Cond, s, Sim, ProjObjects, df, St))
  patchwork::wrap_plots(Panels, ncol = 2) +
    patchwork::plot_annotation(title = .CondSeriesTitle(s))
}

.PlotCondTSProj <- function(Cond, s, Sim, ProjObjects, HistDF, HistStats) {
  Proj <- .CondTSProj(Cond$MSE, s, ProjObjects)
  if (is.null(Proj) || !nrow(Proj)) return(list())
  mp <- names(ProjObjects)
  ProjStats <- .CondResidStats(Proj, Seasons(Cond$Hist))
  LastHist  <- max(Years(Cond$Hist, 'H'))

  Both <- rbind(HistDF[HistDF$Sim == min(Sim, max(HistDF$Sim)), ], Proj[Proj$Sim == Sim, ])
  Both$Period <- factor(Both$Period, c('Historical', 'Projection'))
  pE <- ggplot2::ggplot(Both, ggplot2::aes(x = .data$Year)) +
    ggplot2::geom_vline(xintercept = LastHist + 0.5, linetype = 3) +
    ggplot2::geom_line(ggplot2::aes(y = .data$Predicted), colour = 'steelblue', na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(y = .data$Observed, colour = .data$Period), na.rm = TRUE) +
    ggplot2::scale_colour_manual(NULL, values = c(Historical = 'black', Projection = 'darkorange')) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(y = s$Type, title = sprintf('Historical and projected data (%s, Sim %d)', mp, Sim),
                  subtitle = 'Line: true operating model value on the observation scale') +
    .CondTheme()

  Res <- Both[Both$Period == 'Projection' | Both$Conditioned, ]
  Lab <- sprintf('Historical: %s; projection: %s', .CondStatLabel(HistStats$SD, HistStats$AC),
                 .CondStatLabel(stats::median(ProjStats$SD, na.rm = TRUE),
                                stats::median(ProjStats$AC, na.rm = TRUE)))
  pF <- ggplot2::ggplot(Res, ggplot2::aes(x = .data$Year, y = .data$Residual)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$Period), na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0) +
    ggplot2::geom_vline(xintercept = LastHist + 0.5, linetype = 3) +
    ggplot2::scale_fill_manual(NULL, values = c(Historical = 'grey40', Projection = 'darkorange')) +
    ggplot2::labs(y = 'log(observed / predicted)', title = 'Log residuals by period', subtitle = Lab) +
    .CondTheme()
  list(pE, pF)
}

# ---- compositions ----

.CondBinScale <- function(Bins, n = 6) {
  Breaks <- Bins[unique(round(seq(1, length(Bins), length.out = min(n, length(Bins)))))]
  list(ggplot2::scale_x_discrete(breaks = Breaks),
       ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1)))
}

.CondBinLabel <- function(type) if (.CompIsAge(type)) 'Age' else 'Size class'

.CondMeanCompDF <- function(Bins, ...) {
  Series <- list(...)
  data.frame(Bin = factor(rep(Bins, length(Series)), Bins),
             Value = unlist(Series, use.names = FALSE),
             Series = factor(rep(names(Series), each = length(Bins)), names(Series)))
}

.CondMeanCompPlot <- function(df, BinLab, Bins, title, subtitle, Colours) {
  ggplot2::ggplot(df, ggplot2::aes(x = .data$Bin, y = .data$Value, colour = .data$Series,
                                   group = .data$Series)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::geom_point(size = 1, na.rm = TRUE) +
    ggplot2::scale_colour_manual(NULL, values = Colours) +
    .CondBinScale(Bins) +
    ggplot2::labs(x = BinLab, y = 'Proportion', title = title, subtitle = subtitle) +
    .CondTheme()
}

.PlotCondComp <- function(Cond, s, Sim, ProjObjects) {
  Hist <- Cond$Hist
  H    <- .CondCompHist(Hist, s)
  x    <- min(Sim, dim(H$Pred)[1])
  Bins <- H$Bins
  BinLab <- .CondBinLabel(s$Type)
  LastHist <- max(Years(Hist, 'H'))
  Colours <- c(Observed = 'black', Predicted = 'steelblue', Expected = 'purple')

  PredX <- matrix(H$Pred[x, , ], length(H$Years))
  ExpX  <- matrix(H$Exp[x, , ], length(H$Years))
  # years with zero operating model catch have no prediction
  Ok <- stats::complete.cases(PredX)
  pA <- .CondMeanCompDF(Bins, Observed = colMeans(H$Obs[Ok, , drop = FALSE]),
                        Predicted = colMeans(PredX[Ok, , drop = FALSE]),
                        Expected = colMeans(ExpX[Ok, , drop = FALSE])) |>
    .CondMeanCompPlot(BinLab, Bins, 'Mean composition',
                      sprintf('Conditioned years %s; expected = predicted x exp(Shift)', .CondYearsLabel(H$Years[Ok])),
                      Colours)

  ESSAll <- H$O@ESS[min(x, nrow(H$O@ESS)), ]
  ESS <- data.frame(Year = as.numeric(names(ESSAll)), ESS = as.numeric(ESSAll))
  NH  <- data.frame(Year = H$Years, NHat = H$NHat[x, ], SampleSize = H$SampleSize)
  ProjESS <- mean(ESS$ESS[ESS$Year > LastHist])
  pB <- ggplot2::ggplot(mapping = ggplot2::aes(x = .data$Year)) +
    ggplot2::geom_line(data = NH, ggplot2::aes(y = .data$SampleSize, linetype = 'Sample size'), colour = 'grey40',
                       na.rm = TRUE) +
    ggplot2::geom_point(data = NH, ggplot2::aes(y = .data$NHat, colour = 'Historical'), na.rm = TRUE) +
    ggplot2::scale_linetype_manual(NULL, values = c(`Sample size` = 2, `Projection ESS` = 1)) +
    ggplot2::scale_colour_manual(NULL, values = c(Historical = 'black', Projection = 'darkorange')) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(y = 'Effective sample size', title = 'Effective sample size',
                  subtitle = sprintf('Mean N-hat = %s; projection ESS = %s',
                                     format(signif(mean(H$NHat[x, ], na.rm = TRUE), 3)),
                                     format(signif(ProjESS, 3)))) +
    .CondTheme()

  Resid <- log(pmax(H$Obs, 1e-8) / pmax(PredX, 1e-8))
  Resid[H$Obs == 0] <- NA
  Re <- data.frame(Year = rep(H$Years, length(Bins)), Bin = factor(rep(Bins, each = length(H$Years)), Bins),
                   Residual = as.numeric(Resid))
  Lim <- max(stats::quantile(abs(Re$Residual), 0.95, na.rm = TRUE), 0.1)
  pC <- ggplot2::ggplot(Re, ggplot2::aes(x = .data$Bin, y = .data$Year,
                                         fill = pmax(pmin(.data$Residual, Lim), -Lim))) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient2('Residual', low = 'firebrick', mid = 'white', high = 'steelblue',
                                  limits = c(-Lim, Lim), na.value = 'grey85') +
    .CondBinScale(Bins) +
    ggplot2::labs(x = BinLab, title = 'Log residuals', subtitle = 'log(observed / predicted proportion); grey: none observed') +
    .CondTheme() + ggplot2::theme(legend.position = 'right')

  PS <- data.frame(Bin = factor(Bins, Bins), Shift = H$ProjShift[min(x, nrow(H$ProjShift)), ])
  pD <- ggplot2::ggplot(PS, ggplot2::aes(x = .data$Bin, y = .data$Shift)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$Shift > 0), show.legend = FALSE) +
    ggplot2::geom_hline(yintercept = 0) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = 'steelblue', `FALSE` = 'firebrick')) +
    .CondBinScale(Bins) +
    ggplot2::labs(x = BinLab, y = 'Shift', title = 'Shift used in projections',
                  subtitle = 'Expected composition = predicted x exp(Shift)') +
    .CondTheme()

  Panels <- list(pA, pB, pC, pD)
  if (!is.null(ProjObjects)) {
    Pr <- .CondCompProj(Cond$MSE, s, ProjObjects)
    if (!is.null(Pr)) {
      mp <- names(ProjObjects)
      PN <- Pr$NHat[Pr$NHat$Sim == Sim, ]
      Panels[[2]] <- pB +
        ggplot2::geom_line(data = ESS[ESS$Year > LastHist, ], ggplot2::aes(y = .data$ESS, linetype = 'Projection ESS'),
                           colour = 'darkorange', na.rm = TRUE) +
        ggplot2::geom_line(data = PN, ggplot2::aes(y = .data$SampleSize, linetype = 'Sample size'), colour = 'grey40',
                           na.rm = TRUE) +
        ggplot2::geom_point(data = PN, ggplot2::aes(y = .data$NHat, colour = 'Projection'), na.rm = TRUE) +
        ggplot2::geom_vline(xintercept = LastHist + 0.5, linetype = 3) +
        ggplot2::labs(subtitle = sprintf('Mean N-hat: historical %s, projection %s; projection ESS = %s',
                                         format(signif(mean(H$NHat[x, ], na.rm = TRUE), 3)),
                                         format(signif(mean(Pr$NHat$NHat, na.rm = TRUE), 3)),
                                         format(signif(ProjESS, 3))))
      PM <- Pr$Mean
      pE <- .CondMeanCompDF(Bins[PM$Bin], Observed = PM$Observed, Predicted = PM$Predicted,
                            Expected = PM$Expected) |>
        .CondMeanCompPlot(BinLab, Bins[PM$Bin], sprintf('Mean projected composition (%s)', mp),
                          'Mean over simulations and projection years',
                          c(Observed = 'darkorange', Predicted = 'steelblue', Expected = 'purple'))
      Panels <- c(Panels, list(pE))
    }
  }
  patchwork::wrap_plots(Panels, ncol = 2) +
    patchwork::plot_annotation(title = .CondSeriesTitle(s))
}
