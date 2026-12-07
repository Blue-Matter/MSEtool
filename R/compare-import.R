#' Compare an Imported Operating Model with the Assessment
#'
#' `CompareImport()` checks that the historical dynamics of an operating model
#' imported from a stock assessment (with [Import()] or a framework importer
#' such as [ImportSS()], [ImportBAM()], [ImportJJM()], [ImportFRASAM()],
#' [ImportWHAM()], or [ImportAssess()]) reproduce the assessment. It simulates the historical
#' period and compares the OM with the assessment stored in
#' `OM@Misc$Assessment`.
#'
#' Each quantity available in the stored assessment is compared, by stock and
#' fleet:
#'
#' - `Number`: numbers-at-age. For seasonal OMs, the numbers in the OM age
#'   classes (one per time step) are summed into the assessment's annual ages.
#' - `SBiomass`: spawning biomass, if reported.
#' - `Recruits`: recruitment (numbers at the first age class).
#' - `SProduction`: spawning production (e.g., egg production) reported by the
#'   assessment, or, if not reported, calculated from the assessment
#'   numbers-at-age and fecundity-at-age.
#' - `Biomass`: total biomass, if reported.
#' - `Landings`, `Discards`: by fleet, if reported, in biomass or numbers. If
#'   landings are not reported, the predicted catch-at-age multiplied by the
#'   fleet weight-at-age is used.
#' - `F`: total apical fishing mortality (after any process error adjustment;
#'   see `ProcError` in [ImportAssess()]).
#'
#' Catch reported for all stocks combined (e.g. both sexes of an SS3 model) is
#' compared with the OM catch summed over stocks. Differences within the
#' rounding of the reported values have no error (e.g. SS3 discards, the
#' difference of the dead and retained catch printed to six significant
#' digits).
#'
#' The absolute relative error (%) is calculated for each year, and plots are
#' printed for any quantity with errors above `thresh`. Values set by
#' recruitment deviations the OM generated for historical years (years whose
#' recruitment the assessment did not estimate) have no error (`NA`):
#' recruitment in those years, numbers-at-age of the cohorts recruited in them
#' (and the plus group once one of these cohorts enters it), and spawning
#' output, spawning production, biomass and catch from the first of those years
#' on. The plots show the OM values in all years.
#'
#' @param x An [om-class] object returned by an assessment importer, or the
#'   [hist-class] object from `Simulate(OM)`.
#' @param sim Integer. Simulation to compare. Default `1`.
#' @param plot Logical. Print all plots? If `FALSE` (default), plots are only
#'   printed when an error exceeds `thresh`.
#' @param thresh Numeric. Absolute relative error threshold (%) above which a
#'   comparison is flagged and plotted. Default `1`.
#' @param save_plots Logical. Save plots as PNG files in `outdir`?
#' @param outdir Character. Directory for saved plots. Plots are saved in a
#'   sub-directory for each stock.
#' @param width,height Numeric. Passed to [ggplot2::ggsave()].
#' @param silent Logical. Suppress messages?
#'
#' @return Invisibly, the [hist-class] object, so the OM does not need to be
#'   simulated again. The comparison is in `Hist@Misc$Compare`: a list by
#'   stock, each with an element for each compared quantity (`df`, the OM and
#'   assessment values; `MARE`, the absolute relative error (%) by year) and
#'   `Summary`, the maximum absolute relative error (%) of each quantity.
#'
#' @seealso [Import()], [ImportAssess()]
#' @export
#' @seealso openMSE Technical Manual: [Checking the Import](https://docs.openmse.com/om-import.html#sec-om-import-compare)
CompareImport <- function(x, sim = 1, plot = FALSE, thresh = 1,
                          save_plots = FALSE, outdir = 'figures/diagnostics',
                          width = NULL, height = NULL, silent = FALSE) {

  .CheckClass(x, c('om', 'hist'), 'x')
  OM <- if (inherits(x, 'om')) x else x@OM
  Assess <- OM@Misc$Assessment
  if (is.null(Assess))
    cli::cli_abort(c('x' = 'No assessment stored in {.code OM@Misc$Assessment}.',
                     'i' = 'Import the OM with an assessment importer and {.code KeepAssessment = TRUE}.'),
                   call = NULL)
  .CheckAssessOutput(Assess, OM, Inputs = FALSE)

  Hist <- if (inherits(x, 'om')) Simulate(x, silent = TRUE) else x
  if (sim > nSim(Hist))
    cli::cli_abort('{.arg sim} must be <= the number of simulations ({nSim(Hist)})', call = NULL)

  Results <- MakeNamedList(Assess$Stocks)
  for (st in Assess$Stocks) {
    if (!silent) cli::cli_h3('Comparing OM with {Assess$Framework} output: {.val {st}}')
    Out <- .CompareImportStock(Hist, Assess, st, sim)
    figdir <- file.path(outdir, st)
    for (nm in .CompareImportNames) {
      if (is.null(Out[[nm]])) next
      if (silent) {
        Out <- suppressMessages(.ComparePrintPlot(Out, nm, title = paste(st, '-', nm), plot = plot,
                                                  thresh = thresh, save_plots = save_plots,
                                                  figdir = figdir, width = width, height = height))
      } else {
        Out <- .ComparePrintPlot(Out, nm, title = paste(st, '-', nm), plot = plot, thresh = thresh,
                                 save_plots = save_plots, figdir = figdir, width = width, height = height)
      }
      Out[[nm]]$plot <- NULL
    }
    Out$Summary <- vapply(.CompareImportNames, function(nm) {
      if (is.null(Out[[nm]])) return(NA_real_)
      Val <- abs(Out[[nm]]$MARE$MARE)
      if (all(is.na(Val))) NA_real_ else max(Val, na.rm = TRUE)
    }, numeric(1))
    if (!silent) {
      cli::cli_alert_info('Maximum absolute relative error (%) by year:')
      print(round(Out$Summary[!is.na(Out$Summary)], 4))
    }
    Results[[st]] <- Out
  }

  Hist@Misc$Compare <- Results
  invisible(Hist)
}

.CompareImportNames <- c('Number', 'SBiomass', 'SProduction', 'Recruits', 'Biomass', 'Landings', 'Discards', 'F')

# OM and assessment values for one stock
.CompareImportStock <- function(Hist, Assess, st, sim) {
  AName <- Assess$Framework
  Years <- as.numeric(Assess$Years)
  Rep <- Assess$Reported[[st]]
  Der <- Assess$Derived[[st]]
  N <- Assess$Number[[st]]
  Ages <- as.numeric(dimnames(N)$Age)
  Fleets <- Assess$Fleets
  StockOM <- Hist@OM@Stock[[st]]@Name
  OM <- Hist@OM

  ASim <- function(a) {
    if (is.null(a)) return(NULL)
    abind::adrop(abind::asub(a, min(sim, dim(a)[1]), 1, drop = FALSE), 1)
  }
  AYear <- function(a) {
    if (is.null(a)) return(NULL)
    as.numeric(a[min(sim, dim(a)[1]), ])
  }
  # simulation range where one assessment run is compared with several OM
  # simulations (e.g. recruitment deviations generated after the last estimated year)
  UseRange <- dim(N)[1] == 1 && nSim(Hist) > 1
  # OM values for all simulations: Year, Group, Value; summed over stocks if AllStocks
  OMAll <- function(df, group = NULL, AllStocks = FALSE, Gen = 'After') {
    if (!"Generated" %in% names(df))
      df$Generated <- .CompareGenFlag(Hist, df$Year, if (!AllStocks) StockOM, Gen)
    df$Year <- Years[match(round(df$Year, 6), round(Years, 6))]
    df <- df[!is.na(df$Year), , drop = FALSE]
    if ('Stock' %in% names(df) && !AllStocks) df <- df[df$Stock == StockOM, , drop = FALSE]
    df <- data.frame(Sim = df$Sim, Year = df$Year,
                     Group = if (is.null(group)) '' else as.character(df[[group]]),
                     Value = df$Value, Generated = as.numeric(df$Generated))
    stats::aggregate(cbind(Value, Generated) ~ Sim + Year + Group, data = df, FUN = sum)
  }
  OMVal <- function(df) {
    # extractors return one simulation when the values are identical across simulations
    s <- if (sim %in% df$Sim) sim else min(df$Sim)
    out <- df[df$Sim == s, c('Year', 'Group', 'Value', 'Generated'), drop = FALSE]
    out$Generated <- out$Generated > 0
    if (UseRange) {
      q <- function(p) stats::aggregate(Value ~ Year + Group, data = df,
                                        FUN = function(v) stats::quantile(v, p, names = FALSE))
      out <- merge(out, stats::setNames(q(0.05), c('Year', 'Group', 'Lower')), by = c('Year', 'Group'))
      out <- merge(out, stats::setNames(q(0.95), c('Year', 'Group', 'Upper')), by = c('Year', 'Group'))
    }
    out$Model <- 'OM'
    out
  }
  Compare <- function(om, as, Group = NULL, Tolerance = NULL) {
    if (is.null(Group)) {
      om$Group <- NULL
      as <- data.frame(Year = Years, Value = as, Model = AName)
    } else {
      names(om)[names(om) == 'Group'] <- 'Fleet'
      as <- data.frame(Year = rep(Years, length(Group)), Fleet = rep(Group, each = length(Years)),
                       Value = as.vector(as), Model = AName)
      om <- om[om$Fleet %in% Group, , drop = FALSE]
    }
    if (!is.null(Tolerance))
      as$Tolerance <- as.vector(Tolerance)
    df <- dplyr::bind_rows(om, as) |> dplyr::arrange(.data$Year)
    if (!is.null(Group)) df$Fleet <- factor(df$Fleet, levels = Group)
    .CompareMare(df, AName)
  }
  Series <- function(om, as, Gen = 'After') Compare(OMVal(OMAll(om, Gen = Gen)), as)
  # OM catch by fleet in the units of the reported catch (biomass or numbers)
  ByFleet <- function(Fun, as) {
    Units <- attr(as, 'Units')
    AllStocks <- isTRUE(attr(as, 'AllStocks'))
    om <- OMAll(Fun(Hist, byFleet = TRUE), 'Fleet', AllStocks)
    if (!is.null(Units) && any(Units == 'Number')) {
      NumFleets <- names(Units)[Units == 'Number']
      n <- OMAll(Fun(Hist, byFleet = TRUE, byAge = TRUE), 'Fleet', AllStocks)
      om <- rbind(om[!om$Group %in% NumFleets, ], n[n$Group %in% NumFleets, ])
    }
    Compare(OMVal(om), ASim(as), dimnames(as)$Fleet, ASim(attr(as, 'Tolerance')))
  }

  Out <- list(Stock = st)

  ## ---- Numbers-at-age ----
  n <- Number(Hist, df = TRUE, byAge = TRUE)
  if ('Stock' %in% names(n)) n <- n[n$Stock == StockOM, , drop = FALSE]
  n$Generated <- .CompareGenCohort(Hist, n$Year, as.character(n$Age), StockOM)
  AgeMap <- .AssessAgeMap(Assess, match(st, Assess$Stocks), Hist@OM)
  OMAges <- OM@Stock[[st]]@Ages@Classes %||% seq(OM@Stock[[st]]@Ages@MinAge, OM@Stock[[st]]@Ages@MaxAge)
  n$Age <- paste('Age', AgeMap[match(round(as.numeric(as.character(n$Age)), 6), round(as.numeric(OMAges), 6))])
  n <- OMAll(n, 'Age')
  # numerical zeros (e.g. a plus group emptied by sex change) are not compared
  NTol <- 1e-8 * max(ASim(N), na.rm = TRUE)
  Out$Number <- Compare(OMVal(n), t(ASim(N)), paste('Age', Ages), NTol)

  ## ---- Spawning output, recruitment, biomass ----
  if (!is.null(Rep$SBiomass))
    Out$SBiomass <- Series(SBiomass(Hist, df = TRUE), AYear(Rep$SBiomass))
  Rec <- if (!is.null(Rep$Recruits)) AYear(Rep$Recruits) else ASim(N)[1, ]
  Out$Recruits <- Series(Recruits(Hist), Rec, 'In')
  if (!is.null(Rep$Biomass))
    Out$Biomass <- Series(Biomass(Hist, df = TRUE), AYear(Rep$Biomass))
  SP <- if (!is.null(Rep$SProduction)) Rep$SProduction else Der$SProduction
  if (!is.null(SP))
    Out$SProduction <- Series(SProduction(Hist, df = TRUE), AYear(SP))

  ## ---- Landings and discards ----
  Land <- if (!is.null(Rep$Landings)) {
    Rep$Landings
  } else if (!is.null(Rep$CatchAtAge) && is.array(Assess$Fleet[[st]]$WeightRetained)) {
    W <- Assess$Fleet[[st]]$WeightRetained
    W <- Extend(W, AgeClasses = Ages, Years = Years) |> .ArraySubsetYear(Years)
    L <- apply(ASim(Rep$CatchAtAge) * ASim(W), 2:3, sum)
    array(L, c(1, dim(L)), dimnames = c(list(Sim = 1), dimnames(L)))
  }
  if (!is.null(Land))
    Out$Landings <- ByFleet(Landings, Land)
  if (!is.null(Rep$Discards))
    Out$Discards <- ByFleet(Discards, Rep$Discards)

  ## ---- Apical F ----
  FA <- if (!is.null(Rep$FApical)) {
    AYear(Rep$FApical)
  } else if (!is.null(Assess$Fleet[[st]]$F) || !is.null(Assess$Fleet[[st]]$ApicalF)) {
    FD <- .AssessFDead(.AssessStockInputs(Assess, st))
    apply(apply(FD, 1:2, sum), 2, max)
  }
  if (!is.null(FA)) {
    f <- OMAll(FDead(Hist), 'Age', Gen = 'None')
    f <- stats::aggregate(Value ~ Sim + Year, data = f, FUN = max)
    f$Group <- ''
    f$Generated <- 0
    Out$F <- Compare(OMVal(f), FA)
  }

  Out
}
