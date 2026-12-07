#' Report of the Observation Error Conditioned on Real Data
#'
#' Writes an HTML report with the [ConditioningTable()] summary, a short
#' description of how each statistic is calculated, and the
#' [PlotConditioning()] figures of every conditioned data series.
#'
#' @param object A [hist-class] or [mse-class] object. With an [mse-class]
#'   object, the report also compares the data generated in the projection
#'   period with the historical data.
#' @param file Character. Path of the HTML file to write. Default
#'   `"Conditioning-Report.html"` in the working directory.
#' @param Sim Integer. Simulation shown in the figures. Default `1`.
#' @param MP Character. Management procedure shown in the figures
#'   ([mse-class] objects only). Default `NULL` (the first).
#' @param title Character. Report title. Default `NULL` uses the operating
#'   model name.
#' @param open Logical. Open the report in the browser? Default `TRUE` in
#'   interactive sessions.
#' @param silent Logical. Suppress messages from rendering? Default `TRUE`.
#'
#' @details Requires the `rmarkdown` package and pandoc.
#'
#' @return The path of the report, invisibly.
#' @seealso [ConditioningTable()], [PlotConditioning()]
#' @examples
#' \dontrun{
#' OM   <- Import("path/to/assessment")
#' Hist <- Simulate(OM)
#' ConditioningReport(Hist)
#'
#' MSE <- Project(Hist, MPs = "refFCurr")
#' ConditioningReport(MSE, file = "Conditioning-MSE.html")
#' }
#' @export
ConditioningReport <- function(object, file = 'Conditioning-Report.html', Sim = 1, MP = NULL,
                               title = NULL, open = interactive(), silent = TRUE) {
  .CheckClass(object, c('hist', 'mse'), 'object')
  CheckPackage('rmarkdown')
  object <- UpdateObject(object)
  Table  <- ConditioningTable(object)
  if (is.null(Table))
    return(invisible(NULL))

  Series <- .CondSeries(.CondObjects(object)$Hist@OM)
  Plots  <- suppressWarnings(PlotConditioning(object, Sim = Sim, MP = MP))
  if (!is.list(Plots) || inherits(Plots, 'gg'))
    Plots <- stats::setNames(list(Plots), .CondSeriesTitle(Series))

  OM     <- object@OM
  IsMSE  <- methods::is(object, 'mse')
  OMName <- OM@Name %||NA% 'Operating model'
  Env <- new.env(parent = globalenv())
  Env$Title     <- title %||% paste('Observation error conditioning:', OMName)
  Env$OMName    <- OMName
  Env$nSimOM    <- nSim(OM)
  Env$HistRange <- paste(range(Years(OM, 'H')), collapse = '-')
  Env$ProjRange <- paste(range(Years(OM, 'P')), collapse = '-')
  Env$IsMSE     <- IsMSE
  Env$MP        <- if (IsMSE) MP %||% dimnames(object@Landings)$MP[1] else NULL
  Env$Table     <- Table
  Env$Plots     <- Plots
  Env$Captions  <- .CondCaptions(Series, IsMSE, Env$MP, Sim)
  Env$Heights   <- .CondFigHeights(Series, IsMSE)

  Template <- system.file('Rmd', 'Conditioning', 'ConditioningReport.Rmd', package = 'MSEtool')
  Dir <- tempfile('ConditioningReport')
  dir.create(Dir)
  on.exit(unlink(Dir, recursive = TRUE), add = TRUE)
  file.copy(Template, Dir)
  file <- normalizePath(file, mustWork = FALSE)
  Out <- rmarkdown::render(file.path(Dir, basename(Template)), output_file = basename(file),
                           output_dir = dirname(file), envir = Env, quiet = silent,
                           intermediates_dir = Dir)
  if (!silent)
    cli::cli_alert_success("Report written to {.file {Out}}")
  if (open)
    utils::browseURL(Out)
  invisible(Out)
}

# figure height of each data series in the report, from its number of panel rows
.CondFigHeights <- function(Series, IsMSE) {
  Comp <- vapply(Series$Type, .CondClass, character(1), USE.NAMES = FALSE) == 'comp'
  Rows <- ifelse(Comp, 1, 2) + IsMSE
  1 + 3.3 * Rows
}

# figure caption of each data series in the report
.CondCaptions <- function(Series, IsMSE, MP, Sim) {
  vapply(seq_len(nrow(Series)), \(r) {
    s <- Series[r, ]
    Title <- paste0(.CondSeriesTitle(s), ', simulation ', Sim, '.')
    Cl <- .CondClass(s$Type)
    Text <- if (Cl == 'comp') {
      c('(a) Mean observed proportions, operating model proportions, and operating model proportions multiplied by exp(Shift), with one panel per stock when the composition covers more than one.',
        '(b) Log residuals of the observed to the operating model proportions by year and class.',
        if (IsMSE) paste0('(c) Mean projected composition under ', MP,
                          ' with the operating model proportions with and without Shift.'))
    } else {
      c('(a) Observed data and the operating model prediction on the observation scale. Filled points are the years used for conditioning.',
        '(b) Log residuals in the conditioned years with plus and minus one standard deviation.',
        '(c) Distribution of the log residuals with the normal density of the same mean and standard deviation.',
        '(d) Each residual against the previous one. The slope of the line is the lag-1 autocorrelation.',
        if (Cl == 'catch') 'Errors of generated catch and effort data are independent between years, so the autocorrelation in (d) is not applied in projections.',
        if (IsMSE) paste0('(e) Historical data and the data generated under ', MP,
                          ' with the true operating model value on the observation scale. (f) Log residuals of the historical and projection periods.'))
    }
    paste(c(Title, Text), collapse = ' ')
  }, character(1))
}
