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

  Plots <- suppressWarnings(PlotConditioning(object, Sim = Sim, MP = MP))
  if (!is.list(Plots) || inherits(Plots, 'gg'))
    Plots <- stats::setNames(list(Plots), .CondSeriesTitle(.CondSeries(.CondObjects(object)$Hist@OM)))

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
