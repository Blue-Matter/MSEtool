#' Process Error Constructor and Accessors
#'
#' Construct a [processerror-class] object defining process error in the
#' numbers-at-age of a [stock-class], or access and replace the
#' `ProcessError` slot of a [stock-class] and its individual slots.
#' `ProcessError` is optional; when empty, the numbers-at-age have no process
#' error.
#'
#' @param SD `numeric` or `NULL`. Standard deviation of the log deviations.
#'   A scalar, a vector with one value per age class, or a `[Sim, Age]`
#'   array. If `NULL` (default), calculated by age from `NDevHist` if it is
#'   supplied, otherwise `0`. An object that contains `ProcessError` objects
#'   returns them; see *Pass-Through Access*.
#' @param AC `numeric` or `NULL`. Lag-1 (annual) autocorrelation of the log
#'   deviations, in the same formats as `SD`. If `NULL` (default), calculated
#'   by age from `NDevHist` if it is supplied, otherwise `0`.
#' @param TruncSD `numeric(1)` or `NULL`. Number of standard deviations at
#'   which the log deviations are truncated. If `NULL` (default), `3`.
#' @param NDevHist `array` or `NULL`. Deviations in the historical time steps,
#'   `[Sim, Age, Year]` or `[Age, Year]`. `NA` values are generated.
#' @param NDevProj `array` or `NULL`. Deviations in the projection time steps,
#'   `[Sim, Age, Year]` or `[Age, Year]`. `NA` values are generated.
#' @param x A [processerror-class] object for slot accessors, or an object that
#'   contains `ProcessError` objects for `ProcessError<-` (see *Pass-Through
#'   Access*).
#' @param value For `ProcessError<-`: a [processerror-class] object, or a list
#'   of them named by stock. For `NDevHist<-` and `NDevProj<-`: an array of
#'   deviations.
#'
#' @details
#' ## Dynamics
#'
#' The deviation for age class `a` in time step `y` multiplies the numbers in
#' age class `a` at the start of time step `y`, after survival from the
#' previous time step and the accumulation of the plus group, and before
#' movement among areas. Deviations of the youngest age class are not used
#' (recruitment deviations are set in [SRR()]), nor are those of the first
#' historical time step, whose numbers are set by the initial conditions.
#'
#' Reference points, per-recruit and equilibrium calculations do not include
#' process error. The dynamic unfished conditions include it.
#'
#' ## Generated Deviations
#'
#' Deviations not supplied (`NULL` or `NA`) are generated for each age class
#' as a truncated, bias-corrected (mean 1) lognormal AR(1) process with
#' standard deviation `SD` and autocorrelation `AC`, continuing from any
#' supplied deviations, as for recruitment deviations ([GenRecDevs()]). In
#' seasonal models one deviation is generated per calendar year and applied in
#' its first time step. When `SD` is `0` for all age classes and no
#' deviations are supplied, the stock has no process error.
#'
#' ## Slot Accessors
#'
#' ```r
#' SD(pe)       <- 0.2
#' AC(pe)       <- 0.5
#' TruncSD(pe)  <- 2
#' NDevHist(pe) <- my_hist_array
#' NDevProj(pe) <- NULL
#' ```
#'
#' @template passthrough-stock
#' @templateVar slot ProcessError
#' @templateVar arg SD
#'
#' @return
#' - `ProcessError()` returns a [processerror-class] object. If `SD` contains
#'   `ProcessError` objects, returns them (see *Pass-Through Access*).
#' - `ProcessError<-` returns `x` with the `ProcessError` slot replaced.
#' - `NDevHist()` and `NDevProj()` return the deviations.
#' - `NDevHist<-` and `NDevProj<-` return `x` with the slot updated and the
#'   object re-validated.
#'
#' @seealso
#' - [processerror-class] for the class definition.
#' - [SRR()] for recruitment deviations.
#' - [Stock()] for the enclosing stock constructor.
#'
#' @examples
#' pe <- ProcessError(SD = 0.2, AC = 0.3)
#' Stock <- Stock(ProcessError = pe)
#' ProcessError(Stock)
#'
#' @export
ProcessError <- function(SD = NULL,
                         AC = NULL,
                         TruncSD = NULL,
                         NDevHist = NULL,
                         NDevProj = NULL) {

  if (.IsStockComponentSource(SD)) {
    if (inherits(SD, c('data', 'obs', .LifeHistoryClasses)) || .IsDataContainer(SD, c('data', .LifeHistoryClasses)))
      cli::cli_abort('Life-history data has no {.code ProcessError}.', call = NULL)
    return(.GetStockSlot(SD, 'ProcessError'))
  }

  methods::new("processerror",
               SD       = SD,
               AC       = AC,
               TruncSD  = TruncSD,
               NDevHist = NDevHist,
               NDevProj = NDevProj)
}

#' @rdname ProcessError
#' @export
`ProcessError<-` <- function(x, value) {
  .AssignStockSlot(x, value, 'ProcessError')
}

#' @rdname ProcessError
#' @export
NDevHist <- function(x) {
  .CheckClass(x, "processerror", "x")
  x@NDevHist
}

#' @rdname ProcessError
#' @export
`NDevHist<-` <- function(x, value) {
  .CheckClass(x, "processerror", "x")
  x@NDevHist <- value
  methods::validObject(x)
  x
}

#' @rdname ProcessError
#' @export
NDevProj <- function(x) {
  .CheckClass(x, "processerror", "x")
  x@NDevProj
}

#' @rdname ProcessError
#' @export
`NDevProj<-` <- function(x, value) {
  .CheckClass(x, "processerror", "x")
  x@NDevProj <- value
  methods::validObject(x)
  x
}
