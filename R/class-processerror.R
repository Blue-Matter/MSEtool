#' The `processerror` S4 Class
#'
#' Defines process error in the numbers-at-age of a [stock-class] object:
#' multiplicative deviations applied to the numbers in each age class at the
#' start of each time step, after survival and ageing. Objects are typically
#' created via [ProcessError()], which documents all parameters. This object
#' is optional: when empty, the numbers-at-age have no process error.
#'
#' @slot SD `array` or `NULL`. Standard deviation of the log deviations,
#'   `[Sim, Age]` after [Populate()].
#' @slot AC `array` or `NULL`. Lag-1 (annual) autocorrelation of the log
#'   deviations, `[Sim, Age]` after [Populate()].
#' @slot TruncSD `numeric(1)` or `NULL`. Number of standard deviations at
#'   which the log deviations are truncated.
#' @slot NDevHist `array` or `NULL`. Deviations in the historical time steps,
#'   `[Sim, Age, Year]`.
#' @slot NDevProj `array` or `NULL`. Deviations in the projection time steps,
#'   `[Sim, Age, Year]`.
#' @slot Misc `list`. Used internally.
#'
#' @seealso
#' - [ProcessError()] for the constructor and accessor functions.
#' - [Stock()] for the enclosing stock constructor.
#'
#' @export
#' @include class-unions.R
#' @name processerror-class
setClass('processerror',
         slots = c(
           SD       = "num.array.null",
           AC       = "num.array.null",
           TruncSD  = "num.null",
           NDevHist = "num.array.null",
           NDevProj = "num.array.null",
           Misc     = "list"
         )
)
