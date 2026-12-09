#' `mse` Class
#'
#' The `mse` class stores the complete results of a Management Strategy
#' Evaluation. It extends [timeseries-class] with the operating model,
#' management procedures, unfished reference states, biological reference
#' points, and the historical time-series used to initialize the projections.
#'
#' @slot OM The [om-class] object used as the operating model. 
#'
#' @slot MPs Named list of management procedures evaluated in the MSE. Each
#'   element corresponds to one MP applied across all simulations.
#'
#' @slot Unfished An [unfished-class] object containing unfished equilibrium
#'   and dynamic reference trajectories. See [unfished-class] for details.
#'
#' @slot Reference A [reference-class] object containing biological and
#'   management reference points derived from the historical period. See
#'   [reference-class] for details.
#'
#' @slot Hist A [timeseries-class] object containing the historical
#'   time-series of population and fishery dynamics used to initialize the MSE
#'   projections. Use [Hist()] to recover the complete [hist-class] object,
#'   e.g. to pass to [Project()] with additional management procedures.
#'
#' @slot PPD Nested named list of the data passed to the MPs (posterior
#'   predicted data): by MP, then simulation, then stock complex, each a
#'   [data-class] object. The historical years are stored for the first MP
#'   only; use [PPD()] to extract complete data objects for every MP.
#'
#' @slot Log `list`. Internal named list storing diagnostics, warnings, and
#'   assumptions recorded during processing. See [Log()]. Not intended for
#'   direct user access.
#'
#' @slot Misc Named list for carrying arbitrary additional objects alongside
#'   the MSE results.
#'
#' @details
#' The `mse` class inherits all time-series slots from [timeseries-class],
#' covering the projection period. See [timeseries-class] for full slot
#' descriptions including `Number`, `Biomass`, `Landings`, `Discards`,
#' `Effort`, and fishing mortality arrays.
#'
#' @seealso [hist-class], [timeseries-class], [om-class], [unfished-class],
#'   [reference-class], [Hist()], [Advice()]
#'
#' @include class-unions.R
#' @include class-om.R
#' @include class-hist.R
#' @include class-unfished.R
#' @include class-reference.R
#' @name mse-class
#' @export
#' @seealso openMSE Technical Manual: [An Example MSE](https://docs.openmse.com/start-example-mse.html)
setClass("mse",
         slots = c(
           OM        = "om",
           MPs       = "list",
           Unfished  = "unfished",
           Reference = "reference",
           Hist      = "timeseries",
           PPD       = "list",
           Log       = "list",
           Misc      = "list"
         ),
         contains = c("timeseries")
)
