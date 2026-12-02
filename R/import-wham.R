#' Import a WHAM Model into an Operating Model
#'
#' Importing WHAM models into an [om-class] object is not currently
#' supported. The legacy [WHAM2OM()] supports single-fleet WHAM models with a
#' limited set of recruitment models.
#'
#' @param obj A fitted WHAM model (the object returned by `wham::fit_wham()`).
#' @param ... Not used.
#'
#' @return No value; importing WHAM models is not currently supported.
#' @seealso [ImportSS()], [ImportBAM()], [WHAM2OM()] (legacy, single-fleet
#'   only)
#' @export
ImportWHAM <- function(obj, ...) {
  cli::cli_abort(c(
    "x" = "Importing WHAM models is not currently supported.",
    "i" = "The legacy {.fn WHAM2OM} (single-fleet only, limited recruitment models) may work for your case."
  ), call = NULL)
}
