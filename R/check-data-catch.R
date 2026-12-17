
#' Check catch data availability and units
#'
#' Warns if none of the catch slots in `slot_names` (by default `Landings` and
#' `Discards`) contain data, or if `Landings` and `Discards` are not in the
#' same units as each other. Missing `Discards` alone is not a problem: TACs
#' are then set from `Landings`.
#'
#' If no catch data are available and the MP cannot produce a finite TAC,
#' fleets with no `TAC` or `Effort` advised fish the effort of the last
#' historical year, as under [CurrentEffort()].
#'
#' If `Landings` and `Discards` are not in the same units (e.g. one in
#' `Biomass` and the other in `Number`, or one in `"t"` and the other in
#' `"kg"`), summing them to produce a removals
#' TAC is not meaningful. The unit-mismatch check is only performed when both
#' `'Landings'` and `'Discards'` are included in `slot_names`.
#'
#' Within a projection, warnings are issued only for the first simulation on
#' the MP's first call (`Data@Misc$FirstAdvice`), so they appear once per MP.
#'
#' For an [om-class] or [hist-class] object, the data of every complex are
#' checked: the real data in `OM@Data`, or the historical data of the first
#' simulation in `Hist@Data`.
#'
#' @param Data A [data-class] object, an [om-class] or [hist-class] object, or
#'   a list of [data-class] objects by complex.
#' @param incUnits Logical. If `TRUE` (default), an additional warning is
#'   issued when `Landings` and `Discards` units do not match each other
#'   (only checked when both are included in `slot_names`).
#' @param slot_names Slots to check. Defaults are `Landings` and `Discards`
#'
#' @return `NULL` invisibly, called for its side-effect warnings.
#' @export
#' @seealso openMSE Technical Manual: [Checking Simulations and MSE Results](https://docs.openmse.com/concept-diagnostics.html)
CheckCatch <- function(Data, incUnits = TRUE, slot_names = c('Landings', 'Discards')) {

  .CheckClass(Data, c('data', 'om', 'hist', 'list'), 'Data')

  if (inherits(Data, 'data')) {
    if (!isTRUE(Data@Misc$Sim > 1) && !isFALSE(Data@Misc$FirstAdvice))
      .CheckCatchData(Data, incUnits, slot_names)
    return(invisible(NULL))
  }

  DataList <- if (is.list(Data)) Data else Data@Data
  # data of a hist are by simulation, then complex
  if (length(DataList) && is.list(DataList[[1]])) DataList <- DataList[[1]]
  DataList <- purrr::compact(DataList)

  if (!length(DataList))
    cli::cli_alert_info("No {.cls data} objects in {.arg Data} to check.")

  for (i in seq_along(DataList)) {
    .CheckClass(DataList[[i]], 'data', 'Data')
    .CheckCatchData(DataList[[i]], incUnits, slot_names, names(DataList)[i])
  }
  invisible(NULL)
}

.CheckCatchData <- function(Data, incUnits, slot_names, Name = NULL) {

  no_data <- all(vapply(slot_names, function(s) is.null(.CombineCatchElements(slot(Data, s))@Value), logical(1)))

  unit_mismatch <- FALSE
  if (incUnits && all(c('Landings', 'Discards') %in% slot_names)) {
    LandingsUnits <- Landings(Data)@Units
    DiscardsUnits <- Discards(Data)@Units
    if (!is.null(LandingsUnits) && !is.null(DiscardsUnits)) {
      generic <- c('biomass', 'number')
      specific <- !tolower(LandingsUnits) %in% generic & !tolower(DiscardsUnits) %in% generic
      unit_mismatch <- any(.CatchUnitType(LandingsUnits) != .CatchUnitType(DiscardsUnits) |
                             (specific & LandingsUnits != DiscardsUnits), na.rm = TRUE)
    }
  }

  if (!no_data && !unit_mismatch)
    return(invisible(NULL))

  Stock    <- Data@Misc$StockName %||% Name %||% Data@Name
  MPPrefix <- if (is.null(Data@Misc$MPName)) "" else cli::format_inline("MP {.val {Data@Misc$MPName}}: ")

  if (no_data)
    cli::cli_alert_warning(paste0(
      MPPrefix,
      "no {.val {slot_names}} data for {.val {Stock}}, so no TAC can be calculated from catch. ",
      "The MP will likely return no TAC and effort will stay at the last historical level (as {.fn CurrentEffort})."
    ))

  if (unit_mismatch)
    cli::cli_alert_warning(paste0(
      MPPrefix,
      "{.val Landings} and {.val Discards} for {.val {Stock}} are not in the same units, ",
      "so summing them to set a TAC may give incorrect TAC values."
    ))

  invisible(NULL)

}
