#' Extract Fishing Mortality Time Series
#'
#' `FInteract()`, `FDead()`, and `FRetain()` extract fishing mortality for
#' interactions (encounters), killed, and retained fish
#' respectively, from a [hist-class] or [mse-class] object.
#' 
#' When `byAge = FALSE` the apical (maximum over ages) fishing mortality
#' rate is returned. When `byAge = TRUE` the full age-structured array is
#' retained; `byArea` is always included when `byAge = TRUE`. 
#' 
#' When applied to an [mse-class] object the historical and projection
#' periods are row-bound and labelled via the `Period` column; historical
#' rows carry `MP = "Historical"`.
#' 
#' @param object A [hist-class] or [mse-class] object.
#' @param df Logical. If `FALSE` the raw array slot is returned.
#'   If `TRUE` (default)  a tidy `data.frame` is returned.
#'   
#' @param byAge Logical. If `TRUE` the data frame retains the `Age`
#'   dimension (sourced from the `*Area` slots, which always include
#'   `Area`). If `FALSE` the apical fishing mortality — the maximum over
#'   ages — is returned. Ignored when `df = FALSE`.
#'    
#' @param byArea Logical. If `TRUE` the `Area` dimension is retained.
#'   When `byAge = TRUE` area is always included regardless of this
#'   argument. If `FALSE`, fishing mortality-at-age is averaged over areas,
#'   weighted by numbers-at-age, before the apical value is taken. Ignored
#'   when `df = FALSE`.
#' 
#' @param byFleet Logical. If `TRUE` the `Fleet` dimension is retained.
#'   If `FALSE` values are summed over fleets before the apical or
#'   age-structured extraction. Ignored when `df = FALSE`.
#'   
#' @param Reduce Logical. If `TRUE` (default) simulation dimensions are
#'   reduced using  [ReduceDims()] before conversion to a data frame.
#'   
#' @param IncYear Logical. Passed to [ReduceDims()]; controls whether the
#'   year dimension is retained during reduction. Default `FALSE`.
#' @param Extend Logical. If `TRUE`, rows sharing one value across every
#'   simulation (e.g. the historical period, or any deterministic quantity --
#'   see `Reduce`/[ReduceDims()]) are broadcast to all `nSim` simulations via
#'   [ExtendSims()], rather than appearing once with `Sim = 1`. Default
#'   `FALSE`. Ignored when `df = FALSE`.
#' @param silent Logical. If `FALSE` and `Extend = FALSE`, emits a message
#'   when the returned data frame has rows sharing one value across every
#'   simulation, pointing at `Extend = TRUE`. Default `TRUE`. Ignored when
#'   `df = FALSE`.
#'
#' @return
#' * `df = FALSE` — the raw array slot (`FInteract`, `FDead`, or
#'   `FRetain`).
#' * `df = TRUE` — a tidy `data.frame` with columns `Sim`, `Stock`,
#'   `Year`, `Period`, `MP` (MSE only), and optionally `Age`, `Area`,
#'   and/or `Fleet`, plus `Value` and `Variable`.
#'
#' @example man-examples/F_timeseries.R
#'
#' @rdname F_timeseries
#' @seealso [ExtendSims()]
#' @export
#' @seealso openMSE Technical Manual: [An Example MSE](https://docs.openmse.com/start-example-mse.html), [Fishing Mortality](https://docs.openmse.com/tech-historical.html#sec-tech-historical-f)
FInteract <- function(object,
                      df = TRUE,
                      byAge = TRUE,
                      byArea = FALSE,
                      byFleet = FALSE,
                      Reduce  = TRUE,
                      IncYear = FALSE,
                      Extend  = FALSE,
                      silent  = TRUE) {

  .ExtractFTimeseries(object,
                       df        = df,
                       slot_name = 'FInteract',
                       byAge     = byAge,
                       byArea    = byArea,
                       byFleet   = byFleet,
                       Reduce    = Reduce,
                       IncYear   = IncYear,
                       Extend    = Extend,
                       silent    = silent)
}

#' @name F_timeseries
#' @export
FDead <- function(object,
                  df = TRUE,
                  byAge = TRUE,
                  byArea = FALSE,
                  byFleet = FALSE,
                  Reduce  = TRUE,
                  IncYear = FALSE,
                  Extend  = FALSE,
                  silent  = TRUE) {

  .ExtractFTimeseries(object,
                       df        = df,
                       slot_name = 'FDead',
                       byAge     = byAge,
                       byArea    = byArea,
                       byFleet   = byFleet,
                       Reduce    = Reduce,
                       IncYear   = IncYear,
                       Extend    = Extend,
                       silent    = silent)
}

#' @name F_timeseries
#' @export
FRetain <- function(object,
                    df = TRUE,
                    byAge = TRUE,
                    byArea = FALSE,
                    byFleet = FALSE,
                    Reduce  = TRUE,
                    IncYear = FALSE,
                    Extend  = FALSE,
                    silent  = TRUE) {

  .ExtractFTimeseries(object,
                       df        = df,
                       slot_name = 'FRetain',
                       byAge     = byAge,
                       byArea    = byArea,
                       byFleet   = byFleet,
                       Reduce    = Reduce,
                       IncYear   = IncYear,
                       Extend    = Extend,
                       silent    = silent)
}

.ExtractFTimeseries <- function(object,
                                 slot_name = 'FDead',
                                 df        = FALSE,
                                 byAge     = FALSE,
                                 byArea    = FALSE,
                                 byFleet   = FALSE,
                                 Reduce    = TRUE,
                                 IncYear   = FALSE,
                                 Extend    = FALSE,
                                 silent    = TRUE) {

  .CheckClass(object, c('hist', 'mse'), 'object')

  if (!df)
    return(slot(object, slot_name))

  if (inherits(object, 'hist')) {
    out <- .ExtractFTimeseriesCore(object,
                            OM        = object@OM,
                            slot_name = slot_name,
                            byAge     = byAge,
                            byArea    = byArea,
                            byFleet   = byFleet,
                            Reduce    = Reduce,
                            IncYear   = IncYear)
    return(.FinalizeTimeseriesDF(out, object@OM@nSim, Extend, silent))
  }

  # MSE object: bind historical + projection
  hist <- .ExtractFTimeseriesCore(object@Hist,
                                OM        = object@OM,
                                slot_name = slot_name,
                                byAge     = byAge,
                                byArea    = byArea,
                                byFleet   = byFleet,
                                Reduce    = Reduce,
                                IncYear   = IncYear) |>
    dplyr::mutate(MP = 'Historical')

  proj <- .ExtractFTimeseriesCore(object,
                                OM        = object@OM,
                                slot_name = slot_name,
                                byAge     = byAge,
                                byArea    = byArea,
                                byFleet   = byFleet,
                                Reduce    = Reduce,
                                IncYear   = IncYear)

  out <- dplyr::bind_rows(hist, proj)
  out <- .FinalizeTimeseriesDF(out, object@OM@nSim, Extend, silent)
  class(out) <- c(paste0(tolower(slot_name), '.df'), class(out))
  out
}

.ExtractFTimeseriesCore <- function(object,
                                  OM        = NULL,
                                  slot_name = 'FDead',
                                  byAge     = FALSE,
                                  byArea    = FALSE,
                                  byFleet   = TRUE,
                                  Reduce    = TRUE,
                                  IncYear   = FALSE) {
  isMSE <- inherits(object, 'mse')
  
  if (byArea || byAge) {
    
    arrayAgeList <- switch(slot_name,
                           FInteract = object@FInteractArea,
                           FDead     = object@FDeadArea,
                           FRetain   = object@FRetainArea
    )
    
    if (!byFleet)
      arrayAgeList <- purrr::map(arrayAgeList, SumOverFleet)
    
    if (!byAge)
      arrayAgeList <- purrr::map(arrayAgeList, \(array) {
        dn <- dimnames(array)
        apply(array, names(dn)[names(dn) !='Age'], max)
      })
    
    if (Reduce) 
      arrayAgeList <- purrr::map(arrayAgeList, \(array)
                                 ReduceDims(array, IncYear = IncYear)
      )
    
    df <- purrr::map(arrayAgeList, Array2DF) |>
      dplyr::bind_rows(.id = "Stock")
    
    
    return(
      df |>
        dplyr::mutate(Variable = slot_name,
                      Period   = ifelse(isMSE, 'Projection', 'Historical')) |>
        dplyr::relocate('Sim', 'Stock', 'Year', 'Period') |>
        dplyr::arrange(Sim, Stock, Year)
    )
  }
  
  
  array <- if (byFleet) {
    slot(object, slot_name)
  } else {
    .ApicalFTotal(object, OM %||% object@OM, paste0(slot_name, 'Area'))
  }
  
  if (Reduce)   array <- ReduceDims(array, IncYear = IncYear)
  
  Array2DF(array) |>
    dplyr::mutate(Variable = slot_name,
                  Period   = ifelse(isMSE, 'Projection', 'Historical')) |>
    dplyr::relocate('Sim', 'Stock', 'Year', 'Period')
}
