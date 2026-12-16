#' Reference Management Procedures
#'
#' Diagnostic management procedures that fish at fixed fractions of `FMSY`
#' (effort-based) or `MSY` (TAC-based), using true operating-model reference
#' points. 
#'
#' `refFMSY`, `refFMSY75`, `refFMSY50` set effort so that realised F
#' equals 100%, 75%, or 50% of `FMSY`, and default to being applied every
#' year (like any MP, this can be overridden via `OM@Interval`).
#'
#' `refMSY`, `refMSY75`, `refMSY50` set an annual removals TAC to 100%,
#' 75%, or 50% of `MSY` (landings plus discards). On a seasonal `OM`
#' (`OM@Seasons > 1`) the annual TAC is split across seasons by
#' [SeasonalAllocation()].
#'
#' `refFCurr` fixes F at its last historical value. It is currently a wrapper
#' around [CurrentEffort()], since `advice-class` has no way to specify
#' apical F directly. In spatial models, or where catchability (`q`) drifts
#' over time, realised F can diverge from the last historical effort. It will
#' be updated to set F directly once `advice-class` supports it.
#'
#' `NoFishing` sets Effort to 0 every year
#'
#' `FMSY`/`MSY` are computed once, during `Simulate()`, at the terminal
#' historical year (or `OM@Control$RefYears`) and held fixed for the whole
#' projection; i.e., they are not recalculated per projection year. If there
#' are several reference years, the values for the last one are used.
#'
#' `refFMSY*` set effort relative to the last historical year, as the ratio
#' of `FMSY` to the apical fishing mortality in the last historical year. If
#' that fishing mortality is zero or not available, effort is kept at the
#' last historical level and a warning is recorded in the log (see [Log()]).
#'
#' In simulations where reference points are not available, each reference MP
#' returns empty advice, and a single warning listing those simulations is
#' issued in the first projection year.
#'
#' The `refFMSY*` and `refMSY*` MPs read reference points from
#' `Data@Misc$DataOM@Reference`, requested by their
#' `attr(MP, 'DataOM') <- list(Reference = TRUE)`. A custom MP that calls one
#' of them needs `Reference` as well, via its own `DataOM` attribute or
#' `OM@Control$DataOM`; see [OMControl].
#'
#' In spatial `OM`s, fleet targeting means the realised F from `refFMSY*`
#' may differ from the specified fraction of `FMSY`, because the `FMSY`
#' calculation does not account for spatial structure.
#'
#' @param Data A [data-class] object containing historical observations.
#'
#' @return An [advice-class] object.
#'
#' @seealso [Advice()], [data-class], [advice-class], [CalcMSY()], [F_FMSY()],
#'   [CurrentEffort()]
#' @name ReferenceMPs
#' @seealso openMSE Technical Manual: [Example Management Procedures](https://docs.openmse.com/mp-example-mps.html), [Management Procedures](https://docs.openmse.com/mp-management-procedures.html)
NULL


#' @rdname ReferenceMPs
#' @export
refFMSY <- function(Data) .RefFMSYAdvice(Data, 1)
class(refFMSY) <- 'mp'
attr(refFMSY, 'Interval') <- 1
attr(refFMSY, 'DataOM') <- list(Reference = TRUE)

#' @rdname ReferenceMPs
#' @export
refFMSY75 <- function(Data) .RefFMSYAdvice(Data, 0.75)
class(refFMSY75) <- 'mp'
attr(refFMSY75, 'Interval') <- 1
attr(refFMSY75, 'DataOM') <- list(Reference = TRUE)

#' @rdname ReferenceMPs
#' @export
refFMSY50 <- function(Data) .RefFMSYAdvice(Data, 0.5)
class(refFMSY50) <- 'mp'
attr(refFMSY50, 'Interval') <- 1
attr(refFMSY50, 'DataOM') <- list(Reference = TRUE)

#' @rdname ReferenceMPs
#' @export
refMSY <- function(Data) .RefMSYAdvice(Data, 1)
class(refMSY) <- 'mp'
attr(refMSY, 'Interval') <- 1
attr(refMSY, 'DataOM') <- list(Reference = TRUE)

#' @rdname ReferenceMPs
#' @export
refMSY75 <- function(Data) .RefMSYAdvice(Data, 0.75)
class(refMSY75) <- 'mp'
attr(refMSY75, 'Interval') <- 1
attr(refMSY75, 'DataOM') <- list(Reference = TRUE)

#' @rdname ReferenceMPs
#' @export
refMSY50 <- function(Data) .RefMSYAdvice(Data, 0.5)
class(refMSY50) <- 'mp'
attr(refMSY50, 'Interval') <- 1
attr(refMSY50, 'DataOM') <- list(Reference = TRUE)

#' @rdname ReferenceMPs
#' @export
refFCurr <- function(Data) CurrentEffort(Data)
class(refFCurr) <- 'mp'
attr(refFCurr, 'EverySeason') <- TRUE

#' @rdname ReferenceMPs
#' @export
NoFishing <- function(Data) Advice(Effort = 0, EffType = 'Abs')
class(NoFishing) <- 'mp'
attr(NoFishing, 'Interval') <- 1

#' @rdname ReferenceMPs
#' @export
ReferenceMPs <- function() {
  c('refFMSY', 'refFMSY75', 'refFMSY50', 'refMSY', 'refMSY75', 'refMSY50',
    'refFCurr', 'NoFishing')
}



.RefPointValue <- function(arr, StockName) {
  if (is.null(arr) || !length(arr))
    return(NA_real_)
  
  dn        <- dimnames(arr)
  stock_pos <- which(names(dn) == 'Stock')
  
  if (length(stock_pos) && !is.null(StockName) && StockName %in% dn[[stock_pos]]) {
    idx <- rep(list(TRUE), length(dim(arr)))
    idx[[stock_pos]] <- match(StockName, dn[[stock_pos]])
    arr <- do.call('[', c(list(arr), idx, list(drop = TRUE)))
  }
  
  val <- as.numeric(arr)
  val[length(val)]
}


.RefMSYCatchValue <- function(arr, StockName) {
  if (is.null(arr) || !length(arr))
    return(NA_real_)
  
  dn        <- dimnames(arr)
  stock_pos <- which(names(dn) == 'Stock')
  
  if (!length(stock_pos))
    return(.RefPointValue(arr, StockName))
  
  if (!is.null(StockName) && StockName %in% dn[[stock_pos]])
    return(.RefPointValue(arr, StockName))
  
  sub <- apply(arr, setdiff(names(dn), 'Stock'), sum, na.rm = TRUE)
  val <- as.numeric(sub)
  val[length(val)]
}

# Annual apical F_dead of the fleet total in the last historical year, on the basis of FMSY [Sim, Stock, Year]
.FCurrentApical <- function(Hist) {
  LastYear <- floor(max(as.numeric(Years(Hist, 'Historical'))))
  .ApicalFByComplex(Hist, Hist@OM) |> .ArraySubsetYear(LastYear)
}

# NULL if the historical dynamics have not been calculated
.CalcFCurrent <- function(Hist) {
  if (!any(Hist@Biomass > 0, na.rm = TRUE)) return(NULL)
  .FCurrentApical(Hist)
}

.RefFMSYAdvice <- function(Data, fraction) {
  ref <- Data@Misc$DataOM@Reference
  FMSY     <- .RefPointValue(ref@MSY@FMSY,           Data@Misc$StockName)
  FCurrent <- .RefPointValue(ref@MSY@Misc$FCurrent,  Data@Misc$StockName)
  
  if (is.na(FMSY))
    return(Advice())

  if (is.na(FCurrent) || FCurrent <= 0) {
    if (isTRUE(Data@Misc$FirstAdvice))
      cli::cli_warn("Fishing mortality in the last historical year is {if (is.na(FCurrent)) 'not available' else 'zero'}, so effort cannot be set relative to {.field FMSY}. Effort is kept at the last historical level.")
    return(Advice())
  }
  
  Advice(Effort = fraction * FMSY / FCurrent, EffType = 'Rel')
}

.RefMSYAdvice <- function(Data, fraction) {
  ref <- Data@Misc$DataOM@Reference
  Landings <- .RefMSYCatchValue(ref@MSY@MSYLandings, Data@Misc$StockName)
  Discards <- .RefMSYCatchValue(ref@MSY@MSYDiscards, Data@Misc$StockName)

  if (is.na(Landings))
    return(Advice())
  if (is.na(Discards))
    Discards <- 0

  Advice(TAC = fraction * (Landings + Discards), TACType = 'Removals')
}
