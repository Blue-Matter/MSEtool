# positions of `new` names in `old`; NA where there is no match. With the same
# number of names, unmatched ones are taken as renamed, in order.
.MatchTargetingNames <- function(new, old) {
  if (is.null(old)) return(seq_along(new))
  pos <- match(new, old)
  if (length(old) == 1 && all(is.na(pos))) return(rep(1L, length(new)))
  if (length(old) == length(new))
    pos[is.na(pos)] <- setdiff(seq_along(old), pos)
  pos
}

# `x` with the dimensions and names of `Template`; NA where `x` has no values
.AlignTargetingArray <- function(x, Template) {
  if (is.null(x)) return(Template)
  DN <- dimnames(Template)
  x  <- ExtendSims(x, length(DN$Sim))
  if ('Year' %in% names(DN))
    x <- .ArraySubsetYear(x, DN$Year)
  idx <- purrr::imap(DN, \(new, nm) if (nm %in% c('Sim', 'Year')) seq_along(new) else NULL)
  for (i in which(vapply(idx, is.null, logical(1))))
    idx[[i]] <- .MatchTargetingNames(DN[[i]], dimnames(x)[[i]])
  out <- do.call('[', c(list(x), unname(idx), list(drop = FALSE)))
  dimnames(out) <- DN
  out
}

# StockTargeting of `OM` with its arrays, and the record of the last
# standardized values (`Misc$Standardized`), matched to the simulations,
# stocks, fleets and years of `OM`
.AlignStockTargeting <- function(OM) {
  ST        <- OM@StockTargeting
  HistYears <- as.numeric(Years(OM, 'H'))
  TargYears <- as.numeric(dimnames(ST@Targeting)$Year)
  Template  <- .StockTargetingTemplate(OM, c(HistYears, TargYears[TargYears > max(HistYears) + 1e-6]))

  for (sl in c('Mean', 'Covariance', 'AC', 'Targeting'))
    methods::slot(ST, sl) <- .AlignTargetingArray(methods::slot(ST, sl), methods::slot(Template, sl))

  Record <- ST@Misc$Standardized
  if (!is.null(Record)) {
    for (nm in c('Mean', 'Covariance'))
      Record[[nm]] <- .AlignTargetingArray(Record[[nm]], methods::slot(Template, nm))
    Record$Effort <- .AlignTargetingArray(Record$Effort, .EffortRecordTemplate(OM))
    ST@Misc$Standardized <- Record
  }
  ST
}

.EffortRecordTemplate <- function(OM) {
  DN <- list(Sim = seq_len(nSim(OM)), Year = Years(OM, 'H'), Fleet = FleetNames(OM))
  array(NA_real_, lengths(DN), DN)
}

# effort of fleet `fl` by stock [Sim, Stock, Year]
.EffortByStock <- function(OM, fl) {
  HistYears <- Years(OM, 'H')
  purrr::map(OM@Fleet, \(Fleets) Extend(Fleets[[fl]]@Effort@Effort, nSim = nSim(OM), Years = HistYears)) |>
    List2Array('Stock', pos = 2)
}

.EffortTolerance <- function(Effort) 1e-6 * min(1, max(Effort, 0, na.rm = TRUE))

# Targeting weights that apply to `Effort` [Sim, Stock, Year]. A weight of zero
# becomes 1 where the stock has been given effort: its effort has changed from
# `Saved` [Sim, Year] and either differs from the other stocks' effort or no
# stock has a weight.
.ApplicableWeights <- function(Weights, Effort, Saved = NULL) {
  Weights[is.na(Weights)] <- 1
  tol   <- .EffortTolerance(Effort)
  Stock <- rep(1L, dim(Effort)[2])
  ByStock <- \(x) aperm(array(x, c(dim(Effort)[c(1, 3)], length(Stock))), c(1, 3, 2))

  Differs <- apply(abs(Effort - Effort[, Stock, , drop = FALSE]) > tol, c(1, 3), any)
  AllZero <- apply(Weights == 0, c(1, 3), all)
  Edited  <- abs(Effort - ByStock(if (is.null(Saved)) NA_real_ else Saved)) > tol
  # no record of the effort: zero weights for every stock are from years with no effort
  NoRecord <- is.na(Edited)
  Edited[NoRecord] <- length(Stock) > 1 & ByStock(AllZero)[NoRecord]

  Weights[Weights == 0 & Effort > tol & Edited & ByStock(Differs | AllZero)] <- 1
  Weights
}

# multiply effort by the targeting weights and clear the weights
.FoldStockTargeting <- function(OM) {
  if (!is.null(OM@StockTargeting@Targeting) && !all(is.na(OM@StockTargeting@Targeting))) {
    ST  <- .AlignStockTargeting(OM)
    Yrs <- seq_along(Years(OM, 'H'))
    for (fl in seq_len(nFleet(OM))) {
      Effort  <- .EffortByStock(OM, fl)
      Weights <- array(ST@Targeting[, , fl, Yrs], dim(Effort)) |>
        .ApplicableWeights(Effort, ST@Misc$Standardized$Effort[, , fl])
      for (st in seq_along(OM@Fleet)) {
        E <- Effort[, st, , drop = FALSE] * Weights[, st, , drop = FALSE]
        OM@Fleet[[st]][[fl]]@Effort@Effort <- DropDimension(E, 'Stock') |> ReduceDims()
      }
    }
  }
  OM@StockTargeting <- new('stocktargeting')
  OM
}

# TRUE for fleets whose `sl` values are those fitted by FitStockTargeting(),
# FALSE where they have been set by the user
.FittedTargeting <- function(ST, sl) {
  Values <- methods::slot(ST, sl)
  Fitted <- ST@Misc$Standardized[[sl]]
  nd     <- length(dim(Values))
  if (is.null(Fitted)) return(rep(FALSE, dim(Values)[nd]))
  Ours <- !is.na(Fitted)
  Same <- !Ours | (!is.na(Values) & abs(Values - Fitted) < 1e-8)
  unname(apply(Ours, nd, any) & apply(Same, nd, all))
}

.TargetingKey <- function(Targeting) digest::digest(as.vector(Targeting), algo = 'spookyhash')
