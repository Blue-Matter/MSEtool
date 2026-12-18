#' Combine Multiple Fleets into a Single Fleet
#'
#' Combines several fleets into a new aggregated fleet within an Operating
#' Model, preserving the overall fishery dynamics that would result from the
#' disaggregated fleets.
#'
#' @param OM An [OM()] object.
#' @param FleetList A named list of character vectors. Each element names the
#'   fleets to merge, and the element's name becomes the name of the new
#'   combined fleet. Multiple entries combine multiple sets of fleets
#'   simultaneously. Defaults to `NULL`, which combines every fleet in `OM`
#'   into one, named `"Combined"`.
#' @param silent `logical(1)`. If `TRUE`, suppresses informational console
#'   messages. Defaults to `FALSE`.
#'
#' @return An updated [OM()] object in which each set of fleets named in
#'   `FleetList` has been replaced by a single aggregated fleet across all
#'   stocks.
#'
#' For each entry in `FleetList`, the first named fleet is replaced in-place
#' by the combined fleet and the remaining fleets are dropped. Combination
#' preserves aggregate fishing mortality, selectivity, retention, discard
#' mortality, and weight-at-age.
#'
#' ## Combination equations
#'
#' Let \eqn{F^{apical}_f} be the apical fishing mortality for fleet \eqn{f},
#' and \eqn{s_f(a)}, \eqn{r_f(a)}, \eqn{d_f(a)} be selectivity, retention,
#' and discard mortality at age \eqn{a}.
#'
#' **F-at-age (interaction)**
#' \deqn{F_{combined}(a) = \sum_f F^{apical}_f \cdot s_f(a)}
#'
#' **Apical F and effort**
#' \deqn{F^{apical}_{combined} = \max_a F_{combined}(a)}
#' the peak of the summed age curve. 
#' \eqn{q} for the combined fleet is taken from the first
#' fleet, and effort is recovered as \eqn{F^{apical}_{combined} / q}.
#'
#' Because effort has no stock dimension (one effort series
#' drives every stock a fleet interacts with) this reconstruction can only
#' define effort for the first stock processed. For every other stock,
#' effort is reused from that first stock's reconstruction, and the
#' difference is instead absorbed into that stock's own \eqn{q}, so
#' \eqn{q_{combined,stock} = F^{apical}_{combined,stock} / \text{Effort}_{ref}}
#' still reproduces that stock's true apical F exactly.
#'
#' **Stock targeting**
#'
#' With stock targeting (multi-stock models), \eqn{F^{apical}_f} is effort
#' \eqn{\times} catchability \eqn{\times} the fleet's targeting weight
#' \eqn{\tau_f} for the stock. The targeting weight of the combined fleet is
#' the mean of \eqn{\tau_f} weighted by effort \eqn{\times} catchability, and
#' its catchability is
#' \eqn{F^{apical}_{combined} / (\text{Effort} \cdot \tau_{combined})}. The
#' mean and covariance of the targeting weights used in projections are fitted
#' to the combined weights (see [FitStockTargeting()]). Values that have been
#' set by the user are averaged over the fleets instead, weighted by mean
#' historical effort \eqn{\times} catchability. In years with zero effort or targeting, catchability
#' is the first fleet's, scaled to the combined catchability of the other
#' years.
#'
#' **Selectivity**
#' \deqn{s_{combined}(a) = F_{combined}(a) \,/\, \max_a F_{combined}(a)}
#'
#' **Retention**
#' \deqn{r_{combined}(a) = \frac{\sum_f F^{apical}_f \cdot s_f(a) \cdot r_f(a)}{F_{combined}(a)}}
#'
#' **Discard mortality** (age-specific discarded-F-weighted average)
#' \deqn{d_{combined}(a) = \frac{\sum_f F^{discard}_f(a) \cdot d_f(a)}{\sum_f F^{discard}_f(a)}}
#' where \eqn{F^{discard}_f(a) = F^{apical}_f \cdot s_f(a) \cdot (1 - r_f(a))}, so
#' that the fishing mortality of dead discards is preserved. At ages where no
#' fleet discards fish, the average is weighted by \eqn{F^{apical}_f \cdot s_f(a)}.
#'
#' **WeightFleetSelected** (age-specific interaction-F-weighted average)
#' \deqn{W^{sel}_{combined}(a) = \frac{\sum_f F_{combined,f}(a)\cdot W^{sel}_f(a)}{F_{combined}(a)}}
#'
#' **WeightFleetRetained** (age-specific retained-F-weighted average)
#' \deqn{W^{ret}_{combined}(a) = \frac{\sum_f F^{retain}_{combined,f}(a)\cdot W^{ret}_f(a)}{F^{retain}_{combined}(a)}}
#'
#' **Years with zero F**
#'
#' In a year and simulation where every combined fleet has zero F, the
#' selectivity, retention, discard mortality, and weight-at-age curves above
#' use each fleet's catchability \eqn{q_f} in place of \eqn{F^{apical}_f}, or
#' equal weights if every \eqn{q_f} is also zero.
#'
#' ## Fleet settings
#'
#' Weights \eqn{w_f} are each fleet's share of the summed apical F in each
#' simulation and historical year (equal shares where the total is zero).
#'
#' - `Effort@Targeting` and `Effort@StockTargetingLambda` are the
#'   \eqn{w_f}-weighted means of the fleets' values.
#' - `Effort@Distribution` is the \eqn{w_f}-weighted mean of the fleets'
#'   fixed distributions, and is derived dynamically unless every fleet has
#'   one.
#' - `Effort@Units` are the first fleet's units, since effort is recovered
#'   from its catchability.
#' - `Closure`: an area is open to the combined fleet where any of its fleets
#'   is open.
#' - Projected catchability (from `qInc`/`qCV`) is
#'   \eqn{q_{combined}(y) = q_{combined}(y_c) \sum_f w_f(y_c)\, q_f(y) / q_f(y_c)},
#'   where \eqn{y_c} is the last historical year.
#' - Fleets must share `Effort@Mode`, and bag-limit settings
#'   (`TripsScalar`, `AnglerPerTrip`, `Theta`) cannot be combined; either is an
#'   error.
#'
#' The combined fleet uses the first fleet's [Obs()] and [Imp()] objects.
#'
#' ## Data
#'
#' For each stock's [Data()] object:
#'
#' - `Landings`, `Discards`, and `Effort` values are summed across the
#'   combined fleets in each year, and are `NA` in years with no data for any
#'   of them. `CV` is \eqn{\sqrt{\sum_f (CV_f \cdot x_f)^2} / \sum_f x_f}, and
#'   `Ref`/`RefCV` are combined in the same way. Catch units must match;
#'   effort recorded in different units is dropped for the combined fleet.
#' - `CPUE` and `Survey` indices named after combined fleets stay in their
#'   slot, and each gets its own [Obs()] entry that carries the fleet's index
#'   observation settings and, unless the index has its own selectivity, the
#'   fleet's selectivity-at-age (and retention) from before combining. For
#'   indices in weight, the selectivity includes the weight-at-age of the fleet
#'   relative to the stock. An index keeps its
#'   fleet's name, with a `" CPUE"` or `" Survey"` suffix where that name is
#'   taken by a fleet or another index. A survey that has the name of the
#'   combined fleet gets the same suffix.
#' - `LandingsAtAge`/`DiscardsAtAge` counts are summed across the combined
#'   fleets. `LandingsAtSize`/`DiscardsAtSize` counts are summed when every
#'   fleet shares the same size-class bins (within floating-point
#'   tolerance), and dropped otherwise. Counts are `NA` in years with no
#'   sample for any of the fleets.
#'
#' Catch, effort, and composition data held by only some fleets of a group
#' are dropped for the combined fleet, since the combined total is unknown.
#' Each drop is recorded as an assumption in the stock's `Data` object (see
#' [Log()]).
#'
#' ## Allocations
#'
#' [FleetAllocation()] and [CatchFrac()] shares are summed across the combined
#' fleets. For each complex with a [SeasonalAllocation()], the combined
#' fleet's seasonal shares are the `FleetAllocation`-weighted mean of its
#' fleets' shares. [HistoricalWeight()] is combined the same way for
#' complexes where `SeasonalAllocation` is derived. If `FleetAllocation` is
#' not set, the fleets' values must be identical. [EffortAllocation()] is
#' reset, and derived again in [Simulate()].
#'
#' ## Interim advice
#'
#' [InterimAdvice()] rows for the combined fleets are replaced by one row per
#' timestep for the new fleet. `Fleet = NA` rows are unchanged. Within each
#' calendar year x Complex x Type, every fleet in a group must have one row
#' for each of the same timesteps, or no rows so that a `Fleet = NA` total
#' covers the combined fleet.
#'
#' - `"TAC"` rows must share `TACType` and `TACUnit`. `Mean` is the sum of the
#'   fleets' means and `CV` is \eqn{\sqrt{\sum_f (CV_f \cdot Mean_f)^2} / \sum_f Mean_f},
#'   the CV of a sum of independent draws. `Max` is the sum of the fleets'
#'   bounds, where a fleet with `CV = NA`/`0` or `Mean = 0` is bounded by its
#'   `Mean`, and is `NA` if any other fleet has no bound.
#' - Relative `"Effort"` rows (`EffType = "Rel"`) must have the same `Mean`,
#'   `CV` and `Max` for every fleet, and are kept as a single row.
#' - Absolute `"Effort"` rows cannot be combined, since effort units depend on
#'   each fleet's catchability.
#'
#' Rows that cannot be combined are an error. In that case, set
#' `InterimAdvice(OM) <- NULL` before combining and supply rows for the new
#' fleet afterwards.
#'
#' @export
CombineFleets <- function(OM, FleetList = NULL, silent = FALSE) {

  .CheckClass(OM)
  if (is.null(FleetList))
    FleetList <- list(Combined = FleetNames(OM))
  .ValidateFleetList(OM, FleetList)
  OM <- .RenameSurveysLikeFleets(OM, names(FleetList), caller = "CombineFleets", silent = silent)
  OM <- .CombineFleetsInterimAdvice(OM, FleetList)

  OM <- Populate(OM, silent = TRUE)

  FleetIndList <- purrr::map(FleetList, \(Fleets)
                             .ResolveFleetIndices(OM, Fleets)
  )
  FleetMap <- .CombineFleetsMap(FleetNames(OM), FleetList)
  OM <- .CombineFleetsAllocation(OM, FleetMap)
  OM <- .CombineFleetsImp(OM, FleetMap)
  Indices <- .CombineFleetsIndices(OM, FleetList, FleetMap, silent)
  OM <- Indices$OM
  HistYears <- Years(OM, "Historical")
  ProjYears <- Years(OM, "Projection")
  StockTargeting <- .CombineFleetsTargeting(OM, FleetList, FleetIndList)

  if (!silent)
    cli::cli_alert_info("Combining fleets into aggregated fleet(s):")

  for (i in seq_along(FleetList)) {
    Name <- names(FleetList)[i]
    FleetInds <- FleetIndList[[i]]
    replaceInd <- FleetInds[1]

    if (!silent)
      cli::cli_li("{.val {FleetList[[i]]}} \u2192 new fleet: {.val {Name}}")

    RefEffort <- NULL
    for (st in seq_len(nStock(OM))) {
      Combined <- .CombineFleetsStock(OM, st, Name, FleetInds, RefEffort = RefEffort)
      OM@Fleet[[st]][[replaceInd]] <- .CombineFleetsSettings(
        Combined$Fleet, OM@Fleet[[st]][FleetInds], HistYears, ProjYears,
        Targeting = .FleetTargeting(OM, st, FleetInds, HistYears))
      names(OM@Fleet[[st]])[replaceInd] <- Name
      if (is.null(RefEffort)) RefEffort <- Combined$Effort
    }
  }

  OM@StockTargeting <- StockTargeting

  # Combine Data
  OM <- .CombineFleetsData(OM, FleetList, silent)
  
  # Combine Obs
  OM <- .CombineFleetsObs(OM, FleetList, silent)
  # indices moved off a combined fleet's first source fleet are not indices of the combined fleet
  for (i in seq_along(OM@Obs)) {
    for (g in names(FleetList)) {
      for (type in c("CPUE", "Survey")) {
        if (FleetList[[g]][1] %in% Indices$Moved[[i]][[type]])
          slot(OM@Obs[[i]][[g]], type) <- new("indicesobs")
      }
    }
  }
  OM@Obs <- purrr::map2(OM@Obs, Indices$Obs, c)

  OM@EffortAllocation <- list()
  OM@EFactor <- list()

  # Drop the source fleets (all but the first index per group)
  drop_names <- purrr::map(FleetList, \(f) f[-1]) |> unlist()
  for (st in seq_len(nStock(OM))) {
    OM@Fleet[[st]][drop_names] <- NULL
  }

  if (nStock(OM) > 1)
    OM <- StandardizeEffort(OM, populate = FALSE, record_assumption = FALSE)
  OM
}


# CPUE and Survey indices named after combined fleets become indices with their
# own Obs entry, keeping the type and the selectivity of their fleet before combining
.CombineFleetsIndices <- function(OM, FleetList, FleetMap, silent = FALSE) {
  GroupFleets <- unlist(FleetList, use.names = FALSE)
  nFleetOrig  <- length(FleetNames(OM))
  NewObs      <- purrr::map(OM@Obs, \(x) list())
  Moved       <- purrr::map(OM@Obs, \(x) list(CPUE = character(0), Survey = character(0)))

  for (i in seq_along(OM@Data)) {
    data    <- OM@Data[[i]]
    stocks  <- OM@Complexes[[i]]
    ObsList <- OM@Obs[[i]]
    taken   <- c(names(FleetMap), names(ObsList)[-seq_len(nFleetOrig)],
                 setdiff(data@Survey@Name, GroupFleets), setdiff(data@CPUE@Name, GroupFleets))
    msgs    <- character(0)

    for (type in c("Survey", "CPUE")) {
      Indices <- slot(data, type)
      for (j in which(Indices@Name %in% GroupFleets)) {
        f <- Indices@Name[j]
        NewName <- .UniqueIndexName(f, type, taken)
        taken <- c(taken, NewName)
        IndexObs <- slot(ObsList[[f]], type)
        Units <- if (length(Indices@Units) >= j) Indices@Units[j] else NA
        IndexObs <- .FixIndexSelectivity(IndexObs, OM, stocks, f, type, Units %||NA% 'Biomass')
        obs <- Obs(Name = NewName)
        slot(obs, type) <- IndexObs
        NewObs[[i]][[NewName]] <- obs
        Indices@Name[j] <- NewName
        Indices@Value <- .RenameColumn(Indices@Value, j, NewName)
        if (.HasFleetColumns(Indices@CV, length(Indices@Name)))
          Indices@CV <- .RenameColumn(Indices@CV, j, NewName)
        Moved[[i]][[type]] <- c(Moved[[i]][[type]], f)
        msgs <- c(msgs, if (NewName == f) {
          cli::format_inline("{type} index {.val {f}} uses the selectivity of fleet {.val {f}} before combining.")
        } else {
          cli::format_inline("{type} index {.val {f}} is now {type} index {.val {NewName}}, using the selectivity of fleet {.val {f}} before combining.")
        })
      }
      slot(data, type) <- Indices
    }

    for (msg in msgs) {
      if (!silent) cli::cli_alert_info(msg)
      data <- .CaptureLog(data, string = msg, name = "CombineFleets", type = "assumption")
    }
    OM@Data[[i]] <- data
  }
  list(OM = OM, Obs = NewObs, Moved = Moved)
}

# surveys named as one of the new fleets `Names` get a name of their own in
# OM@Data and OM@Obs: entries of OM@Obs are found by name
.RenameSurveysLikeFleets <- function(OM, Names, caller, silent = FALSE) {
  Fleets   <- FleetNames(OM)
  Types    <- c("CPUE", "Survey", "SurveyAtAge", "SurveyAtSize")
  ByFleet  <- is.list(OM@Obs) && length(OM@Obs) && all(vapply(OM@Obs, is.list, logical(1)))

  for (i in seq_len(max(length(OM@Data), if (ByFleet) length(OM@Obs)))) {
    data      <- if (length(OM@Data) >= i && isS4(OM@Data[[i]])) OM@Data[[i]]
    ObsNames  <- if (ByFleet && length(OM@Obs) >= i) names(OM@Obs[[i]])
    DataNames <- if (!is.null(data)) lapply(stats::setNames(Types, Types), \(type) .SurveyColumns(slot(data, type)))
    Old <- setdiff(intersect(Names, c(ObsNames, unlist(DataNames))), Fleets)

    for (nm in Old) {
      type <- if (nm %in% DataNames$CPUE && !nm %in% unlist(DataNames[-1])) "CPUE" else "Survey"
      New  <- .UniqueIndexName(nm, type, c(Fleets, Names, ObsNames, unlist(DataNames)))
      lookup <- stats::setNames(nm, New)
      ObsNames <- .RenameMatched(ObsNames, lookup)
      msg <- cli::format_inline("{type} {.val {nm}} is now named {.val {New}}, because {.val {nm}} is the name of a fleet.")
      if (!silent) cli::cli_alert_info(msg)
      if (is.null(data)) next
      for (sl in Types)
        slot(data, sl) <- .RenameSurveyColumns(slot(data, sl), lookup)
      data <- .CaptureLog(data, string = msg, name = caller, type = "assumption")
    }
    if (!length(Old)) next
    if (!is.null(data)) OM@Data[[i]] <- data
    if (is.null(ObsNames)) next
    for (j in which(names(OM@Obs[[i]]) != ObsNames))
      OM@Obs[[i]][[j]]@Name <- ObsNames[j]
    names(OM@Obs[[i]]) <- ObsNames
  }
  OM
}

.SurveyColumns <- function(x) if (is.list(x)) unlist(lapply(x, .SurveyColumns)) else x@Name

# names of a [Year x Index] data slot, or of a list of them by stock
.RenameSurveyColumns <- function(x, lookup) {
  if (is.list(x)) {
    x[] <- lapply(x, .RenameSurveyColumns, lookup)
    return(x)
  }
  if (is.null(x@Name)) return(x)
  x@Name <- .RenameMatched(x@Name, lookup)
  for (sl in setdiff(methods::slotNames(x), c("Name", "Misc"))) {
    val <- slot(x, sl)
    if (length(dim(val)) < 2 || is.null(colnames(val))) next
    colnames(val) <- .RenameMatched(colnames(val), lookup)
    slot(x, sl) <- val
  }
  x
}

.UniqueIndexName <- function(name, suffix, taken) {
  if (!name %in% taken) return(name)
  candidate <- paste(name, suffix)
  if (!candidate %in% taken) return(candidate)
  utils::tail(make.unique(c(taken, candidate)), 1)
}

# an index of `fleet` with its selectivity-at-age for each stock stored, so it no longer depends on the
# fleet. The fleet weight-at-age relative to the stock is included for an index in weight
.FixIndexSelectivity <- function(IndexObs, OM, stocks, fleet, type, Units) {
  if (is.character(IndexObs@Selectivity)) return(IndexObs)
  Basis     <- .IndexBasis(IndexObs, type, fleet, OM, stocks)
  Fleets    <- purrr::map(OM@Fleet[stocks], \(fleets) fleets[[fleet]])
  FromFleet <- is.null(IndexObs@Selectivity)
  InWeight  <- Units == 'Biomass' && Basis != 'Stock'
  YearsAll  <- Years(OM)
  Areas     <- seq_len(nArea(OM))
  object    <- methods::new('hist')
  object@OM <- OM

  Scale <- list()
  if (FromFleet && Basis == 'Retained')
    Scale$Retention <- purrr::map(Fleets, \(fleet) .ArraySubsetYear(.IndexRetainedFleet(fleet)@Retention@MeanAtAge, YearsAll))
  if (InWeight)
    Scale$Weight <- purrr::map2(.IndexWeightAtAge(object, stocks, fleet, IndexObs, type), OM@Stock[stocks], \(weight, stock) {
      Ratio <- ArrayDivide(.ArraySubsetYear(weight, YearsAll), .ArraySubsetYear(stock@Weight@MeanAtAge, YearsAll))
      Ratio[!is.finite(Ratio)] <- 0
      AddDimension(Ratio, 'Area') |> ExtendAreas(Areas)
    })
  Scale <- purrr::discard(Scale, \(x) all(abs(unlist(x) - 1) < 1e-8))

  if (FromFleet)
    IndexObs@Selectivity <- purrr::map(Fleets, \(fleet) fleet@Selectivity@MeanAtAge) |>
      stats::setNames(StockNames(OM)[stocks])
  if (!length(Scale)) return(IndexObs)

  Sel <- .ResolveIndexSelectivity(object, stocks, fleet, IndexObs, YearsAll)
  for (x in Scale)
    Sel <- purrr::map2(Sel, x, ArrayMultiply)
  IndexObs@Selectivity <- stats::setNames(Sel, StockNames(OM)[stocks])
  IndexObs
}


.NALike <- function(x) {
  if (is.null(x)) return(NULL)
  x[] <- NA_real_
  x
}

# append Year x Index columns, aligning rows by year
.AppendIndexColumns <- function(x, y) {
  if (is.null(x)) return(y)
  if (is.null(rownames(x)) || is.null(rownames(y))) return(cbind(x, y))
  Years <- sort(unique(as.numeric(c(rownames(x), rownames(y)))))
  DimNames <- names(dimnames(x))
  if (is.null(DimNames)) DimNames <- c("Year", "Fleet")
  out <- matrix(NA_real_, length(Years), ncol(x) + ncol(y),
                dimnames = stats::setNames(list(Years, c(colnames(x), colnames(y))), DimNames))
  out[match(as.numeric(rownames(x)), Years), seq_len(ncol(x))] <- x
  out[match(as.numeric(rownames(y)), Years), ncol(x) + seq_len(ncol(y))] <- y
  out
}

.HasFleetColumns <- function(x, n) length(dim(x)) == 2 && ncol(x) == n

# drop the entries of dropped indices from a per-index slot, read by position (vector) or column (matrix)
.DropIndexEntries <- function(x, drop, n) {
  if (is.null(x)) return(x)
  d <- dim(x)
  if (length(d) == 2) return(if (d[2] == n) x[, -drop, drop = FALSE] else x)
  keep <- setdiff(seq_len(length(x)), drop)
  if (length(d) == 1) x[keep, drop = FALSE] else x[keep]
}

.SumOrNA <- function(values) {
  out <- rowSums(values, na.rm = TRUE)
  out[rowSums(!is.na(values)) == 0] <- NA
  out
}

# CV of a sum of independent observations (mean CV where the sum is zero); NA where a non-zero observed value has no CV
.SumCV <- function(values, cvs) {
  observed <- !is.na(values)
  total <- rowSums(values, na.rm = TRUE)
  out <- sqrt(rowSums((cvs * values)^2, na.rm = TRUE)) / total
  zero <- total == 0
  out[zero] <- rowMeans(ifelse(observed, cvs, NA), na.rm = TRUE)[zero]
  out[rowSums(observed & values != 0 & is.na(cvs)) > 0 | rowSums(observed) == 0 | !is.finite(out)] <- NA
  out
}

.RenameColumn <- function(x, col, name) {
  if (!is.null(colnames(x))) colnames(x)[col] <- name
  x
}

.LogCombineFleetsDrop <- function(OM, st, type, new_name, reason, silent) {
  msg <- cli::format_inline("{.val {type}} was dropped for the new fleet {.val {new_name}}: {reason}")
  if (!silent) cli::cli_alert_info(msg)
  OM@Data[[st]] <- .CaptureLog(OM@Data[[st]], string = msg, name = "CombineFleets", type = "assumption")
  OM
}

.MissingFleetsReason <- function(fleets) {
  cli::format_inline("fleet{?s} {.val {fleets}} {?has/have} no data, so the combined total is unknown.")
}

# Landings, Discards, and Effort: values summed; drops the group if a fleet has no data or effort units differ
.CombineFleetsDataSum <- function(OM, FleetList,
                                  type = c('Landings', 'Discards', 'Effort'),
                                  silent = FALSE) {

  type <- match.arg(type)

  for (st in seq_along(OM@Data)) {
    Elements <- .SlotElements(slot(OM@Data[[st]], type), "")
    for (el in seq_along(Elements)) {
      data <- Elements[[el]]

      if (is.null(data@Value)) next

      nFleet   <- length(data@Name)
      hasRef   <- methods::.hasSlot(data, "Ref")
      drop_ind <- integer(0)

      for (fl in seq_along(FleetList)) {
        combine_fleets <- FleetList[[fl]]
        new_name <- names(FleetList)[fl]

        ind <- match(combine_fleets, data@Name)
        if (all(is.na(ind))) next

        if (anyNA(ind)) {
          OM <- .LogCombineFleetsDrop(OM, st, type, new_name,
                                      .MissingFleetsReason(combine_fleets[is.na(ind)]), silent)
          drop_ind <- c(drop_ind, ind[!is.na(ind)])
          next
        }

        units <- if (length(data@Units) == nFleet) data@Units[ind] else NULL
        # fleets with no data for this type have NA units
        units <- unique(units[!is.na(units)])
        if (length(units) > 1) {
          if (type != 'Effort')
            cli::cli_abort(c('x'='{.val {type}}: Units must be the same for all combined fleets',
                             'i'='Units for Fleets {.val {combine_fleets}}: {.val {units}}'))
          OM <- .LogCombineFleetsDrop(OM, st, type, new_name,
                                      cli::format_inline("fleets {.val {combine_fleets}} record effort in different units ({.val {units}})."),
                                      silent)
          drop_ind <- c(drop_ind, ind)
          next
        }

        values <- data@Value[, ind, drop = FALSE]
        if (.HasFleetColumns(data@CV, nFleet))
          data@CV[, ind[1]] <- .SumCV(values, data@CV[, ind, drop = FALSE])
        data@Value[, ind[1]] <- .SumOrNA(values)
        if (length(units)) data@Units[ind[1]] <- units

        if (hasRef && .HasFleetColumns(data@Ref, nFleet)) {
          refs <- data@Ref[, ind, drop = FALSE]
          if (.HasFleetColumns(data@RefCV, nFleet))
            data@RefCV[, ind[1]] <- .SumCV(refs, data@RefCV[, ind, drop = FALSE])
          data@Ref[, ind[1]] <- .SumOrNA(refs)
        }

        for (sl in c("Value", "CV", if (hasRef) c("Ref", "RefCV")))
          if (.HasFleetColumns(slot(data, sl), nFleet))
            slot(data, sl) <- .RenameColumn(slot(data, sl), ind[1], new_name)
        data@Name[ind[1]] <- new_name
        drop_ind <- c(drop_ind, ind[-1])
      }

      if (length(drop_ind)) {
        drop_ind   <- sort(unique(drop_ind))
        data@Value <- data@Value[, -drop_ind, drop = FALSE]
        data@Name  <- data@Name[-drop_ind]
        for (sl in c("CV", "Units", if (hasRef) c("Ref", "RefCV")))
          slot(data, sl) <- .DropIndexEntries(slot(data, sl), drop_ind, nFleet)
      }

      Elements[[el]] <- data
    }
    slot(OM@Data[[st]], type) <- if (is.list(slot(OM@Data[[st]], type))) Elements else Elements[[1]]
  }
  OM
}

# counts summed across fleets; NA where no fleet has a sample
.SumCompOrNA <- function(values) {
  out <- apply(values, c(1, 3), sum, na.rm = TRUE)
  out[apply(is.na(values), c(1, 3), all)] <- NA
  out
}

.CombineFleetsDataCompAge <- function(OM, FleetList, type=c('LandingsAtAge', 'DiscardsAtAge'),
                                       silent=FALSE) {

  type <- match.arg(type)

  for (st in seq_along(OM@Data)) {
    Elements <- .SlotElements(slot(OM@Data[[st]], type), "")
    for (el in seq_along(Elements)) {
      data <- Elements[[el]]

      if (is.null(data@Value)) next

      drop_ind <- integer(0)

      for (fl in seq_along(FleetList)) {
        combine_fleets <- FleetList[[fl]]
        new_name <- names(FleetList)[fl]

        ind <- match(combine_fleets, data@Name)
        if (all(is.na(ind))) next

        if (anyNA(ind)) {
          OM <- .LogCombineFleetsDrop(OM, st, type, new_name,
                                      .MissingFleetsReason(combine_fleets[is.na(ind)]), silent)
          drop_ind <- c(drop_ind, ind[!is.na(ind)])
          next
        }

        data@Value[,ind[1],] <- .SumCompOrNA(data@Value[,ind,, drop=FALSE])

        dimnames(data@Value)$Fleet[ind[1]] <- new_name
        data@Name[ind[1]] <- new_name
        drop_ind <- c(drop_ind, ind[-1])
      }
      # drop fleet columns
      if (length(drop_ind)) {
        drop_ind   <- sort(unique(drop_ind))
        data@Value <- data@Value[,-drop_ind,, drop=FALSE]
        data@Name  <- data@Name[-drop_ind]
      }

      data@Joint <- .CombineFleetsJoint(data@Joint, FleetList, data@Name)
      Elements[[el]] <- data
    }
    slot(OM@Data[[st]], type) <- if (is.list(slot(OM@Data[[st]], type))) Elements else Elements[[1]]
  }
  OM
}

.CombineFleetsDataCompSize <- function(OM, FleetList, type=c('LandingsAtSize', 'DiscardsAtSize'),
                                        silent=FALSE) {

  type <- match.arg(type)

  for (st in seq_along(OM@Data)) {
    Elements <- .SlotElements(slot(OM@Data[[st]], type), "")
    for (el in seq_along(Elements)) {
      data <- Elements[[el]]

      if (is.null(data@Value)) next

      drop_ind <- integer(0)

      for (fl in seq_along(FleetList)) {
        combine_fleets <- FleetList[[fl]]
        new_name <- names(FleetList)[fl]

        ind <- match(combine_fleets, data@Name)
        if (all(is.na(ind))) next

        if (anyNA(ind)) {
          OM <- .LogCombineFleetsDrop(OM, st, type, new_name,
                                      .MissingFleetsReason(combine_fleets[is.na(ind)]), silent)
          drop_ind <- c(drop_ind, ind[!is.na(ind)])
          next
        }

        classes_ind <- purrr::map(ind, \(i) .CompdataClasses(data, i))
        same_bins   <- length(classes_ind) < 2 ||
          all(purrr::map_lgl(classes_ind[-1], \(cl) isTRUE(all.equal(cl, classes_ind[[1]]))))

        if (same_bins) {
          nC <- length(classes_ind[[1]])
          data@Value[,ind[1], seq_len(nC)] <- .SumCompOrNA(data@Value[,ind, seq_len(nC), drop=FALSE])
          dimnames(data@Value)$Fleet[ind[1]] <- new_name
          data@Name[ind[1]] <- new_name
          if (is.list(data@Classes))
            names(data@Classes)[ind[1]] <- new_name
          drop_ind <- c(drop_ind, ind[-1])
        } else {
          OM <- .LogCombineFleetsDrop(OM, st, type, new_name,
                                      cli::format_inline("fleets {.val {combine_fleets}} use different size-class bins."),
                                      silent)
          # drop all fleets in this group - no combined column is created
          drop_ind <- c(drop_ind, ind)
        }
      }
      # drop fleet columns
      if (length(drop_ind)) {
        drop_ind     <- sort(unique(drop_ind))
        data@Value   <- data@Value[,-drop_ind,, drop=FALSE]
        data@Name    <- data@Name[-drop_ind]
        if (is.list(data@Classes))
          data@Classes <- data@Classes[-drop_ind]
      }

      data@Joint <- .CombineFleetsJoint(data@Joint, FleetList, data@Name)
      Elements[[el]] <- data
    }
    slot(OM@Data[[st]], type) <- if (is.list(slot(OM@Data[[st]], type))) Elements else Elements[[1]]
  }
  OM
}

# Joint flags of a composition after fleets are combined: a combined fleet is Joint if any of its fleets was
.CombineFleetsJoint <- function(Joint, FleetList, Names) {
  if (!length(Joint)) return(Joint)
  for (nm in names(FleetList))
    if (any(Joint[FleetList[[nm]]] %in% TRUE)) Joint[nm] <- TRUE
  Joint[names(Joint) %in% Names]
}

.CombineFleetsData <- function(OM, FleetList, silent=FALSE) {
  if (!length(OM@Data)) return(OM)

  Combiners <- list(Landings = .CombineFleetsDataSum, Discards = .CombineFleetsDataSum,
                    Effort = .CombineFleetsDataSum,
                    LandingsAtAge = .CombineFleetsDataCompAge, DiscardsAtAge = .CombineFleetsDataCompAge,
                    LandingsAtSize = .CombineFleetsDataCompSize, DiscardsAtSize = .CombineFleetsDataCompSize)
  for (type in names(Combiners))
    OM <- .ApplyOMDataByArea(OM, type, \(O, a)
      Combiners[[type]](O, FleetList, type = type, silent = silent || a > 1))

  OM
}

.CombineFleetsObs <- function(OM, FleetList, silent=FALSE) {
  
  for (st in seq_along(OM@Obs)) {
    obs_list <- OM@Obs[[st]]
    
    for (fl in seq_along(FleetList)) {
      new_name <- names(FleetList)[fl]
      combine_fleets <- FleetList[[fl]]
      
      ind <- match(combine_fleets, names(obs_list))
      names(obs_list)[ind[1]] <- new_name
      obs_list[ind[-1]] <- NULL
    }
    OM@Obs[[st]] <- obs_list
  }
  OM
}

.ValidateFleetList <- function(OM, FleetList) {
  if (!is.list(FleetList))
    cli::cli_abort("`FleetList` must be a list")

  if (is.null(names(FleetList)))
    cli::cli_abort("`FleetList` must be a named list")

  fleetnames <- FleetNames(OM)
  all_supplied <- as.character(unlist(FleetList))
  missing <- !all_supplied %in% fleetnames

  if (any(missing)) {
    cli::cli_abort(c(
      "x" = "Names in `FleetList` do not match `FleetNames(OM)`",
      "i" = "Invalid fleet(s): {.val {all_supplied[missing]}}"
    ))
  }

  .ValidateFleetListUnits(OM, FleetList)
}


.ValidateFleetListUnits <- function(OM, FleetList) {
  if (!length(OM@Data)) return(invisible(NULL))

  for (type in c('Landings', 'Discards')) {
    for (st in seq_along(OM@Data)) {
      data <- slot(OM@Data[[st]], type)
      if (is.null(data@Value) || is.null(data@Units)) next

      for (i in seq_along(FleetList)) {
        ind <- match(FleetList[[i]], data@Name)
        ind <- ind[!is.na(ind)]
        # fleets with no data for this type have NA units
        ind <- ind[!is.na(data@Units[ind])]
        if (length(ind) < 2) next

        units <- data@Units[ind]
        if (length(unique(units)) > 1)
          .AbortMixedUnits(type, names(FleetList)[i], data@Name[ind], units)
      }
    }
  }
  invisible(NULL)
}

.AbortMixedUnits <- function(type, group_name, fleet_names, units) {
  by_unit <- split(fleet_names, units)

  group_lines <- purrr::imap_chr(by_unit, \(fls, u) {
    n <- length(fls)
    cli::format_inline("{.val {u}} ({n} fleet{if (n == 1) '' else 's'}): {.val {fls}}")
  })

  vec_code <- \(x) paste0('c(', paste0('"', x, '"', collapse = ', '), ')')
  suggestion_args <- purrr::imap_chr(by_unit, \(fls, u) paste0(make.names(u), " = ", vec_code(fls)))
  suggestion <- paste0("CombineFleets(OM, FleetList = list(", paste(suggestion_args, collapse = ", "), "))")

  bullets <- c(
    "x" = "Cannot combine fleets recorded in different {.val {type}} units.",
    "i" = "Group {.val {group_name}} mixes units - group fleets by matching units instead:"
  )
  names(group_lines) <- rep("*", length(group_lines))
  bullets <- c(bullets, group_lines, "i" = "e.g. {.code {suggestion}}")

  cli::cli_abort(bullets)
}

.ResolveFleetIndices <- function(OM, Fleets) {
  fleetnames <- FleetNames(OM)
  
  FleetInds <- if (is.character(Fleets)) {
    match(Fleets, fleetnames)
  } else {
    as.integer(Fleets)
  }
  
  if (any(is.na(FleetInds)) || !all(FleetInds %in% seq_along(fleetnames))) {
    cli::cli_abort(c(
      "x" = "Invalid `Fleets` supplied.",
      "i" = "Fleets: {.val {Fleets}}",
      "i" = "Existing fleets: {.val {fleetnames}}"
    ))
  }
  
  FleetInds
}

.StandardizeF <- function(Farray) {
  nms     <- names(dimnames(Farray))
  age_ind <- which(nms == "Age")
  maxF    <- apply(Farray, nms[-age_ind], max) |>
    AddDimension("Age", pos = age_ind)
  ArrayDivide(Farray, maxF)
}

# replace per-fleet weights with `fill_list` wherever they sum to zero; NULL fills equal weights
.FillZeroWeights <- function(weight_list, fill_list = NULL) {
  zero <- Reduce(ArraySum, weight_list) == 0
  if (!any(zero, na.rm = TRUE)) return(weight_list)
  if (is.null(fill_list)) fill_list <- rep(list(zero), length(weight_list))
  purrr::map2(weight_list, fill_list, \(w, fill)
    ArraySum(ArrayMultiply(w, !zero), ArrayMultiply(fill, zero))
  )
}


# targeting weights of each fleet for stock `st` [Sim, Year]; NULL without stock targeting
.FleetTargeting <- function(OM, st, FleetInds, Years) {
  Targeting <- OM@StockTargeting@Targeting
  if (all(is.na(Targeting))) return(NULL)
  purrr::map(FleetInds, \(fl)
    Targeting[, st, fl, , drop = FALSE] |>
      DropDimension('Stock') |>
      DropDimension('Fleet') |>
      ExtendSims(nSim(OM)) |>
      .ArraySubsetYear(Years))
}

# F-weighted mean over fleets; unweighted where total F is zero
.FWeightedMean <- function(value_list, F_list) {
  F_list <- .FillZeroWeights(F_list)
  ArrayDivide(Reduce(ArraySum, purrr::map2(value_list, F_list, ArrayMultiply)),
              Reduce(ArraySum, F_list))
}

# catchability in cells with no information on it (zero effort or targeting):
# the first fleet's, scaled by its mean ratio to the combined catchability in the other years
.FillCatchability <- function(Efficiency, Efficiency1, Empty) {
  Ratio <- Efficiency / Efficiency1
  Ratio[Empty | !is.finite(Ratio)] <- NA
  Scale <- rowMeans(Ratio, na.rm = TRUE)
  Scale[is.nan(Scale)] <- 1
  Efficiency[Empty] <- (Efficiency1 * Scale)[Empty]
  Efficiency
}

.CombineFleetsStock <- function(OM, st, Name, FleetInds, RefEffort = NULL) {

  FleetList <- OM@Fleet[[st]][FleetInds]
  NewFleet  <- Fleet(Name = Name)

  apicalF_list <- purrr::map(FleetList, \(fleet)
                             ArrayMultiply(fleet@Effort@Effort, fleet@Catchability@Efficiency)
  )

  HistYears  <- as.numeric(dimnames(FleetList[[1]]@Effort@Effort)$Year)

  FAtAge <- \(weight_list) purrr::map2(weight_list, FleetList, \(w, fleet)
    w |>
      AddDimension("Age",  pos = 2) |>
      AddDimension("Area", pos = 4) |>
      ArrayMultiply(fleet@Selectivity@MeanAtAge)
  )

  ApicalF <- \(weight_list) Reduce(ArraySum, FAtAge(weight_list)) |>
    apply(c('Sim', 'Year'), max) |>
    .ArraySubsetYear(HistYears) |>
    ExtendSims(nSim(OM))
  Efficiency1 <- FleetList[[1]]@Catchability@Efficiency |>
    .ArraySubsetYear(HistYears) |>
    ExtendSims(nSim(OM))

  EffortOut <- RefEffort
  if (is.null(EffortOut)) {
    EffortOut   <- ArrayDivide(ApicalF(apicalF_list), Efficiency1)
    # effort common to all stocks where the first stock has no F, or is not caught by the first fleet
    TotalEffort <- Reduce(ArraySum, purrr::map(FleetList, \(fleet) fleet@Effort@Effort)) |>
      ExtendSims(nSim(OM))
    NoF <- EffortOut == 0
    EffortOut[NoF] <- TotalEffort[NoF]
  }

  TargetedEffort <- EffortOut
  Targeting <- .FleetTargeting(OM, st, FleetInds, HistYears)
  if (!is.null(Targeting)) {
    apicalF_list   <- purrr::map(apicalF_list, .ArraySubsetYear, Years = HistYears)
    TargetedEffort <- ArrayMultiply(EffortOut, .FWeightedMean(Targeting, apicalF_list))
    apicalF_list   <- purrr::map2(apicalF_list, Targeting, ArrayMultiply)
  }
  Efficiency <- ApicalF(apicalF_list) |>
    ArrayDivide(TargetedEffort) |>
    .FillCatchability(Efficiency1, Empty = TargetedEffort == 0)

  Effort(NewFleet)       <- Effort(Effort = EffortOut)
  Catchability(NewFleet) <- Catchability(Efficiency = Efficiency)

  # TODO - at length

  # where every fleet has zero F, weight the curves by catchability, then equally
  FInteract_list <- apicalF_list |>
    .FillZeroWeights(purrr::map(FleetList, \(fleet) fleet@Catchability@Efficiency)) |>
    .FillZeroWeights() |>
    FAtAge()
  FInteract <- Reduce(ArraySum, FInteract_list)

  Selectivity(NewFleet) <- Selectivity(
    MeanAtAge    = .StandardizeF(FInteract))

  
  FRetain_list <- purrr::map2(FInteract_list, FleetList, \(Fint, fleet)
                              ArrayMultiply(Fint, fleet@Retention@MeanAtAge)
  )
  FRetain <- Reduce(ArraySum, FRetain_list)
  Retention(NewFleet) <- Retention(MeanAtAge = ArrayDivide(FRetain, FInteract))
  
  # weighted by F on discarded fish, or by total F where no fleet discards
  FDiscard_list <- purrr::map2(FInteract_list, FleetList, \(Fint, fleet)
                               ArrayMultiply(Fint, 1 - fleet@Retention@MeanAtAge)
  ) |>
    .FillZeroWeights(FInteract_list)
  FDeadDiscard_list <- purrr::map2(FDiscard_list, FleetList, \(Fdisc, fleet)
                                   ArrayMultiply(Fdisc, fleet@DiscardMortality@MeanAtAge)
  )
  DiscardMortality(NewFleet) <- DiscardMortality(
    MeanAtAge = ArrayDivide(Reduce(ArraySum, FDeadDiscard_list),
                            Reduce(ArraySum, FDiscard_list))
  )
  
  WFSel_list <- purrr::map2(FInteract_list, FleetList, \(Fint, fleet)
                            ArrayMultiply(Fint, AddDimension(WeightFleetSelected(fleet),'Area'))
  )
  WeightFleetSelected(NewFleet) <- ArrayDivide(Reduce(ArraySum, WFSel_list), FInteract) |>
    DropDimension('Area')

  WFRet_list <- purrr::map2(FRetain_list, FleetList, \(Fret, fleet)
                            ArrayMultiply(Fret, AddDimension(WeightFleetRetained(fleet),'Area'))
  )
  WeightFleetRetained(NewFleet) <- ArrayDivide(Reduce(ArraySum, WFRet_list), FRetain) |>
    DropDimension('Area')

  list(Fleet = NewFleet, Effort = EffortOut)
}


.CombineFleetsTargeting <- function(OM, FleetList, FleetIndList) {

  if (nStock(OM) == 1 || all(is.na(OM@StockTargeting@Targeting)))
    return(OM@StockTargeting)
  ST <- .AlignStockTargeting(OM)

  stockSeq  <- seq_len(nStock(OM))
  nSim      <- nSim(OM)
  HistYears <- Years(OM, 'Historical')
  TargYears <- dimnames(ST@Targeting)$Year

  FitMean <- .FittedTargeting(ST, 'Mean')
  FitCov  <- .FittedTargeting(ST, 'Covariance')

  for (i in seq_along(FleetList)) {
    FleetInds  <- FleetIndList[[i]]
    replaceInd <- FleetInds[1]

    # apical F per fleet [Sim, Stock, Year]
    apicalF_list <- purrr::map(FleetInds, \(fl) {
      purrr::map(stockSeq, \(st) {
        fleet <- OM@Fleet[[st]][[fl]]
        ArrayMultiply(fleet@Effort@Effort, fleet@Catchability@Efficiency) |>
          .ArraySubsetYear(TargYears) |>
          ExtendSims(nSim)
      }) |>
        List2Array(name = "Stock", pos = 2) |>
        `dimnames<-`(dimnames(ST@Targeting)[c('Sim', 'Stock', 'Year')])
    })
    meanF_list <- purrr::map(apicalF_list, \(apF)
      apply(.ArraySubsetYear(apF, HistYears), c('Sim', 'Stock'), mean))

    Targeting_list <- purrr::map(FleetInds, \(fl)
      DropDimension(ST@Targeting[, , fl, , drop = FALSE], 'Fleet'))
    ST@Targeting[, , replaceInd, ] <- .FWeightedMean(Targeting_list, apicalF_list)

    Mean_list <- purrr::map(FleetInds, \(fl)
      DropDimension(ST@Mean[, , fl, drop = FALSE], 'Fleet'))
    # NA is fitted to the combined weights
    ST@Mean[, , replaceInd] <- if (all(FitMean[FleetInds])) NA else .FWeightedMean(Mean_list, meanF_list)

    CovWeight_list <- purrr::map(meanF_list, \(mF) {
      w <- array(0, dim = c(nSim, length(stockSeq), length(stockSeq)))
      for (sim in seq_len(nSim))
        w[sim, , ] <- sqrt(outer(mF[sim, ], mF[sim, ]))
      w
    })
    CovTotal <- Reduce(`+`, CovWeight_list)
    CovSum   <- purrr::map2(CovWeight_list, FleetInds, \(w, fl)
      w * array(ST@Covariance[, , , fl], dim(w))) |>
      Reduce(f = `+`)
    ST@Covariance[, , , replaceInd] <- if (all(FitCov[FleetInds])) NA else ifelse(CovTotal > 0, CovSum / CovTotal, 0)
  }

  FleetMap <- .CombineFleetsMap(FleetNames(OM), FleetList)
  Keep     <- vapply(FleetMap, `[`, integer(1), 1)
  ST@Targeting  <- ST@Targeting[, , Keep, , drop = FALSE]
  ST@Mean       <- ST@Mean[, , Keep, drop = FALSE]
  ST@Covariance <- ST@Covariance[, , , Keep, drop = FALSE]
  ST@AC         <- ST@AC[, , Keep, drop = FALSE]
  dimnames(ST@AC)$Fleet         <- names(FleetMap)
  dimnames(ST@Targeting)$Fleet  <- names(FleetMap)
  dimnames(ST@Mean)$Fleet       <- names(FleetMap)
  dimnames(ST@Covariance)$Fleet <- names(FleetMap)

  Record <- ST@Misc$Standardized
  if (!is.null(Record)) {
    Combined <- which(lengths(FleetMap) > 1)
    Record$Mean       <- Record$Mean[, , Keep, drop = FALSE]
    Record$Covariance <- Record$Covariance[, , , Keep, drop = FALSE]
    dimnames(Record$Mean)$Fleet       <- names(FleetMap)
    dimnames(Record$Covariance)$Fleet <- names(FleetMap)
    Record$Mean[, , Combined]         <- NA
    Record$Covariance[, , , Combined] <- NA
    Record$Effort <- Record$Key <- NULL
    ST@Misc$Standardized <- Record
  }
  ST
}
