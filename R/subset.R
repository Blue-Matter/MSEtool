#' Subset an object by simulation, year, age, MP, and/or fleet
#'
#' Recursively subsets an object along the `Sim`, `Year`, `Age`, `MP`, and/or
#' `Fleet` & `Stock` dimensions. The function operates on arbitrarily nested structures
#' including S4 objects, lists, arrays, and named numeric vectors.
#'
#' @param object An object to be subset. Supported types include:
#'   * S4 objects (all slots are recursively subset)
#'   * Lists (including `StockList`, `FleetList`, etc.)
#'   * Arrays with a `Sim`, `Year`, `Age`, `MP`, and/or `Fleet` dimension
#'   * Named numeric vectors (for `Sim` and `Age` dimensions)
#'   * Data frames with a `Sim` column
#'
#' @param Sims   Numeric vector of simulation indices to retain, in the order
#'   they are returned. `NULL` skips. An `om` is populated with [Populate()]
#'   before it is subset. Subsetting an `om`, `hist`, or `mse`
#'   object records the original simulation numbers, so projections of the
#'   subset reproduce those simulations of the full object.
#' @param Years  Numeric vector of calendar years to retain. `NULL` skips.
#'   An `om` or `hist` subset by `Years` keeps the years of its operating
#'   model, so it can be summarised and plotted but not simulated or projected.
#'   Historical values are not imputed for years after the historical period.
#' @param Ages   Numeric vector of age classes to retain. `NULL` skips.
#' @param MPs    Integer or character vector of MPs to retain. `NULL` skips.
#'   Retained MPs keep their order in the object.
#' @param Fleets Character vector of fleets to retain. `NULL` skips.
#' @param Stocks Character vector of stock names, or numeric vector of stock
#'   indices, to retain. For `om`, `hist`, and `mse` objects the retained
#'   stocks must form whole complexes. `NULL` skips.
#' @param Impute Logical; only relevant when subsetting by `Years`. If `TRUE`
#'   (default), years not present in the object are imputed from the nearest
#'   available past year. If `FALSE`, years earlier than the earliest available
#'   year are dropped rather than imputed.
#'
#' @details
#' Subsetting is applied sequentially when multiple dimensions are supplied,
#' allowing consistent extraction across simulations, years, and age classes in
#' a single call.
#'
#' In the `Misc` slots, the records MSEtool writes (MP advice, TAC attainment,
#' and changes to selectivity, retention, and discard mortality) are subset
#' along every dimension. Other `Misc` content, including `Advice@@Misc` set by
#' an MP, is subset only by `Sims` and `Stocks`.
#'
#' @return An object of the same class as `object`, subset according to the
#'   supplied dimension arguments.
#'   
#' @example man-examples/Subset.R
#' @export
Subset <- function(object,
                   Sims   = NULL,
                   Years  = NULL,
                   Ages   = NULL,
                   MPs    = NULL,
                   Fleets = NULL,
                   Stocks = NULL,
                   Impute = TRUE) {

  if (inherits(object, c("om", "hist", "mse"))) object <- UpdateObject(object)

  if (!is.null(Sims)) {
    # populating names every array's Sim dimension and fixes the per-sim draws
    if (inherits(object, "om")) object <- Populate(object, silent = TRUE)
    OM     <- .SimOM(object)
    object <- .SubsetSim(object, Sims)
    if (!is.null(OM)) object <- .SetGlobalSims(object, OM, Sims)
  }
  if (!is.null(Years)) {
    if (inherits(object, "hist")) {
      object <- .SubsetHistObjYears(object, Years, Impute)
    } else {
      Hist   <- if (inherits(object, "mse")) .SubsetHistYears(object@Hist, Years, Impute)
      OM     <- .SimOM(object)
      object <- .SubsetYear(object, Years, Impute)
      if (!is.null(Hist)) object@Hist <- Hist
      if (!is.null(OM) && !inherits(object, "om")) object@OM <- .KeepRecDevHistYears(object@OM, OM, Years, Impute)
    }
  }
  if (!is.null(Ages))   object <- .SubsetAge(object, Ages)
  if (!is.null(MPs)) {
    MPs <- .SubsetMPNames(object, MPs)
    if (inherits(object, "mse")) object <- .SubsetMPPPD(object, MPs)
    object <- .SubsetMP(object, MPs)
  }
  if (!is.null(Fleets)) object <- .SubsetFleet(object, Fleets)
  if (!is.null(Stocks)) {
    OM <- .SimOM(object)
    object <- if (is.null(OM)) .SubsetStock(object, Stocks) else .SubsetStockOM(object, OM, Stocks)
  }

  object
}

# MSE@Hist holds only historical time steps, so later years are not imputed into it
.SubsetHistYears <- function(Hist, Years, Impute) {
  HistTS <- as.numeric(dimnames(Hist@SBiomass)$Year)
  if (!length(HistTS)) return(.SubsetYear(Hist, Years, Impute))
  .SubsetYear(Hist, Years[as.numeric(Years) <= max(HistTS)], Impute)
}

# historical outputs are not extended past their last year
.SubsetHistObjYears <- function(Hist, Years, Impute) {
  OM <- Hist@OM
  for (s in setdiff(slotNames(Hist), c("OM", "Misc"))) {
    val <- slot(Hist, s)
    if (!is.null(val)) slot(Hist, s) <- .SubsetYear(val, Years, Impute, Extend = FALSE)
  }
  Hist <- .SubsetMiscEntries(Hist, "Advice", .KeepYearKeys, Years)
  Hist <- .SubsetMiscEntries(Hist, setdiff(.MiscByYear, "Advice"), .KeepYears, Years)
  Hist@OM <- .KeepRecDevHistYears(.SubsetYear(OM, Years, Impute), OM, Years, Impute)
  Hist
}

# RecDevHist holds historical years only, so years after its last are not imputed into it
.KeepRecDevHistYears <- function(OMSub, OM, Years, Impute) {
  for (st in seq_along(OMSub@Stock)) {
    Dev <- OM@Stock[[st]]@SRR@RecDevHist
    if (!is.null(Dev))
      OMSub@Stock[[st]]@SRR@RecDevHist <- .SubsetYear(Dev, Years, Impute, Extend = FALSE)
  }
  OMSub
}

# Subsets an om/hist/mse to whole complexes and re-indexes `Complexes` to the retained stocks
.SubsetStockOM <- function(object, OM, Stocks) {
  OM        <- .UpdateSPFrom(OM)
  AllStocks <- StockNames(OM)

  if (is.numeric(Stocks)) {
    bad <- Stocks[!Stocks %in% seq_along(AllStocks)]
    if (length(bad))
      cli::cli_abort("Stock index {.val {bad}} out of range: the object has {length(AllStocks)} stock{?s}")
    Stocks <- AllStocks[Stocks]
  }
  bad <- setdiff(Stocks, AllStocks)
  if (length(bad))
    cli::cli_abort(c("Stock{?s} {.val {bad}} not found",
                     "i" = "Stocks are {.val {AllStocks}}"))
  Keep <- AllStocks[AllStocks %in% Stocks]

  Complexes <- OM@Complexes %||% list()
  KeptCx <- purrr::map_lgl(Complexes, \(ix) all(AllStocks[ix] %in% Keep))
  Partial <- purrr::map_lgl(Complexes, \(ix) any(AllStocks[ix] %in% Keep)) & !KeptCx
  if (any(Partial))
    cli::cli_abort(c("`Stocks` must retain or drop whole complexes",
                     "x" = "Complex{?es} {.val {names(Complexes)[Partial]}} would be split"))

  OM@Herm <- purrr::map(OM@Herm, \(h) {
    if (is.numeric(h@From)) h@From <- AllStocks[h@From]
    if (is.numeric(h@To))   h@To   <- AllStocks[h@To]
    h
  })
  HermStocks <- purrr::map(OM@Herm, \(h) c(h@From, h@To))
  HermKept   <- purrr::map_lgl(HermStocks, \(s) all(s %in% Keep))
  HermSplit  <- purrr::map_lgl(HermStocks, \(s) any(s %in% Keep)) & !HermKept
  if (any(HermSplit))
    cli::cli_abort("`Stocks` would split a {.field Herm} transition between {.val {HermStocks[HermSplit][[1]]}}")

  for (st in match(Keep, AllStocks)) {
    Src <- AllStocks[.ResolveSPFromWeights(OM@Stock[[st]]@SRR@SPFrom, AllStocks, st)$from]
    if (!all(Src %in% Keep))
      cli::cli_abort("Stock {.val {AllStocks[st]}} recruits from dropped stock{?s} {.val {setdiff(Src, Keep)}} via {.field SRR@SPFrom}")
  }

  OM@Herm      <- OM@Herm[HermKept]
  OM@Complexes <- purrr::map(Complexes[KeptCx], \(ix) match(AllStocks[ix], Keep))
  if (inherits(object, "om")) object <- OM else object@OM <- OM

  KeepNames <- unique(c(Keep, names(Complexes)[KeptCx]))
  AllNames  <- unique(c(AllStocks, names(Complexes)))
  .SubsetStockNames(object, Keep, AllStocks, KeepNames, AllNames)
}

# Lists keyed by stock or complex names keep the retained names; `Stock` array dims keep retained stocks
.SubsetStockNames <- function(object, Keep, AllStocks, KeepNames, AllNames) {
  if (isS4(object)) {
    for (s in methods::slotNames(object)) {
      val <- methods::slot(object, s)
      if (!is.null(val))
        methods::slot(object, s) <- .SubsetStockNames(val, Keep, AllStocks, KeepNames, AllNames)
    }
    return(object)
  }

  if (is.list(object)) {
    if (!length(object)) return(object)
    nms <- names(object)
    if (!is.null(nms) && all(nzchar(nms)) && all(nms %in% AllNames))
      object <- object[nms %in% KeepNames]
    for (i in seq_along(object)) {
      el <- object[[i]]
      if (!is.null(el))
        object[[i]] <- .SubsetStockNames(el, Keep, AllStocks, KeepNames, AllNames)
    }
    return(object)
  }

  if (is.array(object)) {
    StockDN <- dimnames(object)$Stock
    if (!is.null(StockDN) && all(StockDN %in% AllStocks))
      object <- .ArraySubsetStock(object, intersect(StockDN, Keep))
    return(object)
  }

  object
}

# The `om` that holds an object's nSim and global sim IDs, or NULL
.SimOM <- function(object) {
  if (inherits(object, "om")) return(object)
  if (isS4(object) && "OM" %in% methods::slotNames(object) && inherits(object@OM, "om"))
    return(object@OM)
  NULL
}

# Records which sims of the full run a subset holds, so per-sim seeds follow the sim
.SetGlobalSims <- function(object, OM, Sims) {
  SimIDs  <- .GlobalSim(OM, Sims)
  nGlobal <- .GlobalNSim(OM)
  Identity <- nGlobal == length(Sims) && identical(as.numeric(SimIDs), as.numeric(seq_len(nGlobal)))
  Set <- \(om) {
    om@Misc$SimIDs     <- if (Identity) NULL else SimIDs
    om@Misc$nSimGlobal <- if (Identity) NULL else nGlobal
    om
  }
  if (inherits(object, "om")) return(Set(object))
  object@OM <- Set(object@OM)
  object
}

# nSim of the object a .SubsetSim() call starts from, or NULL if it has none
.TopNSim <- function(object) {
  OM <- .SimOM(object)
  n  <- if (!is.null(OM)) OM@nSim else if (isS4(object) && "nSim" %in% methods::slotNames(object)) object@nSim
  if (is.numeric(n) && length(n) == 1 && !is.na(n)) n else NULL
}

# Names a per-sim vector "1".."nSim" so .SubsetSim() recognizes it
.NameSims <- function(x, nSim) {
  if (!is.null(x) && is.null(dim(x)) && length(x) == nSim)
    names(x) <- seq_len(nSim)
  x
}

# Slots `CalcFisheryDynamics_`/`HistView` read (inst/include/hist_view.h),
# plus what `.CatchMatrix()`
.DynamicsProbeSlots <- c(
  "Number", "Biomass", "SBiomass", "SProduction",
  "Interactions", "Landings", "Discards",
  "InteractAtAge", "LandingsAtAge", "DiscardsAtAge",
  "LandingsAtSize", "DiscardsAtSize",
  "Effort", "Distribution",
  "FInteract", "FDead", "FRetain",
  "FInteractArea", "FDeadArea", "FRetainArea",
  "Misc"
)

# Slice specific slots of an S4 object down to a single simulation.
.SliceSim <- function(object, sim, slots) {
  nSim <- .TopNSim(object)
  Source <- object
  if (isS4(object) && "OM" %in% slotNames(object) &&
      "nSim" %in% slotNames(object@OM)) {
    object@OM@nSim <- 1L
    object@OM@StockTargeting <- .SubsetSim(object@OM@StockTargeting, sim, keep_sim_name = FALSE,
                                           nSim = nSim)
  }
  for (s in slots)
    slot(object, s) <- .SubsetSim(slot(object, s), sim, keep_sim_name = FALSE, nSim = nSim)
  if (isS4(object))
    for (s in intersect(.DynamicsOutputSlots, slotNames(object)))
      if (.SharesArrays(slot(object, s), slot(Source, s)))
        slot(object, s) <- rlang::duplicate(slot(object, s), shallow = FALSE)
  object
}

.SharesArrays <- function(a, b) {
  if (is.list(a) && is.list(b) && length(a) == length(b))
    return(any(vapply(seq_along(a), \(i) .SharesArrays(a[[i]], b[[i]]), logical(1))))
  identical(rlang::obj_address(a), rlang::obj_address(b))
}

.MiscSelRet  <- c("Selectivity", "Retention", "DiscardMortality", "FleetWeight")
.MiscByYear  <- c("Advice", "TACAttainment", "BagLimit", "MaxF", "EffortAttainment", .MiscSelRet)
.MiscByAge   <- c("Advice", .MiscSelRet, "InitialAtAge")
.MiscByMP    <- c("Advice", "TACAttainment", "BagLimit", "MaxF", "EffortAttainment", "Interval", .MiscSelRet)
.MiscByFleet <- c("Advice", "TACAttainment", "BagLimit", "MaxF", "EffortAttainment", .MiscSelRet, "AnnualTAC")

.SubsetMiscEntries <- function(object, Keep, fn, ...) {
  if (!"Misc" %in% methods::slotNames(object) || !is.list(object@Misc)) return(object)
  for (nm in intersect(Keep, names(object@Misc)))
    if (!is.null(object@Misc[[nm]]))
      object@Misc[[nm]] <- fn(object@Misc[[nm]], ...)
  object
}

.MakeDimIndex <- function(i, array, along) {
  nd  <- length(dim(array))
  idx <- vector("list", nd)
  for (k in seq_len(nd))
    idx[[k]] <- if (k == along) i else seq_len(dim(array)[k])
  idx
}

.SubsetSim <- function(object, Sims, keep_sim_name = FALSE, debug = FALSE, broadcast = FALSE,
                       nSim = NULL) {
  Sims <- as.numeric(Sims)
  nSim <- nSim %||% .TopNSim(object)
  SimKeys <- if (!is.null(nSim)) {
    Keys <- list(as.character(seq_len(nSim)))
    OM <- .SimOM(object)
    if (!is.null(OM) && !is.null(OM@Misc$SimIDs))
      Keys <- c(Keys, list(as.character(.GlobalSim(OM, seq_len(nSim)))))
    Keys
  }
  .SubsetSimNode(object, Sims, keep_sim_name, debug, broadcast, nSim, SimKeys)
}

.IsSimKeyed <- function(object, nSim, SimKeys) {
  nms <- names(object)
  if (is.null(nms)) return(FALSE)
  if (is.null(nSim))
    return(identical(nms, as.character(seq_along(object))))
  length(object) == nSim && any(vapply(SimKeys, identical, logical(1), nms))
}

.SimLabels <- function(Sims, keep_sim_name) {
  if (keep_sim_name) Sims else seq_along(Sims)
}

.SubsetSimNode <- function(object, Sims, keep_sim_name, debug, broadcast, nSim, SimKeys) {

  if (debug)  cli::cli_alert("Class {.val {class(object)}}")

  if (isS4(object)) {
    if (debug) cli::cli_alert("S4 Object")
    slots <- slotNames(object)
    Before <- object
    for (s in slots) {
      if (debug) cli::cli_alert("Slot {.val {s}}")
      val <- slot(object, s)
      if (!is.null(val))
        slot(object, s) <- .SubsetSimNode(val, Sims, keep_sim_name, debug, broadcast, nSim, SimKeys)
    }
    if ("Misc" %in% slots && !is.null(Before@Misc[["Derived"]]))
      object <- .SubsetDerived(object, Before)

    if ("nSim" %in% slots)
      object@nSim <- length(Sims)

    return(object)
  }

  if (is.data.frame(object))
    return(.DFSubsetSim(object, Sims, keep_sim_name))

  if (is.list(object)) {
    n <- length(object)
    if (n == 0) return(object)

    if (.IsSimKeyed(object, nSim, SimKeys)) {
      .CheckSimsAvailable(Sims, n)
      object <- object[Sims]
      names(object) <- .SimLabels(Sims, keep_sim_name)
      return(object)
    }

    for (i in seq_len(n)) {
      el <- object[[i]]
      if (!is.null(el))
        object[[i]] <- .SubsetSimNode(el, Sims, keep_sim_name, debug, broadcast, nSim, SimKeys)
    }
    return(object)
  }

  if (is.array(object)) {
    dnames <- dimnames(object)
    if (!is.null(dnames) && "Sim" %in% names(dnames)) {
      if (length(dnames$Sim) == 1L && !broadcast)
        return(object)
      object <- .ArraySubsetSim(object, Sims, keep_sim_name = keep_sim_name)
    }
    return(object)
  }

  # per-sim vectors named by sim (e.g. Obs@Survey@Efficiency)
  if (is.atomic(object) && is.null(dim(object)) && !is.null(nSim) && nSim > 1 &&
      .IsSimKeyed(object, nSim, SimKeys)) {
    .CheckSimsAvailable(Sims, nSim)
    object <- object[Sims]
    names(object) <- .SimLabels(Sims, keep_sim_name)
    return(object)
  }

  object
}

# Renumbers a duplicated or NA `Sim` dimension (e.g. all "1") to 1..n
.RepairSimDimnames <- function(object) {
  if (isS4(object)) {
    for (s in methods::slotNames(object)) {
      val <- methods::slot(object, s)
      if (!is.null(val))
        methods::slot(object, s, check = FALSE) <- .RepairSimDimnames(val)
    }
    return(object)
  }

  if (is.list(object) && !is.data.frame(object)) {
    for (i in seq_along(object))
      if (!is.null(object[[i]])) object[[i]] <- .RepairSimDimnames(object[[i]])
    return(object)
  }

  if (is.array(object)) {
    dn <- dimnames(object)
    if ("Sim" %in% names(dn) && length(dn$Sim) > 1) {
      s <- suppressWarnings(as.numeric(dn$Sim))
      if (anyNA(s) || anyDuplicated(s)) {
        dn$Sim <- as.character(seq_along(s))
        dimnames(object) <- dn
      }
    }
  }
  object
}

.CheckSimsAvailable <- function(Sims, n) {
  if (any(Sims < 1 | Sims > n | Sims != round(Sims)))
    cli::cli_abort("`Sims` ({.val {Sims}}) must be within 1:{n}.")
}

# Rows of a data frame with a `Sim` column, in the order of `Sims`; one-sim frames apply to all sims
.DFSubsetSim <- function(df, Sims, keep_sim_name = FALSE) {
  if (!"Sim" %in% names(df) || !nrow(df) || length(unique(df$Sim)) == 1L)
    return(df)
  Missing <- setdiff(Sims, df$Sim)
  if (length(Missing))
    cli::cli_abort("`Sims` {.val {Missing}} not found in a data frame with {length(unique(df$Sim))} sims.")
  Pos  <- lapply(Sims, \(s) which(df$Sim == s))
  Rows <- unlist(Pos)
  out  <- df[Rows, , drop = FALSE]
  out$Sim <- rep(.SimLabels(Sims, keep_sim_name), lengths(Pos))
  rownames(out) <- NULL
  out
}

# One sim of an array with `Sim` first, without the `Sim` dimension; the last sim if there are fewer
.TakeSim <- function(x, sim) {
  if (is.null(dim(x))) return(x)
  abind::adrop(abind::asub(x, min(sim, dim(x)[1]), 1, drop = FALSE), 1)
}

.ArraySubsetSim <- function(array, Sims = NULL, keep_sim_name = FALSE) {
  .CheckClass(array, 'array', 'array')
  .CheckClass(Sims, c('numeric', 'integer'), 'Sims')

  if (is.null(Sims)) return(array)

  DN <- dimnames(array)
  if (is.null(DN) || !"Sim" %in% names(DN))
    cli::cli_abort("`Sim` dimension not found in this array")

  SimVals <- as.numeric(DN$Sim)
  Along   <- match("Sim", names(DN))

  if (length(SimVals) == 1L) {
    idx <- rep(1L, length(Sims))
  } else {
    idx <- match(Sims, SimVals)
    if (anyNA(idx)) {
      Missing <- Sims[is.na(idx)]
      cli::cli_abort("`Sims` {.val {Missing}} not found in an array with {length(SimVals)} sims.")
    }
  }

  out <- if (identical(idx, seq_along(SimVals))) {
    array
  } else {
    do.call(`[`, c(list(array), .MakeDimIndex(idx, array, Along),
                   list(drop = FALSE)))
  }
  dimnames(out)[[Along]] <- .SimLabels(Sims, keep_sim_name)
  out
}

.SubsetYear <- function(object, Years, Impute=TRUE, debug=FALSE, Extend=TRUE) {
  
  if (debug) cli::cli_alert('Class {.val {class(object)}}')
  
  if (isS4(object)) {
    if (debug) cli::cli_alert("S4 Object")
    slots <- setdiff(slotNames(object), 'Misc')
    for (s in slots) {
      if (debug) cli::cli_alert("Slot {.val {s}}")
      val <- slot(object, s)
      if (debug) cli::cli_alert('Class val {.val {class(val)}}')
      if (!is.null(val))
        slot(object, s) <- Recall(val, Years, Impute, debug, Extend)
    }
    object <- .SubsetMiscEntries(object, "Advice", .KeepYearKeys, Years)
    object <- .SubsetMiscEntries(object, setdiff(.MiscByYear, "Advice"), .KeepYears, Years)
    return(object)
  }

  if (is.list(object)) {
    for (j in seq_along(object)) {
      if (!is.null(object[[j]]))
        object[[j]] <- Recall(object[[j]], Years, Impute, debug, Extend)
    }
    return(object)
  }
  
  if (is.array(object)) {
    dnames <- dimnames(object)
    if (!is.null(dnames) && "Year" %in% names(dnames) &&
        !is.null(dnames[["Year"]])) {
      object <- .ArraySubsetYear(object, Years, Impute = Impute, Extend = Extend)
    }
    return(object)
  }
  
  if (is.numeric(object)) {
    if (!is.null(names(object))) {
      ind <- which(names(object) %in% Years)
      if (any(ind))
        return(object[ind])
    }
    
    if (any(is.na(object)))
      return(object)
    
    if (all(object > 1000) && all(object < 3000)) {
      ind <- object %in% Years 
      if (any(ind))
        return(object[ind])  
    }
    
  }
  
  object
}

# drops Year rows after MaxYear (up to and including Until) from every year-indexed array; Misc untouched
.DropDataYearsAfter <- function(object, MaxYear, Until = Inf) {
  if (isS4(object)) {
    for (s in setdiff(slotNames(object), 'Misc')) {
      val <- slot(object, s)
      if (!is.null(val) && (isS4(val) || is.list(val) || is.array(val)))
        slot(object, s) <- .DropDataYearsAfter(val, MaxYear, Until)
    }
    return(object)
  }
  if (is.list(object)) {
    for (j in seq_along(object))
      if (!is.null(object[[j]]))
        object[[j]] <- .DropDataYearsAfter(object[[j]], MaxYear, Until)
    return(object)
  }
  if (!is.array(object) || is.null(dimnames(object)[["Year"]])) return(object)
  .DropYearsAfter(object, MaxYear + 1e-8, Until + 1e-8)
}

# Extend = FALSE: years after the last year of a multi-year array are dropped, not imputed
.ArraySubsetYear<- function(array, Years = NULL, Impute = TRUE, Extend = TRUE) {
  
  if (is.null(Years)) return(array)

  Years <- as.numeric(Years)
  DN <- dimnames(array)
  if (is.null(DN)) return(array)
  

  TSind <- match("Year", names(DN))
  if (is.na(TSind)) 
    cli::cli_abort("`Year` dimension not found in this array")
  
  YearVals <- as.numeric(DN[[TSind]])

  TSexist  <- Years[Years %in% YearVals]
  TSimpute <- Years[!Years %in% YearVals]
  
  if (!Impute && length(TSexist)) 
    TSimpute <- TSimpute[TSimpute >= min(YearVals)]
  if (!Extend && length(YearVals) > 1)
    TSimpute <- TSimpute[TSimpute <= max(YearVals)]
  
  if (length(TSimpute)) {
    array <- ExtendYears(array, TSimpute)
    YearVals <- as.numeric(dimnames(array)[[TSind]])
  }
  
  idx <- YearVals %in% Years
  if (all(idx)) return(array)
  do.call(`[`, c(list(array), .MakeDimIndex(idx, array, TSind),
                 list(drop = FALSE)))
}

# Lists keyed by MP then time step keep only the existing time steps in `Years`
.KeepYearKeys <- function(x, Years) {
  lapply(x, \(byMP) byMP[as.numeric(names(byMP)) %in% as.numeric(Years)])
}

# Keeps only the existing time steps in `Years`, without imputing missing ones
.KeepYears <- function(x, Years) {
  if (is.list(x)) return(lapply(x, .KeepYears, Years = Years))
  TSind <- match("Year", names(dimnames(x)))
  if (!is.array(x) || is.na(TSind)) return(x)
  idx <- as.numeric(dimnames(x)[[TSind]]) %in% as.numeric(Years)
  do.call(`[`, c(list(x), .MakeDimIndex(idx, x, TSind), list(drop = FALSE)))
}

# `Until`: years after it are kept
.DropYearsAfter <- function(array, LastYear, Until = Inf) {
  TSind <- match("Year", names(dimnames(array)))
  if (is.na(TSind)) return(array)
  Yrs <- as.numeric(dimnames(array)[[TSind]])
  idx <- Yrs <= LastYear | Yrs > Until
  if (all(idx)) return(array)
  do.call(`[`, c(list(array), .MakeDimIndex(idx, array, TSind),
                 list(drop = FALSE)))
}

.SubsetAge <- function(object, Ages, debug = FALSE) {
  
  if (debug) cli::cli_alert('Class {.val {class(object)}}')
  
  if (isS4(object)) {
    if (debug) cli::cli_alert("S4 Object")
    slots <- setdiff(slotNames(object), 'Misc')
    for (s in slots) {
      if (debug) cli::cli_alert("Slot {.val {s}}")
      val <- slot(object, s)
      if (!is.null(val))
        slot(object, s) <- Recall(val, Ages, debug)
    }
    return(.SubsetMiscEntries(object, .MiscByAge, .SubsetAge, Ages))
  }
  
  if (is.list(object)) {
    n <- length(object)
    if (n == 0) return(object)
    for (i in seq_len(n)) {
      el <- object[[i]]
      if (!is.null(el))
        object[[i]] <- Recall(el, Ages, debug)
    }
    return(object)
  }
  
  if (is.array(object)) {
    dnames <- dimnames(object)
    if (!is.null(dnames) && "Age" %in% names(dnames))
      object <- .ArraySubsetAge(object, Ages)
    return(object)
  }

  object
}

.ArraySubsetAge <- function(array, Ages=NULL) {
  
  if (is.null(Ages))return(array)
  
  Ages <-  as.numeric(Ages) 
  DN <- dimnames(array)
  if (is.null(DN)) return(array)
  
  AgeInd <- match("Age", names(DN))
  if (is.na(AgeInd)) 
    cli::cli_abort("`Age` dimension not found in this array", .internal = TRUE)
  
    
  AgeVals <- as.numeric(DN[[AgeInd]])
  
  if (max(Ages) > max(AgeVals) && length(AgeVals)>1) 
    cli::cli_abort("`Ages` greater than ages in this array")
  
  sel <- AgeVals %in% Ages
  if (all(sel)) return(array)
  do.call(`[`, c(list(array), .MakeDimIndex(sel, array, AgeInd),
                 list(drop = FALSE)))

}

# MP names in the object's order, so named lists and MP arrays are subset alike
.SubsetMPNames <- function(object, MPs) {
  if (!isS4(object) || !"MPs" %in% methods::slotNames(object)) return(MPs)
  MPNames <- names(object@MPs)
  if (is.null(MPNames)) return(MPs)
  if (is.numeric(MPs)) {
    bad <- MPs[!MPs %in% seq_along(MPNames)]
    if (length(bad))
      cli::cli_abort("MP index {.val {bad}} out of range: the object has {length(MPNames)} MP{?s}")
    MPs <- MPNames[MPs]
  }
  bad <- setdiff(MPs, MPNames)
  if (length(bad))
    cli::cli_abort(c("MP{?s} {.val {bad}} not found", "i" = "MPs are {.val {MPNames}}"))
  intersect(MPNames, MPs)
}

.KeepMPKeys <- function(x, MPs) {
  if (is.numeric(MPs)) return(x[MPs[MPs %in% seq_along(x)]])
  x[intersect(MPs, names(x))]
}

# Historical data are stored with the first MP's PPD, so they move to the first retained MP
.SubsetMPPPD <- function(MSE, MPs) {
  First <- intersect(names(MSE@PPD), MPs)[1]
  if (length(MSE@PPD) < 2 || is.na(First) || First == names(MSE@PPD)[1])
    return(MSE)
  HistData <- .SubsetYear(MSE@PPD[[1]], Years = Years(MSE, 'H'))
  MSE@PPD[[First]] <- JoinYear(HistData, MSE@PPD[[First]]) |> .SetPPDMisc(MSE@PPD[[First]])
  MSE
}

.SubsetMP <- function(object, MPs=NULL, debug = FALSE) {
  
  if (debug) cli::cli_alert('Class {.val {class(object)}}')
  
  if (isS4(object)) {
    if (debug) cli::cli_alert("S4 Object")
    slots <- setdiff(slotNames(object), 'Misc')
    for (s in slots) {
      if (debug) cli::cli_alert("Slot {.val {s}}")
      val <- slot(object, s)
      if (!is.null(val))
        slot(object, s) <- Recall(val, MPs, debug)
    }
    return(.SubsetMiscEntries(object, .MiscByMP, .KeepMPKeys, MPs))
  }
  
  if (is.list(object)) {
    n <- length(object)
    if (n == 0) return(object)

    if (!is.null(names(object))) {
      if (is.numeric(MPs)) {
        idx <- as.integer(MPs)
        idx <- idx[idx %in% seq_len(n)]
        return(object[idx])
      }
      if (is.character(MPs) && any(MPs %in% names(object))) {
        MPs <- MPs[MPs %in% names(object)]
        return(object[MPs])
      }
    }

    for (i in seq_len(n)) {
      el <- object[[i]]
      if (!is.null(el))
        object[[i]] <- Recall(el, MPs, debug)
    }
    return(object)
  }

  if (is.array(object)) {
    dnames <- dimnames(object)
    if (!is.null(dnames) && "MP" %in% names(dnames))
      object <- .ArraySubsetMP(object, MPs)
    return(object)
  }
  
  if (is.character(object) && !is.null(MPs)) {
    ind <- object %in% MPs
    if (any(ind))
      return(object[ind])
    return(object)
  }
  
  
  object
}

.ArraySubsetMP <- function(array, MPs=NULL) {
  
  if (is.null(MPs)) return(array)
  
  DN <- dimnames(array)
  if (is.null(DN)) return(array)
  
  MPInd <- match("MP", names(DN))
  if (is.na(MPInd))
    cli::cli_abort("`MP` dimension not found in this array", .internal = TRUE)
  
  
  MPNames <- DN[[MPInd]]
  
  if (is.numeric(MPs)) {
    MPVals <- as.integer(MPs)
  } else if (is.character(MPs)) {
    MPVals <- match(MPs, MPNames)
    if (any(is.na(MPVals))) {
      bad <- MPs[is.na(MPVals)]
      cli::cli_abort("MP(s) {.val {bad}} not found in this array")
    }
  } else {
    cli::cli_abort("`MPs` must be numeric or character, not {.cls {class(MPs)}}")
  }
  
 
  MPVals <- MPVals[MPVals %in% seq_along(MPNames)]
  sel <- seq_along(MPNames) %in% MPVals

  if (all(sel)) return(array)
  do.call(`[`, c(list(array), .MakeDimIndex(sel, array, MPInd),
                 list(drop = FALSE)))

}

.SubsetFleet <- function(object, Fleets=NULL, debug = FALSE) {
  
  if (debug) cli::cli_alert('Class {.val {class(object)}}')
  
  if (isS4(object)) {
    if (debug) cli::cli_alert("S4 Object")
    slots <- setdiff(slotNames(object), 'Misc')
    for (s in slots) {
      if (debug) cli::cli_alert("Slot {.val {s}}")
      val <- slot(object, s)
      if (!is.null(val))
        slot(object, s) <- Recall(val, Fleets, debug)
    }
    return(.SubsetMiscEntries(object, .MiscByFleet, .SubsetFleet, Fleets))
  }
  
  if (is.list(object)) {
    n <- length(object)
    if (n == 0) return(object)
    
    if (!is.null(names(object)) && any(Fleets %in% names(object))) {
      Fleets <- Fleets[Fleets %in% names(object)]
      return(object[Fleets])
    }
    
    for (i in seq_len(n)) {
      el <- object[[i]]
      if (!is.null(el))
        object[[i]] <- Recall(el, Fleets, debug)
    }
    return(object)
  }
  
  if (is.array(object)) {
    dnames <- dimnames(object)
    if (!is.null(dnames) && "Fleet" %in% names(dnames))
      object <- .ArraySubsetFleet(object, Fleets)
    return(object)
  }
  
  if (is.character(object) && !is.null(Fleets)) {
    ind <- object %in% Fleets
    if (any(ind))
      return(object[ind])
    return(object)
  }
    
  
  object
}

.ArraySubsetFleet <- function(array, Fleets=NULL) {
  
  if (is.null(Fleets)) return(array)
  
  DN <- dimnames(array)
  if (is.null(DN)) return(array)
  
  FleetInd <- match("Fleet", names(DN))
  
  if (is.na(FleetInd)) 
    cli::cli_abort("`Fleet` dimension not found in this array", .internal = TRUE)
  
  FleetNames <- DN[[FleetInd]]
  
  if (is.numeric(Fleets)) {
    FleetVals <- as.integer(Fleets)
  } else if (is.character(Fleets)) {
    FleetVals <- match(Fleets, FleetNames)
    if (any(is.na(FleetVals))) 
      FleetVals <- FleetVals[!is.na(FleetVals)]
  } else {
    cli::cli_abort("`Fleets` must be numeric or character, not {.cls {class(Fleets)}}")
  }
  

  FleetVals <- FleetVals[FleetVals %in% seq_along(FleetNames)]
  sel <- seq_along(FleetNames) %in% FleetVals

  if (all(sel)) return(array)
  do.call(`[`, c(list(array), .MakeDimIndex(sel, array, FleetInd),
                 list(drop = FALSE)))

}

.SubsetStock <- function(object, Stocks=NULL, debug=FALSE) {
  
  if (debug) cli::cli_alert('Class {.val {class(object)}}')
  
  if (isS4(object)) {
    if (debug) cli::cli_alert("S4 Object")
    slots <- slotNames(object)
    for (s in slots) {
      if (debug) cli::cli_alert("Slot {.val {s}}")
      val <- slot(object, s)
      if (!is.null(val))
        slot(object, s) <- Recall(val, Stocks, debug)
    }
    return(object)
  }
  
  if (is.list(object)) {
    n <- length(object)
    if (n == 0) return(object)
    
    if (!is.null(names(object)) && any(Stocks %in% names(object))) {
      Stocks <- Stocks[Stocks %in% names(object)]
      return(object[Stocks])
    }
    
    for (i in seq_len(n)) {
      el <- object[[i]]
      if (!is.null(el))
        object[[i]] <- Recall(el, Stocks, debug)
    }
    return(object)
  }
  
  if (is.array(object)) {
    dnames <- dimnames(object)
    if (!is.null(dnames) && "Stock" %in% names(dnames))
      object <- .ArraySubsetStock(object, Stocks)
    return(object)
  }
  
  if (is.character(object) && !is.null(Stocks)) {
    ind <- object %in% Stocks
    if (any(ind))
      return(object[ind])
    return(object)
  }
  
  object
}

.ArraySubsetStock <- function(array, Stocks=NULL) {
  
  if (is.null(Stocks)) return(array)
  
  DN <- dimnames(array)
  if (is.null(DN)) return(array)
  
  StockInd <- match("Stock", names(DN))
  if (is.na(StockInd))
    cli::cli_abort("`Stock` dimension not found in this array", .internal = TRUE)
  
  StockNames <- DN[[StockInd]]
  
  if (is.numeric(Stocks)) {
    StockVals <- as.integer(Stocks)
  } else if (is.character(Stocks)) {
    StockVals <- match(Stocks, StockNames)
    if (any(is.na(StockVals))) {
      bad <- Stocks[is.na(StockVals)]
      cli::cli_abort("Stock(s) {.val {bad}} not found in this array")
    }
  } else {
    cli::cli_abort("`Stocks` must be numeric or character, not {.cls {class(Stocks)}}")
  }
  
  StockVals <- StockVals[StockVals %in% seq_along(StockNames)]
  sel <- seq_along(StockNames) %in% StockVals

  if (all(sel)) return(array)
  do.call(`[`, c(list(array), .MakeDimIndex(sel, array, StockInd),
                 list(drop = FALSE)))
}
