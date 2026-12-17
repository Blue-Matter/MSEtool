#' Combine Multiple Operating Models into One
#'
#' Combine multiple [`om-class`] objects into a single unified operating model.
#' Each element of `OM_List` represents a distinct stock or stock complex
#' (e.g., sex-structured populations). The resulting object spans the full union
#' of historical and projection years across all inputs.
#'
#' @param OM_List Named list of [`om-class`] objects. All elements must share
#'   the same `nSim`, `Seasons`, and fleet names in identical order. See
#'   [FleetNames()].
#' @param Name `character(1)`. Name assigned to the combined OM.
#'   Default `"Combined OM"`
#' @param FillEffort List controlling effort forward-filling. See `Details`.
#' @param FillEfficiency List controlling efficiency forward-filling. See `Details`.
#' @param StandardizeEffort `logical(1)`. If `TRUE` (default), calls
#'   [StandardizeEffort()] after combining, which equalises effort across
#'   stocks for each fleet and back-calculates stock targeting weights.
#' @param record_assumption `logical(1)`. Passed to [StandardizeEffort()].
#'   Record the effort-standardization as an `"assumption"` in `OM@Log`?
#'   Default `TRUE`. Ignored if `StandardizeEffort = FALSE`.
#' @param silent `logical(1)`. If `TRUE`, suppresses informational messages. Default `FALSE`.
#'
#' @return An [`om-class`] object with:
#'   - `@Stock`: concatenation of all stocks across input OMs, in list order.
#'   - `@Fleet`: concatenation of all fleet lists across input OMs.
#'   - `@nYear`: length of the unified historical year range.
#'   - `@pYear`: number of projection years strictly after the latest
#'     historical year.
#'   - `@CurrentYear`: the latest historical year across all input OMs.
#'   - Administrative metadata (`Agency`, `Author`, `nSim`, `Seed`, etc.)
#'     copied from `OM_List[[1]]`.
#' 
#' @details
#' 
#' ## Processing steps
#'
#' 1. Validate that all OMs share `nSim`, `Seasons`, and fleet names.
#' 2. Standardize each OM via [PopulateOM()]. The values generated for a stock
#'    (e.g., recruitment deviations, parameters drawn from a range, and
#'    observation error) are the same as those of its own OM, unless an earlier
#'    OM in `OM_List` has the same `Seed`. They are then drawn with another
#'    seed, so the stocks are independent. Set a different `Seed` in each OM to
#'    keep the generated values of every OM.
#' 3. Construct unified historical and projection year ranges: historical years
#'    are the union across all OMs; projection years are those strictly greater
#'    than the maximum historical year.
#' 4. Extend every stock and fleet object to the unified year range.
#'    Missing early years are back-filled; missing later historical years are
#'    forward-filled using `FillEffort` and `FillEfficiency`.
#' 5. Concatenate stocks and fleets.
#' 6. Combine the stock complexes, `Data`, `Obs`, `Imp`, `Herm`, `CatchFrac`,
#'    `FleetAllocation`, `EffortAllocation`, `SeasonalAllocation` and
#'    `HistoricalWeight` of all OMs. Observation and implementation errors that
#'    were not supplied by the user are generated again for an OM that ends
#'    before the last projection year of the combined OM.
#'    `MPStartYear` and `InterimAdvice` are combined when `MPStartYear` is the
#'    same in all OMs.
#' 7. Optionally standardize effort across stocks,
#'    which populates `@StockTargeting`
#'
#' Correlated projection recruitment deviations are not generated here --
#' they are generated automatically (and lazily) the next time the combined
#' `OM` is populated, e.g. via [PopulateOM()] or [Simulate()]. See
#' [GenMultiStockRecDevs()] and `OM@Control$CorrelatedRecDevs`.
#'    
#' ## Fill Controls
#'
#' Both `FillEffort` and `FillEfficiency` accept:
#'
#' - `nYears` *(integer)*: Number of trailing historical years used to compute a reference mean,
#'   calculated separately for each season in a seasonal OM
#' - `SD` *(numeric)*: Lognormal standard deviation applied during stochastic filling  
#' - `Mean` *(numeric)*: Optional override (length 1 or `nSim`)  
#' - `Values` *(array)*: Optional `nSim x n_fill_years` matrix used directly  
#'
#' If `Values` is supplied, all other parameters are ignored.
#' 
#' ## Metadata
#'
#' The following slots are copied verbatim from `OM_List[[1]]`:
#' `Agency`, `Author`, `Email`, `Region`, `Latitude`, `Longitude`,
#' `Sponsor`, `nSim`, `Seasons`, `DataLag`, `Interval`, `nReps`,
#' `pStar`, `maxF`, `Seed`, `Control`, `RefSeason`, `RefEffortYears`. Ensure the first OM contains
#' the desired global configuration.
#' 
#' 
#' @seealso [GenMultiStockRecDevs()]
#'
#' @examples
#' \donttest{
#' om_a <- SingleStockOM
#' om_b <- SingleStockOM
#' Stock(om_b) <- ButterfishExStock
#' combined <- CombineOMs(
#'   OM_List = list(StockA = om_a, StockB = om_b),
#'   Name = "Combined OM",
#'   FillEffort = list(nYears = 5, SD = 0.05),
#'   FillEfficiency = list(nYears = 5, SD = 0.05)
#' )
#' }
#'
#' @export
CombineOMs <- function(
    OM_List,
    Name = "Combined OM",
    FillEffort = list(nYears = 3, SD = 0.1, Mean = NULL, Values = NULL),
    FillEfficiency = list(nYears = 3, SD = 0.1, Mean = NULL, Values = NULL),
    StandardizeEffort = TRUE,
    record_assumption = TRUE,
    silent = FALSE) {
  
  .ValidateOMList(OM_List)
  
  OM_List <- purrr::map(OM_List, UpdateObject) |>
    .UniqueSeeds() |>
    purrr::map(\(OM) PopulateOM(OM, silent = TRUE, standardize_effort = FALSE) |>
                 .FoldStockTargeting())
  
  yrs <- .GetUnifiedYears(OM_List)
  HistYears <- yrs$HistYears
  ProjYears <- yrs$ProjYears
  
  OM_Out <- .InitializeCombinedOM(OM_List[[1]], Name, HistYears, ProjYears)
  
  extended <- purrr::map(OM_List, \(OM) 
                         .OMExtend(OM, 
                                   HistYears = HistYears,
                                   ProjYears = ProjYears,
                                   FillEffort = FillEffort,
                                   FillEfficiency = FillEfficiency
                         )
  )
  
  OM_Out <- .CombineStocksFleets(OM_Out, extended)
  
  OM_List <- .UniqueComplexNames(OM_List)
  OM_Out <- OM_Out |>
    .CombineComplexes(OM_List) |>
    .CombineStocksData(OM_List) |>
    .CombineObsImp(OM_List) |>
    .CombineAllocations(OM_List) |>
    .CombineHerm(OM_List) |>
    .CombineInterimAdvice(OM_List) |>
    .CombineSeeds(OM_List) |>
    .DropDefaultComplexes()

  if (StandardizeEffort)
    OM_Out <- StandardizeEffort(OM_Out, populate = FALSE, record_assumption = record_assumption)
  
  OM_Out
  
}


# stocks and complexes with the seed of one in an earlier OM would have the same
# random draws, so they are given another seed
.UniqueSeeds <- function(OM_List) {
  Records <- c('Stock', 'Complex')
  Used    <- NULL
  Keys    <- \(OM) unlist(lapply(Records, \(nm)
    vapply(OM@Misc$Seeds[[nm]], \(x) paste(nm, x[['Seed']], x[['Index']]), character(1))), use.names = FALSE)

  for (i in seq_along(OM_List)) {
    OM <- .PopulateComplexes(OM_List[[i]])
    OM <- .RecordSeeds(OM, OM@Misc$PopulatedSeed %||% OM@Seed %||% 101)
    if (any(Keys(OM) %in% Used)) {
      New <- OM
      n   <- i
      while (any(Keys(New) %in% Used)) {
        for (nm in Records)
          New@Misc$Seeds[[nm]] <- lapply(OM@Misc$Seeds[[nm]], \(x) {
            x[['Seed']] <- .SeedInt(x[['Seed']], 'CombineOMs', n)
            x
          })
        n <- n + 1
      }
      OM <- if (is.null(OM@Misc$PopulatedSeed)) New else .DrawAgain(New)
    }
    Used <- c(Used, Keys(OM))
    OM_List[[i]] <- OM
  }
  OM_List
}

# a populated OM with the generated values and ranges as they were before population
.DrawAgain <- function(OM) {
  OM@Fleet <- .DropCalcFleetWeights(OM)
  OM <- .DropObsImpDraws(OM)
  for (sl in c('Stock', 'Fleet'))
    slot(OM, sl) <- .RestoreRanges(slot(OM, sl))
  attributes(OM)$digest <- NULL
  OM
}

# fleet weights-at-age equal to those calculated by Populate()
.DropCalcFleetWeights <- function(OM) {
  FleetList <- OM@Fleet
  Slots     <- c('WeightFleetSelected', 'WeightFleetRetained')
  for (st in seq_along(FleetList)) {
    Stock <- OM@Stock[[st]]
    for (fl in seq_along(FleetList[[st]])) {
      Fleet <- FleetList[[st]][[fl]]
      for (sl in Slots) slot(Fleet, sl) <- NULL
      Calc <- .FillFleetWeights(Fleet, Stock@Length, Stock@Weight)
      for (sl in Slots)
        if (isTRUE(all.equal(ReduceDims(slot(Calc, sl), IncYear = TRUE),
                             ReduceDims(slot(FleetList[[st]][[fl]], sl), IncYear = TRUE))))
          slot(FleetList[[st]][[fl]], sl) <- NULL
    }
  }
  FleetList
}

.CombineSeeds <- function(OM, OM_List) {
  for (nm in c('Stock', 'Complex'))
    OM@Misc$Seeds[[nm]] <- purrr::map(OM_List, \(x) x@Misc$Seeds[[nm]]) |> unname() |> purrr::list_flatten()
  OM@Misc$Seeds$Fleet    <- OM_List[[1]]@Misc$Seeds$Fleet
  OM@Misc$PopulatedSeed <- OM_List[[1]]@Misc$PopulatedSeed
  OM
}

# complex names used by more than one OM are prefixed with the name of the OM
.UniqueComplexNames <- function(OM_List) {
  Names   <- unlist(purrr::map(OM_List, \(x) names(x@Complexes)), use.names = FALSE)
  Repeats <- unique(Names[duplicated(Names)])
  if (!length(Repeats)) return(OM_List)
  Labels  <- names(OM_List) %||% paste('OM', seq_along(OM_List))

  purrr::map2(OM_List, Labels, \(x, Label) {
    Lookup <- stats::setNames(Repeats, paste(Label, Repeats))
    for (sl in c('Complexes', 'Data', 'Obs', 'Imp'))
      slot(x, sl) <- .RenameRecursive(slot(x, sl), Lookup, 'Complex')
    x@Misc$Seeds$Complex <- .RenameRecursive(x@Misc$Seeds$Complex, Lookup, 'Complex')
    if (!is.null(x@InterimAdvice$Complex))
      x@InterimAdvice$Complex <- .RenameMatched(as.character(x@InterimAdvice$Complex), Lookup)
    x
  })
}

# stock indices continue across OMs
.CombineComplexes <- function(OM, OM_List) {
  Offset <- cumsum(c(0, purrr::map_int(OM_List, nStock)))
  OM@Complexes <- purrr::map(seq_along(OM_List), \(i)
    purrr::map(OM_List[[i]]@Complexes, \(Stocks) as.integer(Stocks + Offset[i]))) |>
    purrr::list_flatten()
  OM
}

# not set when every stock is its own complex, as these are made by Populate()
.DropDefaultComplexes <- function(OM) {
  if (identical(OM@Complexes, as.list(stats::setNames(seq_len(nStock(OM)), StockNames(OM)))))
    OM@Complexes <- NULL
  OM
}

.CombineStocksData <- function(OM, OM_List) {
  HistYears <- Years(OM, 'H')
  HasData   <- purrr::map_lgl(OM_List, \(x) length(purrr::compact(x@Data)) > 0)
  if (!any(HasData)) return(OM)
  
  # an empty object for complexes with no real data
  Data <- .CombineByComplex(OM_List, 'Data')
  OM@Data <- purrr::map(Data, \(Data) {
    Data <- Extend(Data %||% new('data'), 
                   Years     = HistYears,       
                   default   = NA, 
                   backfill  = TRUE, 
                   skip_data = FALSE)
    Data@Years  <- HistYears
    Data@YearLH <- floor(max(HistYears))
    Data
  })
  names(OM@Data) <- names(OM@Complexes)
  OM
}

# elements of a list slot in the order of the combined OM; NULL where not set
.CombineByComplex <- function(OM_List, sl) {
  purrr::map(OM_List, \(x) {
    n <- if (sl == 'CatchFrac') nStock(x) else length(x@Complexes)
    Values <- slot(x, sl)
    purrr::map(seq_len(n), \(i) if (length(Values) >= i) Values[[i]])
  }) |>
    unname() |>
    purrr::list_flatten()
}

.CombineAllocations <- function(OM, OM_List) {
  OM_List <- purrr::map(OM_List, .RenameAllocationSlots)
  for (sl in c('CatchFrac', 'FleetAllocation', 'EffortAllocation', 'SeasonalAllocation', 'HistoricalWeight')) {
    Values <- .CombineByComplex(OM_List, sl)
    if (all(purrr::map_lgl(Values, is.null))) next
    names(Values) <- if (sl == 'CatchFrac') StockNames(OM) else names(OM@Complexes)
    slot(OM, sl) <- Values
  }
  OM
}

# values of the deprecated slots moved to the current ones
.RenameAllocationSlots <- function(OM) {
  if (!length(OM@FleetAllocation)) OM@FleetAllocation <- OM@Allocation
  if (!length(OM@EffortAllocation)) OM@EffortAllocation <- OM@EFactor
  OM@Allocation <- OM@EFactor <- NULL
  OM
}

.CombineHerm <- function(OM, OM_List) {
  HistYears <- Years(OM, 'H')
  OM@Herm <- purrr::map(OM_List, \(x)
    purrr::map(.NameHermStocks(x@Herm, StockNames(x)), \(h)
      Extend(h, Years = HistYears, backfill = TRUE))) |>
    unname() |>
    purrr::list_flatten()
  OM
}

.CombineInterimAdvice <- function(OM, OM_List) {
  Start <- unique(purrr::map(OM_List, \(x) as.numeric(x@MPStartYear)))
  if (length(Start) > 1) {
    cli::cli_warn(c(
      "!" = "The OMs have different {.field MPStartYear}; {.field MPStartYear} and {.field InterimAdvice} are not set in the combined OM.",
      "i" = "Set them with {.code MPStartYear(OM) <- } and {.code InterimAdvice(OM) <- }."
    ))
    return(OM)
  }
  OM@MPStartYear <- OM_List[[1]]@MPStartYear

  LastYear <- OM@CurrentYear
  Advice <- purrr::map(OM_List, \(x) {
    IA <- x@InterimAdvice
    if (is.null(IA)) return(NULL)
    if (is.null(IA$Complex)) IA$Complex <- names(x@Complexes)[1]
    IA[floor(IA$Year) > LastYear, , drop = FALSE]
  }) |>
    purrr::compact()
  if (length(Advice)) OM@InterimAdvice <- as.data.frame(dplyr::bind_rows(Advice))
  OM
}

# Obs and Imp by complex. Generated errors are drawn again if the combined OM has
# later years; otherwise they are kept, and user values are extended
.CombineObsImp <- function(OM, OM_List) {
  AllYears <- Years(OM)
  OM_List  <- purrr::map(OM_List, \(x) if (max(Years(x)) < max(AllYears)) .DropObsImpDraws(x) else x)
  for (sl in c('Obs', 'Imp')) {
    Values <- purrr::map(OM_List, \(x) {
      HistYears <- Years(x, 'H')
      purrr::map(slot(x, sl), \(Fleets) purrr::map(Fleets, \(el)
        Extend(.DropDefaultYears(el, HistYears), Years = AllYears, backfill = TRUE)))
    }) |>
      unname() |>
      purrr::list_flatten()
    names(Values) <- names(OM@Complexes)
    slot(OM, sl) <- Values
  }
  OM
}

.DropObsImpDraws <- function(OM) {
  OM@Obs <- .MapObs(OM@Obs, \(x) .RestoreRanges(.DropGeneratedObs(x)))
  OM@Imp <- purrr::map(OM@Imp, \(Fleets) purrr::map(Fleets, \(x) .RestoreRanges(.DropGeneratedImp(x))))
  OM
}

# `fun` applied to each obs component with populated values. Values by area are kept
# unless `fun` gives the same for every area
.MapObs <- function(object, fun) {
  if (is.list(object)) {
    object[] <- lapply(object, .MapObs, fun)
    return(object)
  }
  if (inherits(object, 'obs')) {
    for (sl in setdiff(slotNames(object), c('Name', 'Misc')))
      slot(object, sl) <- .MapObs(slot(object, sl), fun)
    return(object)
  }
  if (!inherits(object, names(.ObsUserSlots))) return(object)
  if (length(object@Misc$Area)) {
    ByArea <- lapply(seq_along(object@Misc$Area), \(a) fun(.ObsAreaSlice(object, a)))
    Values <- lapply(ByArea, \(x) {
      x@Misc <- list()
      x
    })
    if (!all(vapply(Values, identical, logical(1), Values[[1]]))) return(object)
    Out <- ByArea[[1]]
    Out@ByArea <- TRUE
    return(Out)
  }
  if (is.null(object@Misc$Filled)) return(object)
  fun(object)
}

.DropGeneratedObs <- function(object) {
  object <- .RecordUserSupplied(object)
  if (methods::.hasSlot(object, 'Error') && !.UserSupplied(object, 'Error')) object@Error <- NULL
  object
}

# `Years` set by Populate() to all historical years of the OM
.DropDefaultYears <- function(object, HistYears) {
  .MapObs(object, \(x) {
    if (methods::.hasSlot(x, 'Years') && identical(as.numeric(x@Years), as.numeric(HistYears))) x@Years <- NULL
    x
  })
}

.DropGeneratedImp <- function(object) {
  for (sl in names(object@Misc$Filled)) {
    Record <- object@Misc$Filled[[sl]]
    if (!Record$UserError && !.ValuesEdited(slot(object, sl)@Error, Record$Error))
      slot(object, sl)@Error <- NULL
  }
  object
}

.ValidateOMList <- function(OM_List) {
  
  if (!all(purrr::map_lgl(OM_List, inherits, "om"))) {
    cli::cli_abort("`OM_List` must contain only `om` objects")
  }
  
  nSimList <- purrr::map_int(OM_List, nSim)
  if (!all(nSimList == nSimList[1])) {
    cli::cli_abort("All OMs must have identical `nSim`")
  }
  
  SeasonsList <- purrr::map_int(OM_List, Seasons)
  if (!all(SeasonsList == SeasonsList[1])) {
    cli::cli_abort("All OMs must have identical `Seasons`")
  }
  
  Names <- unlist(purrr::map(OM_List, StockNames), use.names = FALSE)
  if (anyDuplicated(Names))
    cli::cli_abort(c(
      "x" = "Stock names must be different in all OMs.",
      "i" = "Repeated: {.val {unique(Names[duplicated(Names)])}}. See {.fn Rename}."
    ))
  
  .ValidateFleetNames(purrr::map(OM_List, FleetNames))
}
  
.ValidateFleetNames <- function(x, label='FleetNames') {
  if (length(x) < 2) return(invisible(TRUE))
  ref <- x[[1]]
  ref_name <- names(x)[1]
  for (i in 2:length(x)) {
    if (!identical(ref, x[[i]])) {
      cli::cli_abort(c(
        'x' = 'All elements of `{label}` must be identical.',
        'i' = 'Element {.val {ref_name}} : {.val {ref}}',
        'i' = 'Element {.val {names(x)[i]}}: {.val {x[[i]]}}'
      ))
    }
  }
  invisible(TRUE)
}

.GetUnifiedYears <- function(OM_List) {
  
  HistYears <- purrr::map(OM_List, Years, "H") |>
    unlist() |> unique() |> sort()
  
  ProjYears <- purrr::map(OM_List, Years, "P") |>
    unlist() |> unique() |> sort()
  
  ProjYears <- ProjYears[ProjYears > max(HistYears)]
  
  list(HistYears = HistYears, ProjYears = ProjYears)
}

.InitializeCombinedOM <- function(RefOM, Name, HistYears, ProjYears) {
  
  OM_Out <- OM(Name = Name)
  
  copy_slots <- c(
    "Agency", "Author", "Email", "Region", "Latitude", "Longitude",
    "Sponsor", "nSim", "Seasons", "DataLag", "Interval", "nReps",
    "pStar", "maxF", "Seed", "Control", "RefSeason", "RefEffortYears"
  )
  
  OM_Out <- .CopySlots(RefOM, OM_Out, copy_slots)
  
  .SetYearCounts(OM_Out, HistYears, ProjYears)
}

# calendar-year counts of an `om` or `stock` from its time steps
.SetYearCounts <- function(object, HistYears, ProjYears) {
  Seasons <- max(1, object@Seasons)
  object@CurrentYear <- floor(max(HistYears))
  object@nYear <- length(HistYears) / Seasons
  object@pYear <- length(ProjYears) / Seasons
  object
}

.OMExtend <- function(OM, HistYears, ProjYears, FillEffort, FillEfficiency) {
  .SetSeed(paste(OM@Seed %||% 101, 'Extend', paste(StockNames(OM), collapse = '/')))
  OM <- .SetYearCounts(OM, HistYears, ProjYears)
  
  OM@Stock <- purrr::map(OM@Stock, .ExtendStockYears,
                         HistYears = HistYears,
                         ProjYears = ProjYears)
  
  OM@Fleet <- purrr::map(
    OM@Fleet,
    ~ purrr::map(
      .x,
      .ExtendFleetYears,
      HistYears = HistYears,
      ProjYears = ProjYears,
      nSim = nSim(OM),
      FillEffort = FillEffort,
      FillEfficiency = FillEfficiency
    )
  )
  
  OM
}

.CombineStocksFleets <- function(OM_Out, OM_List) {
  
  
  StockList <- purrr::map(OM_List, \(OM) Stock(OM))
  names(StockList) <- NULL
  OM_Out@Stock <- purrr::list_flatten(StockList)
  
  FleetList <- purrr::map(OM_List, \(OM) Fleet(OM))
  names(FleetList) <- NULL
  OM_Out@Fleet <- purrr::list_flatten(FleetList)
  OM_Out
}

.ExtendFleetYears <- function(Fleet, HistYears, ProjYears, nSim, FillEffort, FillEfficiency) {
  
  Seasons <- max(1, Fleet@Seasons)
  Fleet@Effort@Effort <- .ForwardFillArray(Fleet@Effort@Effort, HistYears, FillEffort, nSim, Seasons)
  Fleet@Effort@Effort <- Extend(Fleet@Effort@Effort, Years = HistYears, backfill = TRUE, default = 0)
  
  Fleet@Effort@Distribution <- Extend(Fleet@Effort@Distribution, Years = HistYears, backfill = TRUE) |>
    ReduceDims(IncYear = TRUE)
  
  Fleet@Catchability@Efficiency <- .ForwardFillArray(Fleet@Catchability@Efficiency, HistYears, FillEfficiency, nSim, Seasons)
  Fleet@Catchability@Efficiency <- Extend(Fleet@Catchability@Efficiency, Years = HistYears, backfill = TRUE)
  
  Fleet@Effort@Targeting <- Extend(Fleet@Effort@Targeting,
                                   Years = HistYears, backfill = TRUE) |>
    ReduceDims(IncYear = TRUE)

  Fleet@Effort@ReleaseValue <- Extend(.EffortReleaseValue(Fleet@Effort),
                                      Years = HistYears, backfill = TRUE) |>
    ReduceDims(IncYear = TRUE)

  Fleet@Effort@StockTargetingLambda <- Extend(Fleet@Effort@StockTargetingLambda,
                                              Years = HistYears, backfill = TRUE) |>
    ReduceDims(IncYear = TRUE)
  
  Fleet@Selectivity <- Extend(Fleet@Selectivity, Years=HistYears, backfill=TRUE)
  Fleet@Retention <- Extend(Fleet@Retention, Years=HistYears, backfill=TRUE)
  Fleet@DiscardMortality <- Extend(Fleet@DiscardMortality, Years=HistYears, backfill=TRUE)
  Fleet@Closure <- Extend(Fleet@Closure, Years=HistYears, backfill=TRUE) |>
    ReduceDims(IncYear=TRUE)
  
  Fleet@WeightFleetRetained <- Extend(Fleet@WeightFleetRetained, Years=HistYears, backfill=TRUE) |>
    ReduceDims(IncYear=TRUE)
  Fleet@WeightFleetSelected <- Extend(Fleet@WeightFleetSelected, Years=HistYears, backfill=TRUE) |>
    ReduceDims(IncYear=TRUE)

  Fleet
}

.ExtendStockYears <- function(Stock, HistYears, ProjYears) {
  
  slots <- c("Length", "Weight", "NaturalMortality", "Maturity", "Fecundity", "Spatial")
  
  for (nm in slots) {
    slot(Stock, nm) <- Extend(slot(Stock, nm), Years = HistYears, backfill = TRUE) |>
      ReduceDims(IncYear = TRUE)
  }
  
  Stock <- .ExtendSRRYears(Stock, HistYears, ProjYears)
  if (!is.null(Stock@ProcessError@NDevHist)) {
    Stock@ProcessError@NDevHist <- ExtendYears(Stock@ProcessError@NDevHist, Years = HistYears,
                                               default = 1, backfill = TRUE)
    Stock@ProcessError@NDevProj <- NULL
  }
  
  Stock@Years <- c(HistYears, ProjYears)
  .SetYearCounts(Stock, HistYears, ProjYears)
}

.ExtendSRRYears <- function(Stock, HistYears, ProjYears) {
  
  Stock@SRR@Pars <- purrr::map(Stock@SRR@Pars, ~ Extend(.x, 
                                                        Years = HistYears, 
                                                        backfill = TRUE) |>
                                 ReduceDims(IncYear=TRUE))
  
  for (nm in c("R0", "SD", "AC")) {
    slot(Stock@SRR, nm) <- Extend(slot(Stock@SRR, nm), 
                                  Years = HistYears, 
                                  backfill = TRUE) |>
      ReduceDims(IncYear=TRUE)
  }
  
  RecDevHist <- Stock@SRR@RecDevHist
  stock_years <- dimnames(RecDevHist)[["Year"]]
  
  back_years <- HistYears[HistYears < min(stock_years)]
  forward_years <- HistYears[HistYears > max(stock_years)]
  
  # Backfill
  if (length(back_years)) {
    RecDevHist <- Extend(RecDevHist, 
                         Years = back_years,
                         backfill = TRUE, 
                         default = 1)
  }
  
  # Forward fill
  if (length(forward_years)) {
    
    RecDevHist <- .SimulateRecDevAR1(
      RecDevHist = RecDevHist,
      forward_years = forward_years,
      HistYears = HistYears,
      Stock = Stock
    )
  }
  
  Stock@SRR@RecDevHist <- RecDevHist
  Stock@SRR@RecDevProj <- NULL
  Stock@Misc$InitYear <- min(Stock@Years)
  
  Stock
}

.SimulateRecDevAR1 <- function(RecDevHist, forward_years, HistYears, Stock) {
  
  n_forward <- length(forward_years)
  nSim <- Stock@nSim
  
  years_ind <- match(forward_years, HistYears)
  
  sd <- Stock@SRR@SD[,1, drop=FALSE] |>
    DropDimension("Year") |>
    as.numeric()
  
  ac <- Stock@SRR@AC[,1, drop=FALSE] |>
    DropDimension("Year") |>
    as.numeric()
  
  sd <- rep(sd, nSim)[seq_len(nSim)]
  ac <- rep(ac, nSim)[seq_len(nSim)]
  
  ac[!is.finite(ac)] <- 0
  
  mu <- -0.5 * sd^2 * (1 - ac) / sqrt(1 - ac^2)
  
  lower <- mu - Stock@SRR@TruncSD * sd
  upper <- mu + Stock@SRR@TruncSD * sd
  
  RecDevHist <- Extend(RecDevHist, nSim = nSim, Years=forward_years, default=NA)
  
  # one deviation per calendar year, shared by its seasonal time steps (as in
  # GenRecDevs()), so `sd` and `ac` are annual
  blk <- .RecDevYearBlocks(forward_years)
  nBlk <- max(blk)
  logrecdev <- matrix(
    .SimDraws(\(i, n) .Rtnorm(n, mu = mu[i], sigma = sd[i], lower = lower[i], upper = upper[i]),
              nSim, nBlk),
    nrow = nSim, ncol = nBlk
  )

  # seasons with no recruitment have deviations of 0
  Seasons  <- max(1, Stock@Seasons)
  Season   <- (seq_along(HistYears) - 1) %% Seasons + 1
  known    <- seq_len(years_ind[1] - 1)
  LastYear <- .CollapseRecDevBlocks(RecDevHist[, known, drop = FALSE], .RecDevYearBlocks(HistYears[known]))

  # Apply AR1 structure
  for (i in seq_len(nSim)) {
    Recruits <- vapply(seq_len(Seasons), \(p) any(RecDevHist[i, known[Season[known] == p]] > 0), logical(1))
    prev <- log(LastYear[i, ncol(LastYear)])
    if (is.na(prev)) prev <- lower[i]
    for (b in seq_len(nBlk)) {
      prev <- ac[i] * max(prev, lower[i]) + logrecdev[i, b] * sqrt(1 - ac[i]^2)
      ind  <- years_ind[blk == b]
      RecDevHist[i, ind] <- exp(prev) * Recruits[Season[ind]]
    }
  }

  RecDevHist
}

.ForwardFillArray <- function(array, HistYears, FillList, nSim, Seasons = 1) {
  
  array_years <- as.numeric(dimnames(array)[["Year"]])
  fill_years <- HistYears[HistYears > max(array_years)]
  n_fill <- length(fill_years)
  
  if (!n_fill) return(array)
  
  array <- Extend(array, nSim = nSim)
  
  Values <- FillList$Values
  
  if (is.null(Values)) {
    
    Mean <- FillList$Mean
    SD <- FillList$SD
    
    if (is.null(Mean)) {
      # mean of each season over the last `nYears` calendar years
      ref    <- utils::tail(array_years, FillList$nYears * Seasons)
      Season <- \(Years) (match(Years, c(array_years, fill_years)) - 1) %% Seasons + 1
      Mean   <- vapply(seq_len(Seasons), \(s)
        apply(Subset(array, Years = ref[Season(ref) == s]), "Sim", mean), numeric(nSim)) |>
        matrix(nrow = nSim)
      Mean   <- Mean[, Season(fill_years), drop = FALSE]
    } else {
      Mean <- matrix(rep_len(as.numeric(Mean), nSim), nSim, n_fill)
    }
    
    SD <- rep_len(as.numeric(SD), nSim)
    mu <- log(Mean) - 0.5 * SD^2
    Values <- array(
      exp(.SimDraws(\(i, n) stats::rnorm(n, mu[i, ], SD[i]), nSim, n_fill)),
      dim = c(nSim, n_fill)
    )
  }
  
  .ValidateFillValues(Values, nSim, n_fill)
  
  dimnames(Values) <- list(Sim = seq_len(nSim), Year = fill_years)
  
  abind::abind(array, Values, use.dnns = TRUE)
}

.ValidateFillValues <- function(Values, nSim, nFill) {
  dd <- dim(Values)
  if (is.null(dd) || dd[1] != nSim || dd[2] != nFill) {
    cli::cli_abort("Fill values must have dimensions `nSim x n_fill_years`")
  }
}
