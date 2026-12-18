#' Add a Fleet to an Operating Model
#'
#' Adds a new fleet to an [om-class] object, appending a 
#' [fleet-class], an [obs-class], and an [imp-class] object for every 
#' stock in the OM.
#'
#' @param OM An object of class `om`.
#' @param FleetName A length-1 character string giving the name of the new
#'   fleet. Must not already exist in `OM`.
#' @param Fleet Optional. A [fleet-class] object used for every stock, or a
#'   list of them with one for each stock, in order or named by stock. A list
#'   is needed when the fleet has schedules at age and the stocks have
#'   different age classes. The `Name` is set to `FleetName`. If `NULL`
#'   (default), the new fleet has no effort and zero selectivity.
#' @param Obs Optional. An [obs-class] object. If `NULL` (default), an
#'   empty `obs` object is created with `Name = FleetName`.
#' @param Imp Optional. An [imp-class] object. If `NULL` (default), an
#'   empty `imp` object is created with `Name = FleetName`
#' @return The `om` object with the new fleet appended to `OM@Fleet`,
#'   `OM@Obs`, and `OM@Imp` for every stock, and an `NA` column for the new
#'   fleet in the `Effort`, `Landings`, and `Discards` series of `OM@Data`.
#'   The new fleet has a share of 0 in `CatchFrac`, `FleetAllocation` and
#'   `EffortAllocation` where they are set, and equal shares by season in
#'   `SeasonalAllocation`. Where `InterimAdvice` lists every fleet, rows with a
#'   `Mean` of 0 are added for the new fleet. A survey that has the name of the
#'   new fleet is renamed with a `" Survey"` or `" CPUE"` suffix, with a message.
#' @examples
#' \donttest{
#' OM <- SingleStockOM
#' FleetNames(OM)
#' OM2 <- AddFleet(OM, 'DummyFleet')
#' FleetNames(OM2)
#' }
#'
#' @export
AddFleet <- function(OM, FleetName, Fleet=NULL, Obs=NULL, Imp=NULL) {
  
  .CheckClass(OM)
  OM <- Populate(OM, silent=TRUE)
  .CheckClass(FleetName, 'character', 'FleetName')
  
  if (length(FleetName)!=1)
    cli::cli_abort('`FleetName` must be length 1')
  
  exists <- FleetName %in% FleetNames(OM)
  
  if (any(exists))
    cli::cli_abort(c('x'='FleetName {.val {FleetName}} already exists in this OM object'))
  
  OM <- .RenameSurveysLikeFleets(OM, FleetName, caller = 'AddFleet')

  # Add Fleet
  nFleetOM <- nFleet(OM)
  NewFleets <- .NewFleetByStock(Fleet, OM, FleetName)
  for (st in seq_along(OM@Fleet))
    OM@Fleet[[st]][[FleetName]] <- NewFleets[[st]]
  
  Interim <- .AddFleetInterim(OM@InterimAdvice, FleetName)
  OM <- .AddFleetAllocation(OM, FleetName, warn = !is.null(Fleet),
                            Interim = !identical(Interim, OM@InterimAdvice))
  OM@InterimAdvice <- Interim
  
  # Add Obs
  if (is.null(Obs))
    Obs <- Obs(Name=FleetName) # empty `obs-class` object
  
  .CheckClass(Obs, 'obs', 'Obs') 
  
  newObs <- list(Obs)
  names(newObs) <- FleetName
  # fleets come before surveys
  OM@Obs <- purrr::map(OM@Obs, \(ObsList)
                       append(ObsList, newObs, after = nFleetOM))
  
  # Add Imp
  if (is.null(Imp))
    Imp <- Imp(Name=FleetName) # empty `imp-class` object
  
  .CheckClass(Imp, 'imp', 'Imp') 
  
  newImp <- list(Imp)
  names(newImp) <- FleetName
  OM@Imp <- purrr::map(OM@Imp, \(ImpList)
                       c(ImpList, newImp))

  if (length(OM@Data))
    OM@Data <- purrr::map(OM@Data, \(Data)
                        if (isS4(Data)) .ApplyDataByArea(Data, c("Effort", "Landings", "Discards"),
                                                         \(D) .AddFleetData(D, FleetName)) else Data)

  OM
}

# the new fleet of each stock
.NewFleetByStock <- function(Fleet, OM, FleetName) {
  Stocks <- StockNames(OM)
  if (is.null(Fleet))
    Fleet <- Fleet(Name = FleetName) # empty `fleet-class` object
  if (inherits(Fleet, 'fleet'))
    Fleet <- MakeNamedList(Stocks, Fleet)

  .CheckClass(Fleet, c('fleet', 'list'), 'Fleet')
  if (length(Fleet) != length(Stocks))
    cli::cli_abort(c("x" = "{.arg Fleet} has {length(Fleet)} element{?s}; a list needs one {.cls fleet} for each stock ({length(Stocks)})."))
  if (!is.null(names(Fleet))) {
    if (!setequal(names(Fleet), Stocks))
      cli::cli_abort(c("x" = "The names of {.arg Fleet} must be the stock names.",
                       "i" = "Stocks: {.val {Stocks}}; names: {.val {names(Fleet)}}."))
    Fleet <- Fleet[Stocks]
  }

  lapply(seq_along(Stocks), \(st) {
    .CheckClass(Fleet[[st]], 'fleet', 'Fleet')
    New <- Fleet[[st]] |> .AddDummyEffort(OM, st) |> .AddDummySelectivity(OM, st)
    New@Name <- FleetName
    New
  })
}

# zero share for the new fleet in each allocation that is set
.AddFleetAllocation <- function(OM, FleetName, warn = FALSE, Interim = FALSE) {
  Fleets <- FleetNames(OM)
  Set    <- NULL
  for (sl in c('CatchFrac', 'FleetAllocation', 'Allocation', 'EffortAllocation', 'EFactor')) {
    Shares <- slot(OM, sl)
    if (!length(purrr::compact(Shares))) next
    Set <- c(Set, sl)
    slot(OM, sl) <- purrr::map(Shares, \(x) {
      if (is.null(x)) return(NULL)
      x <- cbind(x, 0)
      dimnames(x) <- list(Sim = seq_len(nrow(x)), Fleet = Fleets)
      x
    })
  }

  # equal shares by season
  OM@SeasonalAllocation <- purrr::map(OM@SeasonalAllocation, \(x) {
    if (is.null(x)) return(NULL)
    d <- dim(x)
    array(c(x, rep(1 / d[2], d[1] * d[2])), d + c(0, 0, 1),
          list(Sim = seq_len(d[1]), Season = seq_len(d[2]), Fleet = Fleets))
  })

  if (Interim) Set <- c(Set, 'InterimAdvice')
  if (warn && length(Set))
    cli::cli_warn(c(
      "!" = "Fleet {.val {FleetName}} has a share of 0 in {.field {Set}}.",
      "i" = "Set {.field {Set}} again to give the new fleet a share of the catch or effort."
    ))
  OM
}

# rows of 0 for the new fleet where every fleet is listed. A `Fleet = NA` total
# is allocated to the fleets not listed, so it needs no new row
.AddFleetInterim <- function(IA, FleetName) {
  if (is.null(IA$Fleet)) return(IA)
  Fleet <- as.character(IA$Fleet)
  Total <- is.na(Fleet) | !nzchar(Fleet)
  By    <- intersect(c('Complex', 'Stock', 'Type'), names(IA))
  Group <- do.call(paste, c(lapply(IA[By], as.character), list(floor(IA$Year), sep = "\r")))

  New <- lapply(split(seq_len(nrow(IA)), factor(Group, unique(Group))), \(Rows) {
    if (any(Total[Rows])) return(NULL)
    Rows[Fleet[Rows] == Fleet[Rows[1]]]
  }) |> unlist(use.names = FALSE)
  if (!length(New)) return(IA)

  Add <- IA[New, , drop = FALSE]
  Add$Mean <- 0
  for (col in intersect(c('CV', 'Max'), names(Add))) Add[[col]] <- NA_real_
  IA$Fleet  <- Fleet
  Add$Fleet <- FleetName
  IA <- rbind(IA, Add)
  rownames(IA) <- NULL
  IA
}

# NA column for the new fleet in each per-fleet data series
.AddFleetData <- function(Data, FleetName) {
  for (sl in c("Effort", "Landings", "Discards")) {
    obj <- slot(Data, sl)
    slot(Data, sl) <- if (is.list(obj)) lapply(obj, .AddFleetSeries, FleetName) else
      .AddFleetSeries(obj, FleetName)
  }
  Data
}

.AddFleetSeries <- function(obj, FleetName) {
  if (is.null(obj@Value)) return(obj)
  n <- ncol(obj@Value)
  Names <- obj@Name %||% colnames(obj@Value)
  for (vs in intersect(c("Value", "CV", "Ref", "RefCV"), methods::slotNames(obj))) {
    x <- slot(obj, vs)
    if (!.HasFleetColumns(x, n)) next
    dn <- dimnames(x)
    x <- cbind(x, NA)
    dimnames(x) <- list(dn[[1]], c(Names, FleetName))
    names(dimnames(x)) <- names(dn) %||% c("Year", "Fleet")
    slot(obj, vs) <- x
  }
  if (length(obj@Units) == n)
    obj@Units <- c(obj@Units, if (is.null(names(obj@Units))) NA_character_ else
      stats::setNames(NA_character_, FleetName))
  obj@Name <- c(Names, FleetName)
  obj
}

.AddDummyEffort <- function(Fleet, OM, st = 1) {
  if (!EmptyObject(Fleet@Effort))
    return(Fleet)
  
  if (!is.null(Fleet@Effort@Effort))
    return(Fleet)
  
  copy_fleet <- OM@Fleet[[st]][[1]]
  copy_fleet@Effort@Effort[] <- 0
  Fleet@Effort@Effort <- ReduceDims(copy_fleet@Effort@Effort)
  
  copy_fleet@Catchability@Efficiency[] <- 1
  Fleet@Catchability@Efficiency <- ReduceDims(copy_fleet@Catchability@Efficiency)
  
  Fleet
}

.AddDummySelectivity <- function(Fleet, OM, st = 1) {
  if (!EmptyObject(Fleet@Selectivity))
    return(Fleet)
  
  if (!is.null(Fleet@Selectivity@MeanAtAge))
    return(Fleet)
  
  copy_fleet <- OM@Fleet[[st]][[1]]
  copy_fleet@Selectivity@MeanAtAge[] <- 0
  Fleet@Selectivity@MeanAtAge <- ReduceDims(copy_fleet@Selectivity@MeanAtAge)

  Fleet
}
