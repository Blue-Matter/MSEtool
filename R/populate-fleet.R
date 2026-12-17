#' Populate a Fleet Object
#'
#' Populate a `Fleet` object by generating effort, catchability, selectivity,
#' retention, discard mortality, and spatial closures for a fleet.
#'
#' @param Fleet A [Fleet()] object to populate.
#' @param Stock A populated [Stock()] object.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param force Logical. If `TRUE`, force re-population even if digest indicates
#' the object is current.
#' @param WeightFallback Used internally.
#' @param ExtendedLength Used internally.
#' @param ExtendedWeight Used internally.
#' @param EffortSeed Seed for the effort draws. Default `NULL` derives it from
#'   `seed`.
#'
#' @details
#' `PopulateFleet()` performs the following steps:
#'
#' * Populates fleet effort for historical years.
#' * Populates fleet catchability for historical and projected years.
#' * Populates selectivity and retention objects.
#' * Populates discard mortality and spatial closures.
#' * Initializes `WeightFleetRetained` and `WeightFleetSelected` if not
#'   already defined, by weighting the stock's weight-at-length by
#'   selectivity-at-length (`WeightFleetSelected`) or by
#'   selectivity-at-length times retention-at-length (`WeightFleetRetained`)
#'   over the age-length distribution.
#'
#' @return
#' A populated [Fleet()] object.
#' 
#' @seealso [Populate()], [PopulateStock()]
#'
#' @examples
#' Stock <- PopulateStock(AlbacoreExStock, nYear = 40, pYear = 20, nSim = 10)
#' F_pop <- PopulateFleet(Fleet = AsympExFleet, Stock = Stock, seed = 123)
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Fleet Schedules](https://docs.openmse.com/tech-fleet-schedules.html)
PopulateFleet <- function(Fleet,
                          Stock,
                          seed = 103,
                          silent = FALSE,
                          force = FALSE,
                          WeightFallback = NULL,
                          ExtendedLength = NULL,
                          ExtendedWeight = NULL,
                          EffortSeed = NULL) {
  Ages <- Stock@Ages
  Length <- Stock@Length
  Weight <- Stock@Weight
  Maturity <- Stock@Maturity
  RelativeSize <- Stock@Spatial@RelativeSize
  
  Fleet@CurrentYear <- Stock@CurrentYear
  Fleet@nSim <- Stock@nSim
  Fleet@Years <- Stock@Years
  Fleet@nYear <- Stock@nYear
  Fleet@pYear <- Stock@pYear
  Fleet@Seasons <- Stock@Seasons
  
  Fleet@Years <- CalcYears(
    nYear = Stock@nYear,
    pYear = Stock@pYear,
    CurrentYear = Stock@CurrentYear,
    Seasons = Stock@Seasons
  )
  
  nSim <- Fleet@nSim
  Years <- .WithNHist(Fleet@Years, Stock@nYear * Stock@Seasons)
  HistYears <- Years(Fleet, "Historical")
  ProjYears <- Years[!Years %in% HistYears]
  nArea <- ncol(RelativeSize)
  
  argList <- .FleetArgList(Stock, seed)
  
  if (EmptyObject(Fleet)) return(Fleet)
  
  if (.CheckDigest(Fleet, argList) & !force) return(Fleet)
  
  .SetSeed(seed)
  
  nm <- cli::format_inline("Fleet {.val {Fleet@Name %||NA% 'Fleet'}} (stock {.val {Stock@Name %||NA% 'Stock'}})")
  .CheckInputs(Fleet, nm)
  .CheckSimsNotIncreased(Fleet, nSim, nm)

  Fleet@Effort <- .SafePopulate(\() PopulateEffort(
    Effort = Fleet@Effort,
    HistYears = HistYears,
    ProjYears = ProjYears,
    nArea = nArea,
    nSim = nSim,
    seed = EffortSeed %||% .SubSeed(seed, 'Effort')
  ), "Effort", nm)
  .CheckPopulated(Fleet@Effort@Effort, "Effort", nm,
                  hint = cli::format_inline("Provide an {.var Effort} matrix ({.var Sim} x {.var Year}) for the fleet, then re-run."))
  
  Fleet@Catchability <- .SafePopulate(\() PopulateCatchability(
    Catchability = Fleet@Catchability,
    nSim = nSim,
    HistYears = HistYears,
    ProjYears = ProjYears,
    seed = .SubSeed(seed, 'Catchability'),
    silent = silent
  ), "Catchability", nm)
  .RequireArray(Fleet@Catchability, "Efficiency", "Catchability", nm, optional = TRUE,
                hint = cli::format_inline("Provide {.var Efficiency} for {.var Catchability}, or leave it fully unset, then re-run."))
  
  Fleet@Selectivity <- .SafePopulate(\() PopulateSelectivity(
    Selectivity = Fleet@Selectivity,
    Ages = Ages,
    Length = Length,
    Weight = Weight,
    Maturity = Maturity,
    nSim = nSim,
    Years = Years,
    nArea = nArea,
    CalcAtLength = TRUE,
    seed = .SubSeed(seed, 'Selectivity'),
    silent = silent,
    force = force
  ), "Selectivity", nm)
  .RequireArray(Fleet@Selectivity, "MeanAtAge", "Selectivity", nm)
  
  Fleet@Retention <- .SafePopulate(\() PopulateRetention(
    Retention = Fleet@Retention,
    Ages = Ages,
    Length = Length,
    Weight = Weight,
    Maturity = Maturity,
    Selectivity = Fleet@Selectivity,
    nSim = nSim,
    Years = Years,
    nArea = nArea,
    CalcAtLength = TRUE,
    seed = .SubSeed(seed, 'Retention'),
    silent = silent,
    force = force
  ), "Retention", nm)
  .RequireArray(Fleet@Retention, "MeanAtAge", "Retention", nm, optional = TRUE)
  
  Fleet@DiscardMortality <- .SafePopulate(\() PopulateDiscardMortality(
    DiscardMortality = Fleet@DiscardMortality,
    Ages = Ages,
    Length = Length,
    Selectivity = Fleet@Selectivity,
    Retention = Fleet@Retention,
    nSim = nSim,
    Years = Years,
    nArea = nArea,
    CalcAtLength = TRUE,
    seed = .SubSeed(seed, 'DiscardMortality'),
    silent = silent,
    force = force
  ), "DiscardMortality", nm)
  .RequireArray(Fleet@DiscardMortality, "MeanAtAge", "DiscardMortality", nm, optional = TRUE,
                hint = cli::format_inline("Provide {.var MeanAtAge} for {.var DiscardMortality}, or leave it fully unset, then re-run."))
  
  Fleet@Closure <- .SafePopulate(\() PopulateClosure(
    Closure = Fleet@Closure,
    nArea = nArea,
    nSim = nSim,
    Years = Years,
    silent = silent
  ), "Closure", nm)
  
  WeightAtAgeLength <- if (is.null(ExtendedLength)) Length else ExtendedLength
  WeightAtAgeWeight <- if (is.null(ExtendedWeight)) Weight else ExtendedWeight
  
  Fallback <- WeightFallback
  if (is.null(Fallback) && !is.null(WeightAtAgeLength@ALK) && !is.null(WeightAtAgeWeight@MeanAtLength))
    Fallback <- .AtSize2AtAge(WeightAtAgeWeight, WeightAtAgeLength, allow_shortcut = FALSE)
  
  Fleet <- .FillFleetWeights(Fleet, WeightAtAgeLength, WeightAtAgeWeight, Fallback)
  Fleet@WeightFleetSelected <- .NameAtAge(Fleet@WeightFleetSelected, Ages, Years, name = 'WeightFleetSelected', cl = 'fleet')
  Fleet@WeightFleetRetained <- .NameAtAge(Fleet@WeightFleetRetained, Ages, Years, name = 'WeightFleetRetained', cl = 'fleet')
  Fleet@WeightFleetSelected <- .SetAgeDimnames(Fleet@WeightFleetSelected, Ages)
  Fleet@WeightFleetRetained <- .SetAgeDimnames(Fleet@WeightFleetRetained, Ages)
  
  
  .CheckOutput(Fleet, nSim, Ages, Years, nArea, nm)
  .SetDigest(Fleet, argList)
}


# weight-at-age of the selected and retained catch, where not supplied
.FillFleetWeights <- function(Fleet, Length, Weight, Fallback = NULL) {
  if (all(is.na(Fleet@WeightFleetSelected)))
    Fleet@WeightFleetSelected <- .CalcFleetWeightAtAge(
      Selectivity = Fleet@Selectivity,
      Weight = Weight,
      Length = Length,
      Fallback = Fallback
    )

  if (all(is.na(Fleet@WeightFleetRetained)))
    Fleet@WeightFleetRetained <- .CalcFleetWeightAtAge(
      Selectivity = Fleet@Selectivity,
      Weight = Weight,
      Length = Length,
      Retention = Fleet@Retention,
      Fallback = Fallback
    )
  Fleet
}

.FleetArgList <- function(Stock, seed) {
  Years <- CalcYears(
    nYear = Stock@nYear,
    pYear = Stock@pYear,
    CurrentYear = Stock@CurrentYear,
    Seasons = Stock@Seasons
  )
  # maturity: relative (`isRel`) selectivity and retention Pars are scaled by maturity L50
  list(Stock@Ages, Stock@Length, Stock@Weight, Stock@Maturity, Stock@Spatial@RelativeSize, Stock@nSim, Years, seed)
}


#' Calculate Fleet-Specific Weight-at-Age from Selectivity- (and Retention-)
#' at-Length
#'
#' Derives a fleet's weight-at-age schedule by weighting weight-at-length by
#' selectivity-at-length (and, if `Retention` is supplied, retention-at-length
#' too) over the age-length distribution, i.e. `W_fleet(a) = sum_L[ P(L|a)
#' sel(L) ret(L) W(L) ] / sum_L[ P(L|a) sel(L) ret(L) ]` (`ret(L) = 1`
#' everywhere if `Retention` is not supplied). This mirrors how Stock
#' Synthesis derives its internal `SelWt`/`RetWt` weight-at-age-by-fleet
#' quantities, so that catch biomass matches between the two models -- see
#' `PopulateFleet()` for how the two calls (with and without `Retention`)
#' populate `WeightFleetSelected` and `WeightFleetRetained` respectively.
#' Falls back to `Weight@MeanAtAge` wherever the selectivity- or
#' weight-at-length schedules, or the age-length key, are unavailable.
#'
#' @param Selectivity A populated [selectivity-class] object.
#' @param Weight A populated [weight-class] object.
#' @param Length A populated [length-class] object supplying the age-length
#'   key (`Length@ALK`).
#' @param Retention A populated [retention-class] object, or `NULL` (default)
#'   to weight by selectivity only.
#' @param Fallback Optional precomputed `.AtSize2AtAge(Weight, Length,
#'   allow_shortcut=FALSE)` result, reused as-is instead of recomputed.
#'
#' @return `array`. `Sim x Age x Year` fleet weight-at-age.
#' @keywords internal
.CalcFleetWeightAtAge <- function(Selectivity, Weight, Length, Retention = NULL, Fallback = NULL) {
  fallback <- Weight@MeanAtAge

  if (is.null(Length@ALK)) return(fallback)

  if (identical(Selectivity@isAtLength, FALSE)) return(fallback)
  # retention defined only at age does not change weight-at-age within an age
  if (!is.null(Retention) && identical(Retention@isAtLength, FALSE)) Retention <- NULL

  if (is.null(Weight@MeanAtLength)) {
    Years <- as.numeric(dimnames(Weight@MeanAtAge)$Year)
    Weight <- .PopulateMeanAtLength(Weight, Length = Length, Years = Years)
  }
  if (is.null(Weight@MeanAtLength))
    Weight <- .MeanAtAge2MeanAtLength(Weight, Length)

  sel_at_len <- Selectivity@MeanAtLength
  wt_at_len  <- Weight@MeanAtLength

  if (is.null(sel_at_len) || is.null(wt_at_len)) return(fallback)

  if ('Area' %in% names(dimnames(sel_at_len)))
    sel_at_len <- DropDimension(sel_at_len, 'Area', warn = FALSE)

  Weighting <- Selectivity
  Weighting@MeanAtLength <- sel_at_len

  if (!is.null(Retention)) {
    ret_at_len <- Retention@MeanAtLength
    if (!is.null(ret_at_len)) {
      if ('Area' %in% names(dimnames(ret_at_len)))
        ret_at_len <- DropDimension(ret_at_len, 'Area', warn = FALSE)
      SelClasses <- dimnames(sel_at_len)$Class
      if (!.OnClasses(ret_at_len, SelClasses)) {
        Retention@MeanAtLength <- ret_at_len
        Retention@Classes      <- as.numeric(dimnames(ret_at_len)$Class)
        ret_at_len <- .MapScheduleClasses(Retention, SelClasses)@MeanAtLength
      }
      Weighting@MeanAtLength <- ArrayMultiply(Weighting@MeanAtLength, ret_at_len)
    }
  }

  wt_fleet <- .WeightedAtSize2AtAge(Weight, Weighting, Length, Fallback = Fallback)@MeanAtAge
  bad <- !is.finite(wt_fleet)
  wt_fleet[bad] <- fallback[bad]
  wt_fleet
}
