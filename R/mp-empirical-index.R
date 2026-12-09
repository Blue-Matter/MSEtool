#' Empirical Index-Based Management Procedures
#'
#' Management procedures that set a TAC from one or more relative abundance
#' indices (`Survey(Data)` or `CPUE(Data)`, or both).
#'
#' @details
#' Both MPs estimate the current status of each selected index as its
#' (optionally loess-smoothed, see `Smooth`) value averaged over the
#' `RecentYears` most recent years. When `TrendYears` is set, that status is
#' projected forward `TrendHorizon` years along a log-linear trend before it
#' is compared with the index target. The status used by the harvest control
#' rule is the weighted mean, over indices, of `status / IndexTarget`, with
#' weights `IndexWeight`. Indices with no status (all `NA` over the
#' `RecentYears` window) are excluded from the mean. Because each index is
#' divided by its own target first, the scale of an index does not affect its
#' weight.
#'
#' The harvest control rules of both MPs are expressed relative to
#' `IndexTarget`. With no `IndexTarget` or `Ref`, the target is the index at
#' the end of the historical period, which is not a biological reference
#' point: for a stock that is depleted at that time, the target is the
#' depleted level and the harvest control rule does not reduce the TAC until
#' the index falls further. Supply `IndexTarget` or `Ref` (e.g. the index
#' level corresponding to BMSY) to set the harvest control rule relative to
#' stock status.
#'
#' The harvest control rule is applied to `status / IndexTarget`, which is
#' an estimate of the stock relative to whatever level `IndexTarget`
#' represents: when `IndexTarget` is the index expected at `SB0`, it
#' estimates `SB/SB0`. `HCRSpec` names these units for the figures of
#' [ReplayMP()] and `plot = TRUE` (e.g. `RecordSpec('SB/SB0')`, or
#' `RecordSpec('SB/SB0', Mult = 0.4)` when `IndexTarget` is the index at
#' `0.4 SB0`), which then show a top axis in those units. The mapping is
#' fixed: it assumes the index is proportional to the stock and that
#' `IndexTarget` is at the stated level. The true relationship varies between
#' simulations and years and is not used; with units of an operating model
#' ratio (e.g. `SB/SB0`), the `HCR` plot of [ReplayMP()] marks the operating
#' model status next to the estimate. `HCRSpec` does not change the advice.
#'
#' Each MP then calculates a trial TAC (see the sections below). If the trial
#' TAC is negative, infinite, or `NA`, the previous TAC ([LastTAC()]) is
#' kept. The proposed change from the previous TAC is raised to the power
#' `Responsiveness` and then constrained by `DeltaDown`/`DeltaUp`/`TACRange`.
#'
#' For seasonal data (`Data@@Seasons > 1`), both MPs first aggregate `Data` to
#' calendar years with [AnnualData()]: catches are summed over seasons and
#' each index is averaged over the seasons in `IndexSeasons`. All arguments
#' given in years (`CalibYears`, `RecentYears`, `TrendYears`, `TrendHorizon`,
#' `IndexFreq`) therefore refer to calendar years, and the TAC is annual.
#'
#' ## Figure
#' With `plot = TRUE`, both MPs draw three figures of the calculation for
#' `Data`:
#' - `Index`: the selected indices (observed and smoothed), the `RecentYears`
#'   status window and status, the projected status when `TrendYears` is
#'   set, and `IndexTarget` with the harvest control rule control points;
#' - `HCR`: the harvest control rule as a function of
#'   `status / IndexTarget`, with the current status marked;
#' - `Catch`: the catch of type `TACType`, the `CalibYears` window and the
#'   calibrated mean (`IndexRate()`) or reference (`IndexTarget()`) catch,
#'   and the previous, trial, and final TAC.
#'
#' The `Index` and `Catch` figures show the last 15 years, or more when
#' `CalibYears`, `RecentYears`, or `TrendYears` extend further back. Set
#' `plot` to some of the figure names to draw only those. The figures are
#' `ggplot` objects returned in `Misc$Plots` of the advice object. The values
#' used at each step, and whether `Responsiveness`, `DeltaDown`/`DeltaUp`, or
#' `TACRange` changed the trial TAC, are printed to the console.
#'
#' ## IndexRate
#' `IndexRate()` fishes at a catch-per-index rate, so the TAC follows the
#' index.
#'
#' The rate is the mean catch of type `TACType` (summed over fleets) over the
#' last `CalibYears` historical years divided by the mean unsmoothed index
#' over the same years, multiplied by `IndexFactor` and `tunepar`. A
#' hockey-stick harvest control rule ([HockeyStickHCR()]), evaluated at
#' `status / IndexTarget`, scales the rate, and the trial TAC is the scaled
#' rate multiplied by the current (non-projected) status.
#'
#' With the default control points (`HCRControlPointsIndex = c(0, 0.5)`,
#' `HCRControlPointsRate = c(0, 1)`) the full rate applies above half of
#' `IndexTarget`. Below half the target the rate falls linearly to zero, so
#' the trial TAC falls quadratically with the index.
#' `HCRControlPointsIndex = c(0, 0)` disables the harvest control rule, so the
#' trial TAC is `rate x current status` and `IndexTarget` has no effect.
#'
#' ## IndexTarget
#' `IndexTarget()` sets the TAC to keep the index around `IndexTarget`.
#'
#' The reference catch is the mean catch of type `TACType` (summed over
#' fleets) over the last `CalibYears` historical years, multiplied by
#' `tunepar`. A hockey-stick harvest control rule ([HockeyStickHCR()]),
#' evaluated at `status / IndexTarget` (the `IndexWeight`-weighted mean of
#' each index's status divided by its `IndexTarget`), scales the reference
#' catch to give the trial TAC. With control points passing through `(1, 1)`, the trial TAC is
#' the reference catch when the index is at `IndexTarget`. The trial TAC does
#' not depend on the previous TAC, so TAC changes do not accumulate while the
#' index is away from `IndexTarget`.
#'
#' With the default control points, the trial TAC as a fraction of the
#' reference catch is:
#' - `status / IndexTarget` below the target, so the TAC is proportional to
#'   the index and is zero only when the index is zero;
#' - increasing at half that slope above the target, capped at `1.5` from
#'   twice the target.
#'
#' The index settles where the trial TAC equals the stock's production,
#' which is at `IndexTarget` only when the reference catch is sustainable
#' there. Tune `tunepar` (see [TuneMP()]) so that the index fluctuates around
#' `IndexTarget`.
#'
#' @param Data A [data-class] object.
#' @param Indices Character (matching `Name`) or integer vector selecting
#'   which columns of the chosen `IndexSource` to use. `NULL` (default) uses
#'   every index in `IndexSource`.
#' @param IndexSource Character. `'auto'` (default), or one or both of
#'   `'Survey'` and `'CPUE'`. `'auto'` uses the indices in `Data@Survey` if it
#'   has any positive observation, otherwise those in `Data@CPUE`, and warns
#'   once when the last `Survey` observation is more than 5 years older than
#'   the last `CPUE` observation. `'Survey'`
#'   or `'CPUE'` uses that slot, and
#'   `c('Survey', 'CPUE')` combines the indices of both into a single
#'   selection (`Survey` columns first, then `CPUE`). `Indices`, `IndexFreq`,
#'   `IndexWeight`, `IndexTarget` and `IndexSeasons` apply to the selected
#'   indices in that order; set `IndexSource` explicitly when these are given
#'   per index.
#' @param IndexFreq Non-negative integer vector, one per selected index. How
#'   often each index is available in the projection period (`1` = every
#'   year, `2` = every 2 years, `0` = not used). Historical values are
#'   always used. `NULL` (default) assumes every year.
#' @param IndexWeight Positive numeric vector, one per selected index, giving
#'   each index's weight in the weighted mean of `status / IndexTarget` over
#'   indices (and, in `IndexRate()`, of the per-index trial TAC). `NULL`
#'   (default) weights indices equally. Weights apply to the index relative
#'   to its target, so they are independent of the index units or scale.
#' @param Smooth Logical. Whether to smooth each selected index with
#'   [SmoothSeries()] before calculating its status and trend. `TRUE`
#'   (default). `FALSE` uses the observed index values. An index with fewer
#'   than 4 positive values, or for which the loess fit fails, is used
#'   unsmoothed.
#' @param ENPMult Fraction. Smoothing parameter for [SmoothSeries()]: the
#'   number of effective parameters is `length(index) x ENPMult`. Larger
#'   values mean less smoothing. Ignored when `Smooth = FALSE`.
#' @param RecentYears Positive integer. Number of most recent years averaged,
#'   per index, to obtain its current status. Years without an observation
#'   are ignored. `1` (default) uses only the terminal year.
#' @param TrendYears `NULL` (default) disables trend projection. Otherwise an
#'   integer `>= 2` giving the number of most recent years (per index) used
#'   to estimate a log-linear trend. The status is then projected forward
#'   `TrendHorizon` years along that trend before it is compared with
#'   `IndexTarget`, so a declining index is treated more cautiously than a
#'   stable one at the same level. In `IndexRate()` the projected status is
#'   used only in the harvest control rule; the trial TAC is always
#'   calculated from the current status.
#' @param TrendHorizon Positive number. Number of years the estimated trend
#'   is extrapolated forward; see `TrendYears`. Default `1`. Ignored when
#'   `TrendYears` is `NULL`.
#' @param IndexTarget `NULL` (default), or a positive number (or vector, one
#'   per selected index) giving the target index level, in the units of the
#'   (annual) index. Each index's status is divided by its own target, and
#'   these ratios are averaged over indices with `IndexWeight`. When `NULL`, `Ref` on the selected `IndexSource` object
#'   (see [IndicesData()]) is used, and an index with no `Ref` uses its
#'   status at the end of the historical period: the historical index,
#'   smoothed as set by `Smooth`/`ENPMult`, averaged over the `RecentYears`
#'   ending in the last historical year with an observation. The target is
#'   fixed across management cycles. `HCRControlPointsIndex` is expressed as
#'   a fraction of `IndexTarget`. See Details for choosing a target.
#' @param CalibYears Positive integer. Number of most recent historical years
#'   used to calculate the catch-per-index rate (`IndexRate()`, default `2`)
#'   or the reference catch (`IndexTarget()`, default `5`). Clamped to the
#'   number of historical years available.
#' @param HCRControlPointsIndex Numeric vector of at least 2 non-decreasing
#'   values: the control points of a hockey-stick harvest control rule, as
#'   fractions of `IndexTarget` (i.e. in units of `status / IndexTarget`).
#'   At or below the first control point the catch-per-index rate
#'   (`IndexRate()`) or reference catch (`IndexTarget()`) is multiplied by
#'   the first value of `HCRControlPointsRate`; at or above the last, by the
#'   last value; in between, the multiplier is interpolated linearly. See
#'   [HockeyStickHCR()].
#'   - `IndexRate()`: default `c(0, 0.5)`. E.g. `c(0.2, 0.8)` with
#'     `HCRControlPointsRate = c(0, 1)` closes the fishery below 20% of
#'     `IndexTarget` and applies the full rate above 80%. `c(0, 0)` makes the
#'     multiplier `1` for any positive status, disabling the harvest control
#'     rule.
#'   - `IndexTarget()`: default `c(0, 1, 2)`. The multiplier
#'     applies to the reference catch, so the control points define the TAC
#'     as a function of `status / IndexTarget`.
#' @param HCRControlPointsRate Numeric vector, same length as
#'   `HCRControlPointsIndex`, giving the multiplier at each control point.
#'   Default `c(0, 1)` for `IndexRate()` and `c(0, 1, 1.5)` for
#'   `IndexTarget()`.
#' @param Responsiveness Positive number. Exponent applied to the proposed
#'   TAC ratio, `(trial TAC / previous TAC) ^ Responsiveness`, before
#'   `DeltaDown`/`DeltaUp` are applied. Values below `1` damp the change;
#'   `1` (default) applies it in full.
#' @param DeltaDown,DeltaUp Numeric vector, length 2 (`c(min, max)`). Limits
#'   on the fractional TAC change from the previous TAC, for decreases and
#'   increases respectively. Changes larger than `max` are capped at `max`;
#'   changes smaller than `min` leave the TAC unchanged. See [ConstrainTAC()].
#' @param TACRange Numeric vector, length 2 (`c(min, max)`). Absolute bounds
#'   on the TAC, applied after `DeltaDown`/`DeltaUp`. `NULL` (default) uses
#'   `c(0, 100 x max(annual catch in Data))`, with catch of type `TACType`,
#'   which in practice imposes no limit.
#' @param Allocation `NULL` (default), or a non-negative numeric vector of
#'   length `nFleet` giving the fraction of the TAC allocated to each fleet
#'   (normalised to sum to `1`). `NULL` returns a single stock-wide TAC,
#'   which the framework then splits across fleets using `FleetAllocation(OM)`
#'   (see [Advice()]).
#' @param TACType Character. Whether the TAC applies to `'Removals'`
#'   (default; landings plus discards) or `'Landings'`. Sets the catch used
#'   for the catch-per-index rate (`IndexRate()`) or reference catch
#'   (`IndexTarget()`), for the previous TAC in the first
#'   management cycle (see [LastTAC()]), and for the default `TACRange`. See
#'   [Advice()].
#' @param IndexSeasons Seasonal data only. `NULL` (default) averages each
#'   index over every season of the year. Otherwise an integer vector of
#'   seasons applied to every selected index, or a list with one element
#'   (integer vector, or `NULL` for every season) per selected index. See
#'   [AnnualData()]. Ignored when `Data@@Seasons = 1`.
#' @param tunepar Positive number used to tune the MP (see [TuneMP()]);
#'   larger values give higher catches. `1` (default) applies the MP as
#'   specified. It multiplies the catch-per-index rate (`IndexRate()`) or
#'   the reference catch (`IndexTarget()`).
#' @param HCRSpec `NULL` (default) or the value returned by [RecordSpec()]
#'   (or a list of its arguments): the units in which the harvest control
#'   rule is specified, for the figures of [ReplayMP()] and `plot = TRUE`.
#'   `Mult` defaults to `1` (`status / IndexTarget` is the estimate in `Label`
#'   units). `NULL` labels the figures in `status / IndexTarget` only. See
#'   Details.
#' @param plot `TRUE` draws the figures of how the TAC was calculated from
#'   `Data`, or a character vector of figure names (`'Index'`, `'HCR'`,
#'   `'Catch'`) draws only those; see Details, Figure. Ignored when the MP is
#'   run by [Project()]. Default `FALSE`.
#'
#' @return An [advice-class] object with `TAC` and `TACType` set, and
#'   `TACUnit` taken from `Data@Landings@Units`. When figures are drawn,
#'   `Misc$Plots` holds them as a named list of `ggplot` objects.
#'
#' @examples
#' \donttest{
#' Hist <- Simulate(SingleStockOM, nSim = 2)
#' Data <- Hist@@Data[[1]][[1]]
#' Adv <- IndexRate(Data, plot = TRUE)
#' Adv@@Misc$Plots$HCR
#' IndexTarget(Data, TrendYears = 5, plot = 'Index')
#' }
#'
#' @seealso [Advice()], [CheckCatch()], [LastTAC()], [FilterTAC()],
#'   [HockeyStickHCR()], [ConstrainTAC()], [SmoothSeries()], [data-class],
#'   [advice-class]
#' @name IndexMPs
NULL


#' @rdname IndexMPs
#' @param IndexFactor Positive number. Multiplier on the calibrated
#'   catch-per-index rate. `1` (default) keeps the rate observed over
#'   `CalibYears`; e.g. `0.75` sets it 25% lower.
#' @export
IndexRate <- function(Data,
                      Indices               = NULL,
                      IndexSource           = 'auto',
                      IndexFreq             = NULL,
                      IndexWeight           = NULL,
                      CalibYears            = 2,
                      Smooth                = TRUE,
                      ENPMult               = 0.3,
                      RecentYears           = 1,
                      TrendYears            = NULL,
                      TrendHorizon          = 1,
                      IndexFactor           = 1,
                      IndexTarget           = NULL,
                      HCRControlPointsIndex = c(0, 0.5),
                      HCRControlPointsRate  = c(0, 1),
                      Responsiveness        = 1,
                      DeltaDown             = c(0.01, 0.5),
                      DeltaUp               = c(0.01, 0.5),
                      TACRange              = NULL,
                      Allocation            = NULL,
                      TACType               = c('Removals', 'Landings'),
                      IndexSeasons          = NULL,
                      tunepar               = 1,
                      HCRSpec               = NULL,
                      plot                  = FALSE) {

  .CheckClass(Data, 'data', 'Data')
  TACType  <- match.arg(TACType, c('Removals', 'Landings'))
  .CheckTunePar(tunepar)

  Calc <- .IndexMPCalc('Rate', Data, Indices, IndexSource, IndexFreq, IndexWeight, CalibYears,
                       Smooth, ENPMult, RecentYears, TrendYears, TrendHorizon, IndexFactor,
                       IndexTarget, HCRControlPointsIndex, HCRControlPointsRate,
                       Responsiveness, DeltaDown, DeltaUp, TACRange, TACType, IndexSeasons,
                       tunepar)
  Calc$Spec <- .ResolveHCRSpec(HCRSpec, length(HCRControlPointsIndex),
                               Label = if (!is.null(HCRSpec)) 'Index / IndexTarget')
  TAC <- .ApplyAllocation(Calc$TAC, Allocation, Calc$Data)
  .RecordIndexMP(Calc)
  Plots <- .MPPlot(plot, \() .PlotIndexMP(Calc, 'IndexRate', Data))
  .AddPlots(Advice(TAC = TAC, TACType = TACType, TACUnit = Landings(Calc$Data)@Units), Plots)
}
class(IndexRate) <- 'mp'


#' @rdname IndexMPs
#' @export
IndexTarget <- function(Data,
                        Indices               = NULL,
                        IndexSource           = 'auto',
                        IndexFreq             = NULL,
                        IndexWeight           = NULL,
                        CalibYears            = 5,
                        Smooth                = TRUE,
                        ENPMult               = 0.3,
                        RecentYears           = 1,
                        TrendYears            = NULL,
                        TrendHorizon          = 1,
                        IndexTarget           = NULL,
                        HCRControlPointsIndex = c(0, 1, 2),
                        HCRControlPointsRate  = c(0, 1, 1.5),
                        Responsiveness        = 1,
                        DeltaDown             = c(0.01, 0.5),
                        DeltaUp               = c(0.01, 0.5),
                        TACRange              = NULL,
                        Allocation            = NULL,
                        TACType               = c('Removals', 'Landings'),
                        IndexSeasons          = NULL,
                        tunepar               = 1,
                        HCRSpec               = NULL,
                        plot                  = FALSE) {

  .CheckClass(Data, 'data', 'Data')
  TACType  <- match.arg(TACType, c('Removals', 'Landings'))
  .CheckTunePar(tunepar)

  Calc <- .IndexMPCalc('Target', Data, Indices, IndexSource, IndexFreq, IndexWeight, CalibYears,
                       Smooth, ENPMult, RecentYears, TrendYears, TrendHorizon, IndexFactor = 1,
                       IndexTarget, HCRControlPointsIndex, HCRControlPointsRate,
                       Responsiveness, DeltaDown, DeltaUp, TACRange, TACType, IndexSeasons,
                       tunepar)
  Calc$Spec <- .ResolveHCRSpec(HCRSpec, length(HCRControlPointsIndex),
                               Label = if (!is.null(HCRSpec)) 'Index / IndexTarget')
  TAC <- .ApplyAllocation(Calc$TAC, Allocation, Calc$Data)
  .RecordIndexMP(Calc)
  Plots <- .MPPlot(plot, \() .PlotIndexMP(Calc, 'IndexTarget', Data))
  .AddPlots(Advice(TAC = TAC, TACType = TACType, TACUnit = Landings(Calc$Data)@Units), Plots)
}
class(IndexTarget) <- 'mp'


#' Calculations of `IndexRate()` and `IndexTarget()`
#'
#' @param Type `'Rate'` ([IndexRate()]) or `'Target'` ([IndexTarget()]).
#' @param Data,Indices,IndexSource,IndexFreq,IndexWeight,CalibYears,Smooth,ENPMult,RecentYears,TrendYears,TrendHorizon,IndexFactor,IndexTarget,HCRControlPointsIndex,HCRControlPointsRate,Responsiveness,DeltaDown,DeltaUp,TACRange,TACType,IndexSeasons,tunepar
#'   See [IndexRate()].
#' @return A list with the stock-wide `TAC` (before allocation), the
#'   annual `Data`, and the intermediate values used by `.PlotIndexMP()`.
#' @keywords internal
.IndexMPCalc <- function(Type, Data, Indices, IndexSource, IndexFreq, IndexWeight, CalibYears,
                         Smooth, ENPMult, RecentYears, TrendYears, TrendHorizon, IndexFactor,
                         IndexTarget, HCRControlPointsIndex, HCRControlPointsRate,
                         Responsiveness, DeltaDown, DeltaUp, TACRange, TACType, IndexSeasons,
                         tunepar) {
  CheckCatch(Data)
  IndexSource <- .ResolveIndexSource(Data, IndexSource)
  Data <- AnnualData(Data, .IndexSeasonsBySource(Data, IndexSource, Indices, IndexSeasons))

  Selected <- .SelectIndices(Data, IndexSource, Indices)
  nSel <- ncol(Selected$Value)
  if (is.null(IndexFreq))   IndexFreq   <- rep(1, nSel)
  if (is.null(IndexWeight)) IndexWeight <- rep(1, nSel)

  LHInd   <- LastHistYearInd(Data)
  YearCur <- max(Data@Years)

  IndexHist <- .ApplyIndexFrequency(t(Selected$Value), IndexFreq, Data@YearLH, YearCur, Data@Years)

  Keep        <- IndexFreq > 0
  IndexWeight <- IndexWeight[Keep]
  Ref <- .ResolveIndexTarget(Selected$Ref, IndexTarget, Keep, IndexHist, LHInd,
                             Smooth, ENPMult, RecentYears)

  CalibRows  <- seq(max(1, LHInd - CalibYears + 1), LHInd)
  Catch      <- .AnnualCatchByType(Data, TACType)
  CalibCatch <- mean(Catch[CalibRows], na.rm = TRUE)

  CalibIndex <- CatchPerIndex <- NULL
  if (Type == 'Rate') {
    CalibIndex <- rowMeans(IndexHist[, CalibRows, drop = FALSE], na.rm = TRUE)
    NoCalib <- !is.finite(CalibIndex) | CalibIndex <= 0
    if (any(NoCalib)) {
      NoCalibNames <- Selected$Name[Keep][NoCalib]
      CalibRange <- range(Data@Years[CalibRows])
      Consequence <- if (all(NoCalib)) {
        "The previous TAC is kept."
      } else {
        "{cli::qty(sum(NoCalib))}{?This index is/These indices are} ignored."
      }
      cli::cli_warn(c("!" = "No positive {.arg CalibYears} values ({CalibRange[1]}-{CalibRange[2]}) for {cli::qty(sum(NoCalib))}ind{?ex/ices} {.val {NoCalibNames}}.",
                      "i" = Consequence,
                      "i" = "Increase {.arg CalibYears} or check {.arg IndexSource}/{.arg Indices}."))
    }
    CatchPerIndex <- CalibCatch / CalibIndex
    CatchPerIndex[NoCalib] <- NA
  }

  IndexSmooth <- .SmoothIndices(IndexHist, Smooth, ENPMult)

  Status <- .RecentStatus(IndexSmooth, RecentYears)
  if (all(is.na(Status)))
    cli::cli_abort("All index values are {.val NA} over the {.arg RecentYears} status window.")

  Slope       <- .TrendSlope(IndexSmooth, TrendYears)
  StatusTrend <- Status * exp(Slope * TrendHorizon)

  HCR <- function(x, Est, RefLevel)
    HockeyStickHCR(x, Est = Est, Ref = RefLevel,
                   ControlPointsIndex = HCRControlPointsIndex,
                   ControlPointsRate  = HCRControlPointsRate)

  RefCatch <- NULL
  Est      <- stats::weighted.mean(StatusTrend/Ref, IndexWeight, na.rm = TRUE)
  RefLevel <- 1
  if (Type == 'Rate') {
    AdjRate  <- HCR(CatchPerIndex * IndexFactor * tunepar, Est, RefLevel)
    TrialTAC <- stats::weighted.mean(Status * AdjRate, IndexWeight, na.rm = TRUE)
  } else {
    RefCatch <- CalibCatch * tunepar
    TrialTAC <- HCR(RefCatch, Est, RefLevel)
  }
  HCRMult <- HCR(1, Est, RefLevel)

  PrevTAC  <- LastTAC(Data, TACType)
  TrialTAC <- FilterTAC(TrialTAC)
  TrialKept <- is.na(TrialTAC)
  if (TrialKept) TrialTAC <- PrevTAC

  Mod <- exp(log(TrialTAC / PrevTAC) * Responsiveness)

  if (is.null(TACRange))
    TACRange <- c(0, 100 * max(Catch, na.rm = TRUE))

  TAC <- ConstrainTAC(PrevTAC, Mod, DeltaDown, DeltaUp, TACRange)

  list(Type = Type, Data = Data, TAC = TAC, TrialTAC = TrialTAC, TrialKept = TrialKept,
       PrevTAC = PrevTAC, Mod = Mod, Years = Data@Years, YearLH = Data@YearLH,
       Name = Selected$Name[Keep], Units = Selected$Units[Keep], Source = Selected$Source[Keep],
       IndexHist = IndexHist, IndexSmooth = IndexSmooth, Smooth = Smooth, Weight = IndexWeight,
       Ref = Ref, Status = Status, StatusTrend = StatusTrend, RecentYears = RecentYears,
       TrendYears = TrendYears, TrendHorizon = TrendHorizon, CalibRows = CalibRows,
       Catch = Catch, CalibCatch = CalibCatch, CalibIndex = CalibIndex,
       CatchPerIndex = CatchPerIndex, IndexFactor = IndexFactor, RefCatch = RefCatch,
       tunepar = tunepar, Est = Est, RefLevel = RefLevel, HCRMult = HCRMult,
       HCRControlPointsIndex = HCRControlPointsIndex, HCRControlPointsRate = HCRControlPointsRate,
       RampType = 'linear', Responsiveness = Responsiveness, DeltaDown = DeltaDown,
       DeltaUp = DeltaUp, TACRange = TACRange, TACType = TACType)
}


#' Annual Catch Summed Over Fleets
#'
#' @param Data An annual [data-class] object (see [AnnualData()]).
#' @param TACType `'Removals'` (landings plus discards) or `'Landings'`.
#' @return Numeric vector, one value per `Data@@Years`.
#' @keywords internal
.AnnualCatchByType <- function(Data, TACType) {
  Catch <- rowSums(Landings(Data)@Value, na.rm = TRUE)
  if (TACType == 'Removals' && !is.null(Discards(Data)@Value))
    Catch <- Catch + rowSums(Discards(Data)@Value, na.rm = TRUE)
  Catch
}


#' Resolve `IndexSource`, Including `'auto'`
#'
#' @param Data A [data-class] object.
#' @param IndexSource See [IndexRate()].
#' @return Character vector of slot names.
#' @keywords internal
.ResolveIndexSource <- function(Data, IndexSource) {
  IndexSource <- match.arg(IndexSource, c('auto', 'Survey', 'CPUE'), several.ok = TRUE)
  if (!'auto' %in% IndexSource)
    return(IndexSource)
  if (length(IndexSource) > 1)
    cli::cli_abort("{.arg IndexSource} {.val auto} cannot be combined with other sources.")
  HasData <- function(src) {
    x <- .CombineIndexElements(slot(Data, src))@Value
    !is.null(x) && any(is.finite(x) & x > 0)
  }
  LastYear <- function(src) {
    x <- .CombineIndexElements(slot(Data, src))@Value
    Years <- suppressWarnings(as.numeric(rownames(x) %||% Data@Years[seq_len(nrow(x))]))
    max(Years[apply(is.finite(x) & x > 0, 1, any)], -Inf, na.rm = TRUE)
  }
  if (HasData('Survey')) {
    if (HasData('CPUE') && LastYear('CPUE') - LastYear('Survey') > 5)
      cli::cli_warn(c("!" = "{.arg IndexSource} {.val auto} uses {.code Data@Survey}, whose last observation ({floor(LastYear('Survey'))}) is more than 5 years older than the last {.code Data@CPUE} observation ({floor(LastYear('CPUE'))}).",
                      "i" = "Set {.arg IndexSource} explicitly to choose the index."),
                    .frequency = 'once', .frequency_id = 'IndexSourceStaleSurvey')
    return('Survey')
  }
  if (!HasData('CPUE'))
    cli::cli_abort("No index data in {.code Data@Survey} or {.code Data@CPUE}.")
  'CPUE'
}

#' Select and Validate Indices from One or More `indicesdata` Objects
#'
#' @param Data A [data-class] object.
#' @param IndexSource Character vector of one or both of `'Survey'`,
#'   `'CPUE'`; see [IndexRate()]. Indices from each requested source are
#'   combined column-wise, in the order given.
#' @param Indices Character, integer, or `NULL`; see [IndexRate()].
#' @return A list with elements `Value` and `CV` (`[nYear x nSelected]`;
#'   `CV` is `NA` where unset), and, each of length `nSelected`: `Ref` (`NA`
#'   where unset), `Name`, `Timing` (`0` where unset), `Units` (`NA` where
#'   unset), and `Source`/`Column` (the slot and column each selected index
#'   comes from).
#' @keywords internal
.SelectIndices <- function(Data, IndexSource, Indices) {
  Sources <- lapply(IndexSource, function(src) {
    IndexData <- .CombineIndexElements(slot(Data, src))
    if (is.null(IndexData@Value))
      cli::cli_abort("No index data available in {.code Data@{src}}.")
    nIndex <- ncol(IndexData@Value)
    Name <- IndexData@Name
    if (is.null(Name)) Name <- paste0(src, seq_len(nIndex))
    Ref <- IndexData@Ref
    if (is.null(Ref)) Ref <- rep(NA_real_, nIndex)
    CV <- IndexData@CV
    if (is.null(CV) || !.SameDim(CV, IndexData@Value))
      CV <- array(NA_real_, dim(IndexData@Value))
    Timing <- IndexData@Timing
    if (!length(Timing)) Timing <- 0
    Units <- IndexData@Units
    if (!length(Units)) Units <- NA_character_
    list(Value = IndexData@Value, CV = CV, Name = Name, Ref = Ref,
         Timing = rep_len(Timing, nIndex), Units = rep_len(Units, nIndex),
         Source = rep(src, nIndex), Column = seq_len(nIndex))
  })

  Value  <- do.call(cbind, lapply(Sources, `[[`, 'Value'))
  CV     <- do.call(cbind, lapply(Sources, `[[`, 'CV'))
  Name   <- unlist(lapply(Sources, `[[`, 'Name'),   use.names = FALSE)
  Ref    <- unlist(lapply(Sources, `[[`, 'Ref'),    use.names = FALSE)
  Timing <- unlist(lapply(Sources, `[[`, 'Timing'), use.names = FALSE)
  Units  <- unlist(lapply(Sources, `[[`, 'Units'),  use.names = FALSE)
  Source <- unlist(lapply(Sources, `[[`, 'Source'), use.names = FALSE)
  Column <- unlist(lapply(Sources, `[[`, 'Column'), use.names = FALSE)
  Name   <- make.unique(Name)

  nIndex <- ncol(Value)

  if (is.null(Indices)) {
    Sel <- seq_len(nIndex)
  } else if (is.character(Indices)) {
    Sel <- match(Indices, Name)
    if (anyNA(Sel))
      cli::cli_abort("{.val {Indices[is.na(Sel)]}} not found in {.field Name} of the selected {.arg IndexSource}.")
  } else {
    Sel <- as.integer(Indices)
    if (!all(Sel %in% seq_len(nIndex)))
      cli::cli_abort("{.arg Indices} must be within {.val 1} to {.val {nIndex}}.")
  }

  list(Value = Value[, Sel, drop = FALSE], CV = CV[, Sel, drop = FALSE],
       Ref = Ref[Sel], Name = Name[Sel], Timing = Timing[Sel], Units = Units[Sel],
       Source = Source[Sel], Column = Column[Sel])
}

#' Map a Per-Selected-Index `IndexSeasons` List to [AnnualData()]'s Per-Slot Form
#'
#' @param Data A [data-class] object (before aggregation).
#' @param IndexSource,Indices See [IndexRate()].
#' @param IndexSeasons `NULL`, an integer vector, or a list with one element
#'   per selected index; see [IndexRate()].
#' @return `IndexSeasons` unchanged unless it is a list, in which case a list
#'   with one element per `IndexSource` slot, each a list with one element per
#'   index in that slot (`NULL` for unselected indices).
#' @keywords internal
.IndexSeasonsBySource <- function(Data, IndexSource, Indices, IndexSeasons) {
  if (!is.list(IndexSeasons))
    return(IndexSeasons)

  Selected <- .SelectIndices(Data, IndexSource, Indices)
  if (length(IndexSeasons) != length(Selected$Source))
    cli::cli_abort("A list {.arg IndexSeasons} must have one element per selected index ({.val {length(Selected$Source)}}).")

  Out <- list()
  for (src in unique(Selected$Source)) {
    BySlot <- vector('list', ncol(.CombineIndexElements(slot(Data, src))@Value))
    Ind <- which(Selected$Source == src)
    BySlot[Selected$Column[Ind]] <- IndexSeasons[Ind]
    Out[[src]] <- BySlot
  }
  Out
}

#' Resolve the Target ("on target") Index Level
#'
#' Uses the user-supplied `IndexTarget`, falling back to `Ref` from the
#' selected [indicesdata-class] object(s). Any index still without a target
#' uses its status at the last historical year: the index over the historical
#' years only, smoothed as in the MP (`Smooth`, `ENPMult`) and averaged over
#' the `RecentYears` ending at the last historical year with a non-`NA`
#' value.
#' @param Ref Numeric vector from `.SelectIndices()$Ref`.
#' @param IndexTarget User-supplied override; see [IndexRate()].
#' @param Keep Logical vector, one per selected index; `IndexFreq > 0`.
#' @param IndexHist `[sum(Keep) x nYear]` matrix from `.ApplyIndexFrequency()`.
#' @param LHInd Column of `IndexHist` for the last historical year.
#' @param Smooth,ENPMult,RecentYears See [IndexRate()].
#' @return Numeric vector, length `sum(Keep)`.
#' @keywords internal
.ResolveIndexTarget <- function(Ref, IndexTarget, Keep, IndexHist, LHInd,
                                Smooth, ENPMult, RecentYears) {
  if (!is.null(IndexTarget))
    Ref <- rep_len(IndexTarget, length(Keep))
  Ref <- Ref[Keep]

  Missing <- which(is.na(Ref))
  if (!length(Missing))
    return(Ref)

  Hist <- .SmoothIndices(IndexHist[Missing, seq_len(LHInd), drop = FALSE], Smooth, ENPMult)
  Ref[Missing] <- apply(Hist, 1, function(x) {
    Last <- utils::tail(which(!is.na(x)), 1)
    if (!length(Last))
      cli::cli_abort("No historical index values available to set a default {.arg IndexTarget}.")
    mean(x[seq(max(1, Last - RecentYears + 1), Last)], na.rm = TRUE)
  })
  Ref
}

#' Thin an Index Time Series to a Given Sampling Frequency
#'
#' Simulates irregular index monitoring in the projection period by setting
#' observations to `NA` according to `IndexFreq`. The historical period
#' (`Years <= YearLH`) is always left untouched.
#'
#' @param IndexHist `[nSelected x nYear]` matrix of index values (negative
#'   values are first set to `NA`).
#' @param IndexFreq Positive integer vector, length `nSelected`; see
#'   [IndexRate()]. Indices with `IndexFreq == 0` are dropped from the
#'   returned matrix.
#' @param YearLH,YearCur,Years See [IndexRate()]/`Data@YearLH`, `max(Data@Years)`,
#'   `Data@Years`.
#' @return A `[sum(IndexFreq != 0) x nYear]` matrix.
#' @keywords internal
.ApplyIndexFrequency <- function(IndexHist, IndexFreq, YearLH, YearCur, Years) {
  IndexHist[IndexHist < 0] <- NA
  nIndex <- nrow(IndexHist)
  nYear  <- ncol(IndexHist)
  nKeep  <- sum(IndexFreq != 0)
  IndexKeep <- array(NA, c(nKeep, nYear))
  Selected  <- seq_len(nIndex)[IndexFreq > 0]

  j <- 0
  for (i in Selected) {
    j <- j + 1
    Vec     <- IndexHist[i, ]
    ProjInd <- match((YearLH + 1):YearCur, Years)
    if (!is.na(ProjInd[1])) {
      nProj    <- length(ProjInd)
      DropMask <- rep(c(rep(TRUE, IndexFreq[i] - 1), FALSE), 100)[seq_len(nProj)]
      Vec[ProjInd[DropMask]] <- NA
    }
    IndexKeep[j, ] <- Vec
  }
  IndexKeep
}

#' Optionally Smooth Each Row of an Index Matrix
#'
#' @param IndexHist `[nSelected x nYear]` matrix of index values.
#' @param Smooth Logical; see [IndexRate()].
#' @param ENPMult Passed to [SmoothSeries()]; see [IndexRate()].
#' @return A `[nSelected x nYear]` matrix, smoothed row-wise when
#'   `Smooth = TRUE`, otherwise `IndexHist` unchanged. Rows with fewer than 4
#'   positive values, or whose loess fit fails, are returned unsmoothed.
#' @keywords internal
.SmoothIndices <- function(IndexHist, Smooth, ENPMult) {
  if (!Smooth) return(IndexHist)
  Smoothed <- IndexHist
  for (i in seq_len(nrow(IndexHist))) {
    x <- IndexHist[i, ]
    Pos <- !is.na(x) & x > 0
    if (sum(Pos) < 4) next
    x[!Pos] <- NA
    Fit <- tryCatch(suppressWarnings(SmoothSeries(x, ENPMult = ENPMult)), error = \(e) NULL)
    if (is.null(Fit) || !all(is.finite(Fit[Pos]))) next
    Smoothed[i, Pos] <- Fit[Pos]
  }
  Smoothed
}

#' Average the Most Recent Years of an Index Matrix into a Status Vector
#'
#' @param IndexSmooth `[nSelected x nYear]` matrix of (optionally smoothed)
#'   index values.
#' @param RecentYears Positive integer; see [IndexRate()].
#' @return A numeric vector, length `nSelected`.
#' @keywords internal
.RecentStatus <- function(IndexSmooth, RecentYears) {
  nYear <- ncol(IndexSmooth)
  Cols  <- seq(max(1, nYear - RecentYears + 1), nYear)
  rowMeans(IndexSmooth[, Cols, drop = FALSE], na.rm = TRUE)
}

#' Estimate a Per-Index Log-Linear Trend Slope
#'
#' @param IndexSmooth `[nSelected x nYear]` matrix of (optionally smoothed)
#'   index values.
#' @param TrendYears `NULL` (trend disabled) or a positive integer, `>= 2`;
#'   see [IndexRate()].
#' @return A numeric vector, length `nSelected`, of annual log-scale slopes
#'   (`0` for every index when `TrendYears` is `NULL`, or where an index has
#'   fewer than 2 non-`NA`/positive values in the trend window).
#' @keywords internal
.TrendSlope <- function(IndexSmooth, TrendYears) {
  nIndex <- nrow(IndexSmooth)
  if (is.null(TrendYears)) return(rep(0, nIndex))

  nYear <- ncol(IndexSmooth)
  Cols  <- seq(max(1, nYear - TrendYears + 1), nYear)
  Time  <- Cols

  vapply(seq_len(nIndex), function(i) {
    y  <- IndexSmooth[i, Cols]
    ok <- !is.na(y) & y > 0
    if (sum(ok) < 2) return(0)
    stats::coef(stats::lm(log(y[ok]) ~ Time[ok]))[2]
  }, numeric(1))
}

#' Split a Stock-Wide TAC Across Fleets by a Fixed Allocation
#'
#' @param TAC Single numeric TAC value.
#' @param Allocation `NULL`, or a positive numeric vector of length `nFleet`;
#'   see [IndexRate()].
#' @param Data A [data-class] object, used to determine `nFleet`.
#' @return `TAC` unchanged if `Allocation` is `NULL`, otherwise a numeric
#'   vector of length `nFleet`.
#' @keywords internal
.ApplyAllocation <- function(TAC, Allocation, Data) {
  if (is.null(Allocation)) return(TAC)

  nFleet <- ncol(Landings(Data)@Value)
  if (length(Allocation) != nFleet)
    cli::cli_abort("{.arg Allocation} must have length {.val {nFleet}} (one per fleet).")
  if (any(Allocation < 0) || !any(Allocation > 0))
    cli::cli_abort("{.arg Allocation} must be non-negative with at least one positive value.")

  TAC * (Allocation / sum(Allocation))
}
