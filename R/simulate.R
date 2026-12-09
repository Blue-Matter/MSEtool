#' Simulate Operating Model Dynamics
#'
#' Simulate historical fishery dynamics and calculate reference points for an
#' [om-class] or [OM-legacy-class] object. Returns a populated [hist-class]
#' or [Hist-class] object containing historical population dynamics, fishery
#' data, and reference points.
#'
#' @param OM An [om-class] or [OM-legacy-class] object. If `NULL` (default),
#'   `MSEtool::SingleStockOM` is used.
#' @param parallel Logical. Use parallel processing (across simulations) for
#'   MSY reference point calculation (see [CalcMSY()]), final-depletion
#'   catchability calibration, reference yield calculation, and historical
#'   data generation? Requires a `future` plan established by
#'   [SetupParallel()] -- errors if `TRUE` and no plan is active. Only used
#'   for [om-class] objects. Default `FALSE`.
#' @param silent Logical. Suppress progress messages if `TRUE`. Default
#'   `FALSE`.
#' @param nSim Integer. Number of simulation replicates. If `NULL` (default),
#'   the value in `OM` is used. Only used for [om-class] objects; use `nsim`
#'   for [OM-legacy-class] objects.
#' @param nsim Integer. Synonym for `nSim` for [OM-legacy-class] objects. If
#'   `NULL` (default), `nSim` is used if provided.
#' @param control A [SimControl()] object controlling which optional
#'   calculations are performed. Only used for [om-class] objects. Default
#'   `SimControl()`.
#' @param Reduce Logical. Reduce object size after simulation for memory
#'   efficiency? Default `TRUE`. See [ReduceDims()].
#' @param refpointsMSY A pre-calculated [refpointsMSY-class] object (e.g.
#'   from a previous [Simulate()] or [CalcMSY()] call), or `NULL` (default).
#'   If supplied, it is used directly as `Hist@Reference@MSY` and the
#'   (expensive) MSY reference point calculation is skipped -- `control`'s
#'   `MSYRefs` setting is ignored in this case. Only valid if it was
#'   calculated for an `OM` with the same `nSim`, stock/complex names, and
#'   reference year as the `OM` supplied here; an incompatible object throws
#'   an error rather than being silently ignored. Only used for [om-class]
#'   objects.
#' @param ... Not used.
#'
#' @details
#' `Simulate()` accepts both [om-class] and legacy [OM-legacy-class] objects,
#' dispatching on the class of `OM`.
#'
#' ## `OM@Control`
#'
#' `OM@Control` holds optional settings that modify the simulated dynamics,
#' such as the basis for MSY reference points (`MSYType`), the years they are
#' calculated at (`RefYears`), and which operating model quantities are
#' passed to MPs (`DataOM`). See [OMControl].
#'
#' ## Reference points
#'
#' MSY reference points ([CalcMSY()]) and the per-recruit reference points
#' F0.1, Fmax, Fx%SPR, Fmed, Fcrash, and SPRcrash ([CalcRefPoints()]) are
#' calculated from equilibrium per-recruit dynamics with no spatial
#' structure: the population is treated as a single unit, without areas or
#' movement. In a multi-area operating model the historical and projected
#' dynamics are spatial, and the realised fishing mortality depends on the
#' distribution of the population and fishing effort among areas (spatial
#' targeting, closures, and movement), so fishing at `FMSY` (e.g. with
#' `refFMSY`) need not give `SB/SBMSY = 1`. Which reference points are
#' calculated is set by `control` (see [SimControl()]).
#'
#' @return
#' - If `OM` is an [om-class] object: a [hist-class] object.
#' - If `OM` is an [OM-legacy-class] object: a [Hist-legacy-class] object.
#'
#' @seealso [OM()], [runMSE()]
#'
#' @examples
#' # Simulate using the default example OM
#' hist <- Simulate(nSim = 2)
#'
#' \donttest{
#' # Simulate with specific options
#' hist <- Simulate(
#'   OM      = SingleStockOM,
#'   nSim    = 2,
#'   control = SimControl(RefLandings = TRUE, GenerateData = FALSE),
#'   silent  = TRUE
#' )
#' }
#'
#' @export
#' @seealso openMSE Technical Manual: [Running the Simulation](https://docs.openmse.com/concept-simulate-project.html), [Historical Population Dynamics](https://docs.openmse.com/tech-historical.html)
Simulate <- function(OM           = NULL,
                     parallel     = FALSE,
                     silent       = FALSE,
                     nSim         = NULL,
                     nsim         = NULL,
                     control      = SimControl(),
                     Reduce       = TRUE,
                     refpointsMSY = NULL,
                     ...) {

  if (is.null(OM))
    OM <- MSEtool::SingleStockOM

  if (inherits(OM, 'hist')) 
    OM <- OM@OM
    
  if (inherits(OM, 'om'))
    return(
      .SimulateOM(OM           = OM,
                  parallel     = parallel,
                  silent       = silent,
                  nSim         = nSim,
                  control      = control,
                  Reduce       = Reduce,
                  refpointsMSY = refpointsMSY,
                  ...)
    )

  if (!is.null(nSim) && is.null(nsim))
    nsim <- nSim

  SimulateOM(OM       = OM,
             parallel = parallel,
             silent   = silent,
             nsim     = nsim)
}
