#' Optimise fleet effort to match TAC (single-stock)
#'
#' Calculates fleet-specific effort that achieves target removals (TAC) for a
#' single-complex (single-stock) model. For multi-complex models this is
#' still the underlying per-complex solver, called once per complex by
#' `.SolveEffortByComplex()` from within `.OptEffortChoke()`.
#'
#' @param Proj `hist-class` object containing projected effort and fishery
#'   dynamics.
#' @param Year Integer. Current projection year.
#' @param TSIndex Integer. Time-step index of `Year` in
#'   `c(YearsHist, YearsProj)`.
#' @param sim Integer. Simulation index.
#' @param TAC_by_Complex Named list of numeric vectors (length `nFleet`), one
#'   per complex. `NULL` entries indicate no TAC constraint for that complex,
#'   in which case the effort in `Proj@Effort` at `TSIndex` is returned.
#' @param TACType_by_Complex Character vector (length `nComplex`).
#'   `"Removals"` or `"Landings"` for each complex.
#' @param MaxFleetEffort Numeric vector (length `nFleet`). Optional per-fleet
#'   effort ceiling from effort advice; `NA` entries impose no ceiling.
#'   Fleets whose ceiling is exactly zero are excluded from optimisation.
#' @param EffortMax Numeric vector (length `nFleet`), or `NULL`. Each fleet's
#'   `Effort@Maximum` at this time step (`.FleetMaximumEffort()`); `NA`
#'   entries impose no maximum.
#' @param cx Integer. Index of the complex to solve against, within
#'   `TAC_by_Complex` and the rows of the catch matrix. Default `1`. Values
#'   other than `1` are used when solving each complex separately to find the
#'   effort at which it reaches its own TAC.
#' @param Effort_start Numeric vector (length `nFleet`), or `NULL` (default) to
#'   start from the previous time step's effort. Supplies a warm start when this
#'   solve is nested inside an outer optimiser that re-solves a nearly identical
#'   problem each call - see `.OptEffortChoke()`.
#' @param reltol Numeric. Convergence tolerance relative to each fleet's TAC:
#'   the solve has converged when `|TAC - catch| < reltol * TAC` for every active
#'   fleet, which does not depend on the units catch is measured in. `NULL`
#'   uses the default `1e-5`.
#' @param minEffort Numeric scalar. Floor substituted for near-zero effort
#'   values throughout; prevents log-scale arithmetic from collapsing to
#'   `-Inf`. Default `1e-8`.
#' @param maxIter Integer. Maximum Newton-Raphson iterations before the BFGS
#'   fallback is attempted. Default `100`.
#' @param max_log_step Numeric scalar. Maximum permitted log-scale step size
#'   per fleet per Newton-Raphson iteration. Caps multiplicative effort changes
#'   at `exp(max_log_step)` per iteration, preventing runaway effort when the
#'   Jacobian is near-singular (e.g. depleted stock). Default `log(10)`
#'   (i.e. at most a 10× change per iteration).
#' @param maxEffort Numeric scalar. Backstop upper bound on any fleet's
#'   effort, used only where `.MaxUsefulEffort()` cannot be computed. Default
#'   `1e6`.
#'
#' ## Effort ceiling.
#'
#' Each fleet's ceiling is `.EffortCeiling()`: the lowest of the effort at
#' which the fleet alone reaches `maxF` in every area it fishes, its
#' `EffortMax`, and its `MaxFleetEffort`. Effort is clamped to the ceiling at
#' every step. A fleet that cannot catch its TAC at its ceiling fishes at the
#' ceiling; every other fleet still catches its own TAC.
#'
#' Effort is solved on the log scale so that candidate values are always
#' positive. The workflow is:
#'
#' 1. **Single active fleet**: `stats::optimize()` over the log-scale
#'    multiplier, with an automatic bracket search that detects whether the
#'    TAC is achievable within `maxEffort`.
#' 2. **Multiple active fleets**: an informed proportional rescale of the
#'    starting effort (see below), then diagonal Newton-Raphson with a
#'    full-Jacobian fallback, each step protected by a backtracking line
#'    search (see below). Effort values are clamped to `[minEffort,
#'    maxEffort]` throughout to prevent divergence when biomass is low.
#' 3. **`stats::optim()` (BFGS) fallback**: attempted whenever Newton-Raphson
#'    does not converge, unless the reason is a genuine effort ceiling
#'    (see "Saturation vs. stall" below). A solver stall is not evidence the
#'    TAC is unreachable, so it always gets a further, less-local search
#'    before the solve is given up on. Effort is bounded by the fleet
#'    ceilings, and the BFGS solution is kept only if it reduces the squared
#'    residual of the Newton-Raphson solution.
#'
#' ## Fleets that cannot reach their TAC.
#'
#' With multiple active fleets, each fleet's catch is first calculated at its
#' own ceiling with the other TAC fleets at minimum effort, the most catch it
#' can take. A fleet still short of its TAC there starts frozen at its ceiling;
#' if every fleet is short, all are returned at their ceiling as saturated,
#' without iterating. The remaining fleets are solved with the
#' frozen ones fixed (Newton-Raphson, then BFGS over the free fleets only). A
#' frozen fleet that then catches more than its TAC is released and the free
#' fleets are solved again, at most once per fleet.
#'
#' ## Warm-start rescale.
#' 
#' The Newton-Raphson loop starts from the previous
#' time step's effort (`Effort_start`, or `Proj@Effort[sim, TSIndex - 1L, ]`).
#'
#' ## Backtracking line search 
#' 
#' Each Newton-Raphson step (diagonal or full
#' Jacobian) is accepted only if it does not increase the total squared
#' residual across active fleets. 
#'
#' ## Saturation vs. stall  
#' 
#' Two distinct situations freeze a fleet out of
#' further iteration, and are tracked separately:
#'   * *Ceiling*: either (a) the fleet's effort reaches `99%` of
#'     its effort ceiling while its TAC
#'     residual remains positive, or (b) after backtracking fails, the
#'     fleet's Jacobian entry is flat (`flat_grad`: near-zero derivative with
#'     a large residual). Both mean catch has genuinely stopped responding to
#'     this fleet's effort, ie biology-driven saturation.
#'   * *Stall*:  after backtracking fails and no fleet shows a flat
#'     gradient, the fleet with the largest residual is frozen instead. The
#'     Jacobian said effort should still matter, but the step search
#'     couldn't find an improving direction, ie a local solver difficulty, not
#'     evidence the TAC is unreachable. These fleets still get a global BFGS
#'     attempt before the solve is reported as failed.
#'
#' The `saturated` return value is `TRUE` when every fleet still short of its
#' TAC was frozen for a ceiling reason, or when a joint `1%` increase in the
#' effort of all TAC fleets adds no catch (e.g. the `maxF` cap binds and
#' effort only moves catch between fleets). A stall otherwise is
#' reported as `converged = FALSE, saturated = FALSE`, a genuine solver
#' failure worth surfacing (see `.LogEffortConvergence()`), as distinct from
#' an expected, biomass-driven TAC shortfall.
#'
#' @param max_backtrack Integer. Number of times a rejected Newton-Raphson
#'   step is halved (in log-effort space) before it is treated as a stall.
#'   Default `6` (i.e. steps as small as `1/64` of the original are tried).
#'
#' @return A list with:
#'   * `Effort` - numeric vector of length `nFleet` giving optimised effort
#'     per fleet. Fleets with no TAC (`NA`) keep the effort already set for
#'     this time step in `Proj@Effort`: their effort advice, else last year's
#'     effort. A fleet that cannot reach its TAC is at its effort ceiling.
#'   * `converged` - `TRUE` if the solve met `reltol`, `FALSE` if not,
#'     `NA` if there was no active TAC to solve for.
#'   * `saturated` - `TRUE` if the TAC was unachievable within the effort
#'     ceiling (see "Saturation vs. stall" above) — `FALSE` for an
#'     unresolved solver stall, even though `converged` is also `FALSE` in
#'     that case.
#'   * `TAC`, `Catch` - numeric vectors (length `nFleet`, `NA` outside
#'     `pos_idx`) giving the target and achieved catch at the returned
#'     `Effort`.
#'   * `AtCeiling` - logical vector (length `nFleet`), `TRUE` for fleets with a
#'     TAC whose effort is at their ceiling.
#'
#'   `.CalcFisheryDynamics()`
#'   overwrites `Hist@Effort` with the effort implied by the F actually
#'   realised, so where the `maxF` cap binds the reported effort corresponds
#'   to the capped F. See that function's
#'   `DoBackCalcEffort`.
#'
#' @keywords internal
.OptEffortSingleStock <- function(Proj,
                                  Year,
                                  TSIndex,
                                  sim,
                                  TAC_by_Complex,
                                  TACType_by_Complex,
                                  TACUnit_by_Complex,
                                  MaxFleetEffort = NULL,
                                  EffortMax     = NULL,
                                  cx            = 1L,
                                  Effort_start  = NULL,
                                  minEffort     = 1e-8,
                                  reltol        = 1e-5,
                                  maxIter       = 100,
                                  max_log_step  = log(10),
                                  maxEffort = 1e6,
                                  max_backtrack = 6) {

  nFleet   <- nFleet(Proj)
  if (is.null(reltol)) reltol <- 1e-5

  if (is.null(MaxFleetEffort))
    MaxFleetEffort <- rep(NA_real_, nFleet)

  # fleets without a TAC fish this step's effort (`.SetCarryForwardEffort()`, effort advice)
  Effort_fixed <- Proj@Effort[sim, TSIndex, ]
  Prev         <- Proj@Effort[sim, TSIndex - 1L, ]
  Effort_fixed[!is.finite(Effort_fixed)] <- Prev[!is.finite(Effort_fixed)]

  # TAC fleets start from the previous solution when one is supplied
  Effort_ref <- if (is.null(Effort_start)) Prev else Effort_start

  maxEffort_fl <- .EffortCeiling(Proj, sim, TSIndex, MaxFleetEffort, EffortMax, maxEffort)

  AtCeilingOut <- function(Effort, idx) {
    out <- rep(FALSE, nFleet)
    out[idx] <- Effort[idx] >= maxEffort_fl[idx] * 0.99
    out
  }

  tac_vec <- TAC_by_Complex[[cx]]

  if (is.null(tac_vec))
    return(list(Effort = Effort_fixed, converged = NA, saturated = FALSE,
                TAC = rep(NA_real_, nFleet), Catch = rep(NA_real_, nFleet),
                AtCeiling = rep(FALSE, nFleet)))

  BindingTAC <- tac_vec
  pos_idx    <- which(is.finite(BindingTAC) & BindingTAC > 0)
  zero_idx   <- which(is.finite(BindingTAC) & BindingTAC == 0)

  Effort_base           <- Effort_fixed
  Effort_base[pos_idx]  <- pmax(Effort_ref[pos_idx], minEffort)
  Effort_base[zero_idx] <- 0
  Effort_curr           <- Effort_base

  has_ceiling <- !is.na(MaxFleetEffort)
  if (any(has_ceiling))
    Effort_curr[has_ceiling] <- pmin(Effort_curr[has_ceiling],
                                     MaxFleetEffort[has_ceiling])

  ceiling_zero <- has_ceiling & MaxFleetEffort <= 0
  Effort_curr[ceiling_zero] <- 0
  pos_idx <- setdiff(pos_idx, which(ceiling_zero))

  if (length(pos_idx) == 0L) {
    Catch_out <- rep(NA_real_, nFleet)
    Catch_out[zero_idx] <- 0
    Catch_out[ceiling_zero] <- 0
    return(list(Effort = Effort_curr, converged = NA, saturated = FALSE,
                TAC = BindingTAC, Catch = Catch_out, AtCeiling = rep(FALSE, nFleet)))
  }

  if (length(pos_idx) == 1L) {
    fl  <- pos_idx[1L]
    tac <- BindingTAC[fl]

    catch_fl <- function(log_scale) {
      .OptSingleFleetCatch(log_scale, Effort_base, Proj, sim, TSIndex,
                          Year, TACType_by_Complex, TACUnit_by_Complex, fl,
                          cx = cx)
    }

    TAC_out <- rep(NA_real_, nFleet); TAC_out[fl] <- tac
    max_log <- log(maxEffort_fl[fl] / Effort_base[fl])
    log_lo  <- log(minEffort)
    log_hi  <- min(0, max_log)

    if (catch_fl(log_hi) > tac) {
      log_lo <- log_hi - log(10)
      while (catch_fl(log_lo) > tac && log_lo > log(minEffort))
        log_lo <- log_lo - log(10)
    } else {
      while (catch_fl(log_hi) < tac && log_hi < max_log)
        log_hi <- min(log_hi + log(10), max_log)

      if (catch_fl(log_hi) < tac) {
        Effort_curr[fl] <- maxEffort_fl[fl]
        Catch_out <- rep(NA_real_, nFleet); Catch_out[fl] <- catch_fl(max_log)
        return(list(Effort = Effort_curr, converged = FALSE, saturated = TRUE,
                    TAC = TAC_out, Catch = Catch_out,
                    AtCeiling = AtCeilingOut(Effort_curr, fl)))
      }
    }

    Resid <- function(ls) (catch_fl(ls) - tac) / tac
    f_lo  <- Resid(log_lo)
    f_hi  <- Resid(log_hi)

    log_best <- NA_real_
    if (is.finite(f_lo) && is.finite(f_hi) && f_lo <= 0 && f_hi >= 0) {
      root <- tryCatch(stats::uniroot(Resid, c(log_lo, log_hi), f.lower = f_lo, f.upper = f_hi,
                                      tol = 1e-10, maxiter = 200),
                       error = function(e) NULL)
      if (!is.null(root)) log_best <- root$root
    }

    if (!is.finite(log_best) || abs(Resid(log_best)) > reltol) {
      opt <- optimize(function(ls) Resid(ls)^2, interval = c(log_lo, log_hi), tol = 1e-8)
      if (!is.finite(log_best) || abs(Resid(opt$minimum)) < abs(Resid(log_best)))
        log_best <- opt$minimum
    }
    Effort_curr[fl] <- min(Effort_base[fl] * exp(log_best), maxEffort_fl[fl])

    Catch_out <- rep(NA_real_, nFleet); Catch_out[fl] <- catch_fl(log(Effort_curr[fl] / Effort_base[fl]))
    converged <- is.finite(Catch_out[fl]) && abs(Catch_out[fl] - tac) <= reltol * tac
    return(list(Effort = Effort_curr, converged = converged, saturated = FALSE,
                TAC = TAC_out, Catch = Catch_out,
                AtCeiling = AtCeilingOut(Effort_curr, fl)))
  }

  tol_vec <- pmax(reltol * abs(BindingTAC[pos_idx]), .Machine$double.eps)

  clamp_effort <- function(e, idx) pmin(pmax(e, minEffort), maxEffort_fl[idx])
  clamp_step   <- function(s) pmax(pmin(s, max_log_step), -max_log_step)

  residual_fn <- function(Effort_vec) {
    Proj     <- .WriteStateToProj(Proj, sim, TSIndex, Effort = Effort_vec)
    CatchMat <- .CalcFleetCatch(Proj, sim, TSIndex, Year, TACType_by_Complex,
                               TACUnit_by_Complex)[cx, ]
    (BindingTAC - CatchMat)[pos_idx]
  }

  OutputList <- function(Effort_out, residual_out, converged, saturated) {
    TAC_out   <- rep(NA_real_, nFleet); TAC_out[pos_idx]   <- BindingTAC[pos_idx]
    Catch_out <- rep(NA_real_, nFleet); Catch_out[pos_idx] <- BindingTAC[pos_idx] - residual_out
    if (length(zero_idx))  Catch_out[zero_idx]      <- 0
    if (any(ceiling_zero)) Catch_out[ceiling_zero]   <- 0
    list(Effort = Effort_out, converged = converged, saturated = saturated,
         TAC = TAC_out, Catch = Catch_out, AtCeiling = AtCeilingOut(Effort_out, pos_idx))
  }

  Effort_curr[pos_idx] <- clamp_effort(Effort_curr[pos_idx], pos_idx)

  # A fleet short of its TAC at its ceiling with the other TAC fleets at minimum effort cannot reach it;
  # only fleets short with every fleet at its ceiling can be
  Effort_cap          <- Effort_curr
  Effort_cap[pos_idx] <- maxEffort_fl[pos_idx]
  residual_all        <- residual_fn(Effort_cap)
  short_cap           <- is.finite(residual_all) & residual_all > tol_vec
  if (any(short_cap) && length(pos_idx) > 1L) {
    Effort_min          <- Effort_curr
    Effort_min[pos_idx] <- minEffort
    for (k in which(short_cap)) {
      E <- Effort_min
      E[pos_idx[k]] <- maxEffort_fl[pos_idx[k]]
      r <- residual_fn(E)[k]
      short_cap[k] <- is.finite(r) && r > tol_vec[k]
    }
  }
  if (all(short_cap))
    return(OutputList(Effort_cap, residual_all, converged = FALSE, saturated = TRUE))

  # Backtracking line search: halves a proposed log-scale step (for the
  # active fleets) up to `max_backtrack` times until it reduces the total
  # squared residual, or gives up.
  .BacktrackStep <- function(log_step, active_idx_pos, curr_ss) {
    step <- log_step
    for (b in seq_len(max_backtrack + 1L)) {
      Eff_try <- clamp_effort(Effort_curr[active_idx_pos] * exp(step), active_idx_pos)

      Effort_test                <- Effort_curr
      Effort_test[active_idx_pos] <- Eff_try
      residual_test               <- residual_fn(Effort_test)
      test_ss                     <- sum(residual_test[active]^2)

      if (is.finite(test_ss) && test_ss <= curr_ss)
        return(list(improved = TRUE, Effort = Eff_try))

      step <- step / 2
    }
    list(improved = FALSE, Effort = Effort_curr[active_idx_pos])
  }

  ceiling_fleets <- short_cap   # frozen at the effort ceiling
  Effort_curr[pos_idx[ceiling_fleets]] <- maxEffort_fl[pos_idx[ceiling_fleets]]

  for (pass in seq_along(pos_idx)) {

    stalled_fleets <- logical(length(pos_idx))  # frozen: local step failed, no ceiling hit
    free <- !ceiling_fleets

    # Informed warm-start rescale
    # A large, simultaneous multi-fleet TAC change can require the solver
    # to find a joint root far from the previous time step's effort. Rescale
    # the free fleets together by the ratio of their total target TAC to
    # their total catch at the starting effort, on the log scale, before any
    # Newton-Raphson iteration. Only kept if it reduces their squared residual.
    residual0    <- residual_fn(Effort_curr)
    catch0       <- BindingTAC[pos_idx] - residual0
    total_tac    <- sum(BindingTAC[pos_idx][free])
    total_catch0 <- sum(pmax(catch0[free], 0))
    if (is.finite(total_catch0) && total_catch0 > 0 && total_tac > 0) {
      rescale <- clamp_step(log(total_tac / total_catch0))
      if (abs(rescale) > 1e-6) {
        free_idx    <- pos_idx[free]
        Effort_test <- Effort_curr
        Effort_test[free_idx] <- clamp_effort(Effort_curr[free_idx] * exp(rescale), free_idx)
        residual_rescaled <- residual_fn(Effort_test)
        if (is.finite(sum(residual_rescaled[free]^2)) &&
            sum(residual_rescaled[free]^2) < sum(residual0[free]^2))
          Effort_curr <- Effort_test
      }
    }

    for (iter in seq_len(maxIter)) {

      # Freeze free fleets that have reached their ceiling while still short
      effort_at_cap <- Effort_curr[pos_idx] >= maxEffort_fl[pos_idx] * 0.99
      if (any(effort_at_cap & !ceiling_fleets)) {
        res_check <- residual_fn(Effort_curr)
        still_under <- effort_at_cap & (res_check > tol_vec)
        if (any(still_under))
          ceiling_fleets <- ceiling_fleets | still_under
      }

      active <- !(ceiling_fleets | stalled_fleets)
      if (!any(active)) break

      residual <- residual_fn(Effort_curr)
      curr_ss  <- sum(residual[active]^2)

      if (all(abs(residual[active]) < tol_vec[active])) break

      # -- Diagonal Jacobian step, with backtracking --
      deltaF      <- pmax(Effort_curr[pos_idx] * 1e-4, 1e-8)
      Effort_pert <- Effort_curr
      Effort_pert[pos_idx[active]] <- Effort_curr[pos_idx[active]] + deltaF[active]
      residual_pert <- residual_fn(Effort_pert)

      J_diag    <- (residual - residual_pert) / deltaF
      flat_grad <- active & (abs(J_diag) < 1e-6) & (abs(residual) > tol_vec)
      tiny      <- abs(J_diag) < 1e-8
      J_diag[tiny] <- sign(J_diag[tiny]) * 1e-8
      J_diag[J_diag == 0] <- 1e-8

      log_step0 <- clamp_step(residual[active] / (J_diag[active] * Effort_curr[pos_idx[active]]))
      diag_result <- .BacktrackStep(log_step0, pos_idx[active], curr_ss)

      if (diag_result$improved) {
        Effort_curr[pos_idx[active]] <- diag_result$Effort
        next
      }

      # -- Full Jacobian step, with backtracking --
      nF_active  <- sum(active)
      active_idx <- which(active)
      J          <- matrix(0, nrow = nF_active, ncol = nF_active)
      diag(J)    <- J_diag[active]

      for (k in seq_len(nF_active)) {
        fleet_k                <- pos_idx[active_idx[k]]
        deltaF_k               <- max(Effort_curr[fleet_k] * 1e-4, 1e-8)
        Effort_pert_k          <- Effort_curr
        Effort_pert_k[fleet_k] <- Effort_curr[fleet_k] + deltaF_k
        res_pert_k             <- residual_fn(Effort_pert_k)
        J[, k]                 <- (residual[active] - res_pert_k[active]) / deltaF_k
      }

      delta_active <- tryCatch(
        solve(J, residual[active]),
        error = function(e) residual[active] / J_diag[active]
      )

      log_step_full0 <- clamp_step(delta_active / Effort_curr[pos_idx[active]])
      full_result    <- .BacktrackStep(log_step_full0, pos_idx[active], curr_ss)

      if (full_result$improved) {
        Effort_curr[pos_idx[active]] <- full_result$Effort
      } else {
        # Neither the diagonal nor the (repeatedly halved) full Newton step
        # could improve on the current residual. Two distinct causes land
        # here, and only one is a real ceiling:
        #  - flat_grad: catch genuinely stopped responding to this fleet's
        #    effort (zero derivative with residual still large)
        #  - no flat_grad fleet to blame: the Jacobian says effort should
        #    still matter, but even a repeatedly-halved step couldn't find an
        #    improving direction. A genuine local solver difficulty,
        #    not evidence the TAC is unreachable, so the worst-residual fleet
        #    is frozen as *stalled* (not ceiling) and a global BFGS search is
        #    still attempted below before this is reported as a failure.
        if (any(flat_grad)) {
          ceiling_fleets <- ceiling_fleets | flat_grad
        } else {
          worst <- which.max(abs(residual) * as.numeric(active))
          stalled_fleets[worst] <- TRUE
        }
      }
    }

    final_residual <- residual_fn(Effort_curr)
    free <- !ceiling_fleets

    # BFGS fallback over the free fleets, with ceiling fleets held at their
    # ceiling so a reachable fleet is never traded off against one that isn't
    if (any(free) && !all(abs(final_residual[free]) < tol_vec[free])) {
      free_idx <- pos_idx[free]
      bfgs_effort <- function(log_scale_vec) {
        Eff_test           <- Effort_curr
        Eff_test[free_idx] <- clamp_effort(Effort_base[free_idx] * exp(log_scale_vec), free_idx)
        Eff_test
      }
      obj_bfgs <- function(log_scale_vec) sum(residual_fn(bfgs_effort(log_scale_vec))[free]^2)

      par_init <- log(pmax(Effort_curr[free_idx], minEffort) /
                        pmax(Effort_base[free_idx], minEffort))
      par_init[!is.finite(par_init)] <- 0

      opt <- optim(par_init, obj_bfgs,
                   method  = "BFGS",
                   control = list(maxit = 200))

      # keep the BFGS solution only if it improves on Newton-Raphson
      Effort_bfgs   <- bfgs_effort(opt$par)
      residual_bfgs <- residual_fn(Effort_bfgs)
      if (is.finite(sum(residual_bfgs[free]^2)) &&
          sum(residual_bfgs[free]^2) < sum(final_residual[free]^2)) {
        Effort_curr    <- Effort_bfgs
        final_residual <- residual_bfgs
      }
    }

    # Release ceiling fleets the others now leave room for: they overcatch
    release <- ceiling_fleets & final_residual < -tol_vec
    if (!any(release)) break
    ceiling_fleets <- ceiling_fleets & !release
  }

  converged      <- all(abs(final_residual) < tol_vec)
  still_bad      <- abs(final_residual) >= tol_vec
  saturated_flag <- !converged && all(ceiling_fleets[still_bad] & final_residual[still_bad] > 0)
  # short fleets whose joint effort increase adds no catch (e.g. maxF binds) are saturated, not stalled
  if (!converged && !saturated_flag && all(final_residual[still_bad] > 0)) {
    Effort_up          <- Effort_curr
    Effort_up[pos_idx] <- clamp_effort(Effort_curr[pos_idx] * 1.01, pos_idx)
    Gain <- sum(final_residual - residual_fn(Effort_up))
    saturated_flag <- is.finite(Gain) && Gain <= sum(tol_vec)
  }

  if (any(has_ceiling))
    Effort_curr[has_ceiling] <- pmin(Effort_curr[has_ceiling],
                                     MaxFleetEffort[has_ceiling])

  OutputList(Effort_curr, final_residual, converged, saturated_flag)
}
