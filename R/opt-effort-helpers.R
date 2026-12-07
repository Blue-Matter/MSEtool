
.LOG_DELTA_CAP <- log(10)

.GetLogDeltaCapComplex <- function(Proj, sim, Complexes, TruncSD = 2) {
  nF   <- nFleet(Proj)
  nC   <- length(Complexes)
  cap  <- matrix(.LOG_DELTA_CAP, nF, nC)

  Cov <- Proj@OM@StockTargeting@Covariance  # [sim, stock, stock, fleet]
  if (is.null(Cov)) return(cap)

  sim_cov <- if (dim(Cov)[1] == 1L) 1L else sim

  for (fl in seq_len(nF)) {
    var_s <- diag(Cov[sim_cov, , , fl])
    for (cx in seq_len(nC)) {
      var_cx <- max(pmax(var_s[Complexes[[cx]]], 0))
      cap_cx <- TruncSD * sqrt(var_cx)
      if (is.finite(cap_cx))
        cap[fl, cx] <- cap_cx
    }
  }
  cap
}

# Historical mean log targeting of each complex, centred over each fleet's active complexes
.GetLogDeltaCentreComplex <- function(Proj, sim, Complexes, active_complex) {
  nF     <- nrow(active_complex)
  centre <- matrix(0, nF, length(Complexes))
  Mean   <- Proj@OM@StockTargeting@Mean  # [sim, stock, fleet]
  if (is.null(Mean)) return(centre)

  sim_m <- if (dim(Mean)[1] == 1L) 1L else sim
  for (fl in seq_len(nF)) {
    for (cx in seq_along(Complexes)) {
      m <- Mean[sim_m, Complexes[[cx]], min(fl, dim(Mean)[3])]
      m <- m[is.finite(m) & m > 0]
      if (length(m)) centre[fl, cx] <- mean(log(m))
    }
    active <- active_complex[fl, ]
    if (any(active))
      centre[fl, active] <- centre[fl, active] - mean(centre[fl, active])
  }
  centre
}

.MaxUsefulEffort <- function(Proj, sim, TSIndex, headroom = 10) {

  Misc <- Proj@Misc
  maxF <- Misc$maxF
  if (!length(maxF) || !is.finite(maxF) || maxF <= 0)
    return(NULL)

  q    <- Misc$Catchability     # Sim, Stock, Year, Fleet
  Dist <- Proj@Distribution     # Sim, Year, Fleet, Area
  RS   <- Misc$RelSize          # Sim, Area
  if (is.null(q) || is.null(Dist) || is.null(RS)) 
    return(NULL)

  nF <- nFleet(Proj)
  nS <- nStock(Proj)
  nA <- nArea(Proj)

  dens <- as.logical(Misc$Mode)
  if (length(dens) != nF) 
    dens <- rep(FALSE, nF)

  targ <- if (isTRUE(as.integer(Misc$StockTargetingFlag) == 1L))
    Misc$StockTargeting else NULL   # Sim, Stock, Fleet, Year

  # arrays may be broadcast over sim
  si <- function(A, d = 1L) min(sim, dim(A)[d])

  out <- rep(NA_real_, nF)

  for (fl in seq_len(nF)) {
    d <- Dist[si(Dist), TSIndex, fl, ]
    if (!any(is.finite(d) & d > 0) && TSIndex > 1L)
      d <- Dist[si(Dist), TSIndex - 1L, fl, ]

    w <- if (isTRUE(dens[fl]))
      1 / pmax(RS[si(RS), ], .Machine$double.eps) else rep(1, nA)

    ok <- is.finite(d) & d > 0
    if (!any(ok)) next

    best <- NA_real_
    for (st in seq_len(nS)) {
      qq <- q[si(q), st, TSIndex, fl]
      if (!is.finite(qq) || qq <= 0) next
      tg <- if (is.null(targ)) 1 else targ[si(targ), st, fl, TSIndex]
      if (!is.finite(tg) || tg <= 0) next
      best <- max(best, maxF / (qq * tg * d[ok] * w[ok]), na.rm = TRUE)
    }
    out[fl] <- best
  }

  headroom * out
}

# Per-fleet `Effort@Maximum` at this time step; NA where none is set
.FleetMaximumEffort <- function(Proj, sim, TSIndex) {
  FleetList <- Proj@OM@Fleet[[1]]
  out <- rep(NA_real_, length(FleetList))
  for (fl in seq_along(FleetList)) {
    Max <- FleetList[[fl]]@Effort@Maximum
    if (is.null(Max)) next
    if (is.null(dim(Max))) Max <- matrix(Max, 1, 1)
    out[fl] <- Max[min(sim, nrow(Max)), min(TSIndex, ncol(Max))]
  }
  out
}

# Effort ceiling per fleet for a TAC solve: the lowest of the effort at which
# the fleet alone reaches maxF, the fleet's maximum effort, and effort advice
.EffortCeiling <- function(Proj, sim, TSIndex, MaxFleetEffort = NULL,
                           EffortMax = NULL, maxEffort = 1e6) {
  nF   <- nFleet(Proj)
  ceil <- rep(maxEffort, nF)
  useful <- .MaxUsefulEffort(Proj, sim, TSIndex, headroom = 1)
  if (!is.null(useful)) {
    ok <- is.finite(useful) & useful > 0
    ceil[ok] <- pmin(ceil[ok], useful[ok])
  }
  for (cap in list(EffortMax, MaxFleetEffort)) {
    if (is.null(cap)) next
    ok <- is.finite(cap)
    ceil[ok] <- pmin(ceil[ok], cap[ok])
  }
  ceil
}

.ApplyEffortCeiling <- function(Effort, MaxFleetEffort) {
  if (is.null(MaxFleetEffort)) return(Effort)
  has_ceiling <- !is.na(MaxFleetEffort)
  if (any(has_ceiling))
    Effort[has_ceiling] <- pmin(Effort[has_ceiling], MaxFleetEffort[has_ceiling])
  Effort
}

.WriteStateToProj <- function(Proj, sim, TSIndex, Effort, Delta = NULL) {
  Proj@Effort[sim, TSIndex, ] <- Effort
  
  if (!is.null(Delta))
    Proj@Misc$StockTargeting[sim, , , TSIndex] <- t(Delta)
  Proj
}


.OptSingleFleetCatch <- function(log_scale, Effort_base, Proj, sim, TSIndex,
                                Year, TACType_by_Complex, TACUnit_by_Complex,
                                fl, cx = 1L) {
  Eff <- Effort_base
  Eff[fl] <- Effort_base[fl] * exp(log_scale)
  Proj <- .WriteStateToProj(Proj, sim, TSIndex, Effort = Eff)
  .CalcFleetCatch(Proj, sim, TSIndex, Year, TACType_by_Complex,
                 TACUnit_by_Complex)[cx, fl]
}


# Effort at which each complex reaches its own TAC
#
# Solves, for every complex with a TAC, the fleet effort at which that
# complex's catch equals it.
.SolveEffortByComplex <- function(Proj, Year, TSIndex, sim,
                                  TAC_by_Complex,
                                  TACType_by_Complex,
                                  TACUnit_by_Complex,
                                  MaxFleetEffort = NULL,
                                  Effort_start = NULL,
                                  ...) {

  nComplex <- length(TAC_by_Complex)
  nFleet   <- nFleet(Proj)

  out          <- matrix(NA_real_, nrow = nComplex, ncol = nFleet)
  converged_cx <- rep(NA, nComplex)
  saturated_cx <- rep(NA, nComplex)

  for (cx in seq_len(nComplex)) {
    if (is.null(TAC_by_Complex[[cx]])) next

    start_cx <- if (is.null(Effort_start)) NULL else Effort_start[cx, ]
    if (!is.null(start_cx) && !any(is.finite(start_cx))) start_cx <- NULL
    if (!is.null(start_cx)) {
      miss <- !is.finite(start_cx)
      start_cx[miss] <- Proj@Effort[sim, TSIndex, miss]
    }

    solved <- .OptEffortSingleStock(
      Proj               = Proj,
      Year               = Year,
      TSIndex            = TSIndex,
      sim                = sim,
      TAC_by_Complex     = TAC_by_Complex,
      TACType_by_Complex = TACType_by_Complex,
      TACUnit_by_Complex = TACUnit_by_Complex,
      MaxFleetEffort     = MaxFleetEffort,
      cx                 = cx,
      Effort_start       = start_cx,
      ...
    )
    out[cx, ]        <- solved$Effort
    # a fleet without a TAC in this complex is not limited by it
    out[cx, !is.finite(TAC_by_Complex[[cx]])] <- NA
    converged_cx[cx] <- solved$converged
    saturated_cx[cx] <- solved$saturated
  }

  attr(out, "converged") <- converged_cx
  attr(out, "saturated") <- saturated_cx
  out
}

# Combine per-complex efforts into one effort per fleet
#
# Compliance sets how far a fleet respects each complex's TAC as a cap.
# Full compliance stops the fleet at the first TAC reached; zero compliance
# lets it run until the last TAC is reached, overshooting the tighter ones.
#
# \deqn{E^*_f = \min_c \left[ \kappa_{fc} E_{fc} +
#   (1 - \kappa_{fc}) \max_c E_{fc} \right]}
.CombineEffortByCompliance <- function(EffortByComplex, Compliance, default = 1)
  .BlendEffortByCompliance(EffortByComplex, Compliance, default)$Effort

# also returns the complex whose blended effort binds each fleet
.BlendEffortByCompliance <- function(EffortByComplex, Compliance, default = 1) {

  nFleet  <- ncol(EffortByComplex)
  out     <- rep(NA_real_, nFleet)
  binding <- rep(NA_integer_, nFleet)

  for (fl in seq_len(nFleet)) {
    E_c <- EffortByComplex[, fl]
    ok  <- which(is.finite(E_c))
    if (!length(ok)) next

    k <- Compliance[fl, ok]
    k[!is.finite(k)] <- default
    k <- pmin(pmax(k, 0), 1)

    E_max <- max(E_c[ok])
    Blend <- k * E_c[ok] + (1 - k) * E_max
    out[fl]     <- min(Blend)
    binding[fl] <- ok[which.min(Blend)]
  }

  list(Effort = out, Binding = binding)
}

.CalcFleetCatch <- function(Proj, sim, TSIndex, Year,
                           TACType_by_Complex,
                           TACUnit_by_Complex ) {
  
  Temp <- .CalcFisheryDynamics(Proj, 
                           Years=Year, 
                           Sims = sim, 
                           DoCalcSpawnProduction = 1,
                           DoCalcRecruitment = 1,
                           DoCalcNumberNext = 0,
                           DoCalcBiomass = 0,
                           DoCalcOverallF = 0,
                           InPlace = TRUE)
  
  .CatchMatrix(Temp, sim, TSIndex, TACType_by_Complex, TACUnit_by_Complex)
}


.CatchMatrix <- function(Temp, sim, TSIndex, TACType_by_Complex, TACUnit_by_Complex) {
  
  Complexes <- Temp@OM@Complexes
  nComplex  <- length(Complexes)
  nFleet    <- dim(Temp@Landings)[4]
  mat       <- matrix(0, nrow = nComplex, ncol = nFleet)
  
  for (i in seq_len(nComplex)) {
    stocks   <- Complexes[[i]]
    tac_type <- TACType_by_Complex[[i]]  
    tac_unit <- TACUnit_by_Complex[[i]] 
    
    for (fl in seq_len(nFleet)) {
      
      if (tac_unit[fl] == 'Biomass') {
        landings <- Temp@Landings[sim, stocks, TSIndex, fl, drop = FALSE]
        discards <- Temp@Discards[sim, stocks, TSIndex, fl, drop = FALSE]
      } else {
        landings <- purrr::map(Temp@LandingsAtAge[stocks], \(stock) {
          stock[sim, , TSIndex, fl, ,drop = FALSE] |>
          SumOverAge() |> SumOverArea()
        }) |> List2Array('Stock') |> SumOverStock()

        discards <- purrr::map(Temp@DiscardsAtAge[stocks], \(stock) {
          stock[sim, , TSIndex, fl, ,drop = FALSE] |>
            SumOverAge() |> SumOverArea()
        }) |> List2Array('Stock') |> SumOverStock()

      }
      
      if (tac_type[fl] == "Removals") {
        catch_val <- landings + discards
      } else {
        catch_val <- landings
      }
      
      mat[i, fl] <- SumOverStock(catch_val)
    }
  }
  mat
}

.GetActiveComplexes <- function(Proj, sim, TSIndex, Complexes, FleetNames,
                               n_recent = 5, tol = 1E-6) {

  nComplex <- length(Complexes)
  nFleet   <- length(FleetNames)
  active   <- matrix(FALSE, nFleet, nComplex,
                     dimnames = list(Fleet = FleetNames, Complex = names(Complexes)))

  recent_idx <- seq(max(1L, TSIndex - n_recent), TSIndex - 1)

  for (fl in seq_len(nFleet)) {
    for (cx in seq_len(nComplex)) {
      recent_mat <- Proj@Misc$StockTargeting[sim, Complexes[[cx]], fl, recent_idx, drop = FALSE]
      active[fl, cx] <- any(is.finite(recent_mat) & recent_mat > tol)
    }
  }

  active
}

# `Within` [nFleet x nStock]: each stock's share of its complex's weight
.ExpandComplexDelta <- function(DeltaComplex, Complexes, StockNames, Within = NULL) {
  DeltaStock <- matrix(1, nrow(DeltaComplex), length(StockNames),
                       dimnames = list(rownames(DeltaComplex), StockNames))
  for (cx in seq_along(Complexes))
    DeltaStock[, Complexes[[cx]]] <- DeltaComplex[, cx]
  if (!is.null(Within))
    DeltaStock <- DeltaStock * Within
  DeltaStock
}

.GeoMeanPositive <- function(d) {
  pos <- is.finite(d) & d > 0
  if (any(pos)) exp(mean(log(d[pos]))) else 0
}

# Stock weights relative to the geometric mean of the positive weights in their complex
.WithinComplexShare <- function(DeltaStock, Complexes) {
  Within <- matrix(1, nrow(DeltaStock), ncol(DeltaStock), dimnames = dimnames(DeltaStock))
  for (idx in Complexes) {
    if (length(idx) == 1L) next
    for (fl in seq_len(nrow(DeltaStock))) {
      gm <- .GeoMeanPositive(DeltaStock[fl, idx])
      if (gm > 0)
        Within[fl, idx] <- pmax(DeltaStock[fl, idx], 0, na.rm = TRUE) / gm
    }
  }
  Within
}

.PrepComplexTargetingState <- function(Proj, sim, TSIndex, Complexes, FleetNames,
                                      n_recent = 5) {

  nFleet   <- length(FleetNames)
  nComplex <- length(Complexes)

  active_complex <- .GetActiveComplexes(Proj, sim, TSIndex, Complexes, FleetNames, n_recent)

  STarget <- Proj@Misc$StockTargeting[sim, , , , drop = FALSE] |> abind::adrop(1)
  Delta_prev_stock <- t(STarget[, , TSIndex - 1, drop = FALSE] |> abind::adrop(3))  

  Delta_prev <- matrix(0, nFleet, nComplex,
                       dimnames = list(FleetNames, names(Complexes)))
  for (cx in seq_len(nComplex)) {
    stock_idx <- Complexes[[cx]]
    Delta_prev[, cx] <- if (length(stock_idx) == 1L) {
      Delta_prev_stock[, stock_idx]
    } else {
      apply(Delta_prev_stock[, stock_idx, drop = FALSE], 1, .GeoMeanPositive)
    }
  }
  for (fl in seq_len(nFleet))
    Delta_prev[fl, !active_complex[fl, ]] <- 0
  Within <- .WithinComplexShare(Delta_prev_stock, Complexes)

  log_delta_cap    <- .GetLogDeltaCapComplex(Proj, sim, Complexes)
  log_delta_centre <- .GetLogDeltaCentreComplex(Proj, sim, Complexes, active_complex)
  log_delta_prev   <- .GetLogDeltaPrev(Delta_prev, active_complex, log_delta_cap, log_delta_centre)

  # fleets whose targeting of every active complex has zero historical variance hold their weights
  free <- active_complex & log_delta_cap > 0
  active_fleets       <- which(apply(free, 1, any))
  active_complex_list <- purrr::map(active_fleets, \(fl) which(active_complex[fl, ]))

  list(
    active_complex      = active_complex,
    Delta_prev          = Delta_prev,
    Within              = Within,
    log_delta_prev      = log_delta_prev,
    log_delta_cap       = log_delta_cap,
    log_delta_centre    = log_delta_centre,
    active_fleets       = active_fleets,
    active_complex_list = active_complex_list
  )
}

.GetLogDeltaPrev <- function(Delta_prev, active_stock, log_delta_cap = NULL,
                             log_delta_centre = NULL) {

  ld <- matrix(0, nrow(Delta_prev), ncol(Delta_prev))
  if (is.null(log_delta_cap))
    log_delta_cap <- matrix(.LOG_DELTA_CAP, nrow(Delta_prev), ncol(Delta_prev))

  for (fl in seq_len(nrow(Delta_prev))) {
    active_s <- which(active_stock[fl, ])
    if (length(active_s) == 0L) next
    lv <- log(pmax(Delta_prev[fl, active_s], 1e-10))
    ld[fl, active_s] <- .ClampLogDelta(lv - mean(lv), log_delta_cap[fl, active_s],
                                       log_delta_centre[fl, active_s])
  }
  ld
}

.ClampLogDelta <- function(log_d, cap, centre = NULL) {
  if (is.null(centre)) centre <- 0
  pmin(pmax(log_d, centre - cap), centre + cap)
}

.CheckComplexTACAttainment <- function(Proj, sim, TSIndex, Year, Effort_final, Delta_final,
                                       TAC_by_Complex, TACType_by_Complex, TACUnit_by_Complex,
                                       EbyC_final, Ceiling = NULL, tol = 1e-3,
                                       Compliance = NULL, Binding = NULL) {

  ComplexNames <- names(TAC_by_Complex)
  nComplex     <- length(TAC_by_Complex)

  ProjFinal <- .WriteStateToProj(Proj, sim, TSIndex, Effort = Effort_final, Delta = Delta_final)
  CatchMat  <- .CalcFleetCatch(ProjFinal, sim, TSIndex, Year, TACType_by_Complex, TACUnit_by_Complex)

  TAC_vec   <- vapply(TAC_by_Complex, function(x) if (is.null(x)) NA_real_ else sum(x, na.rm = TRUE), numeric(1))
  Catch_vec <- stats::setNames(rowSums(CatchMat, na.rm = TRUE), ComplexNames)

  has_tac <- is.finite(TAC_vec) & TAC_vec > 0
  tol_cx  <- pmax(1e-3, 1e-6 * abs(TAC_vec))
  hit     <- !has_tac | abs(Catch_vec - TAC_vec) < tol_cx

  converged_cx <- attr(EbyC_final, "converged")
  saturated_cx <- attr(EbyC_final, "saturated")
  if (is.null(converged_cx))
    converged_cx <- rep(NA, nComplex)
  if (is.null(saturated_cx))
    saturated_cx <- rep(NA, nComplex)

  TACMat <- do.call(rbind, lapply(TAC_by_Complex, function(x)
    if (is.null(x)) rep(NA_real_, ncol(CatchMat)) else as.numeric(x)))
  # a fleet with compliance below 1 is allowed to catch more than a complex's TAC
  Strict  <- if (is.null(Compliance)) TRUE else t(!is.finite(Compliance) | Compliance >= 1)
  OverTAC <- rowSums(CatchMat > TACMat * (1 + tol) + 1e-8 & Strict, na.rm = TRUE) > 0

  # converged is NA for a complex with no fleet left to solve (all bound by other complexes)
  choke_ok   <- !hit & !OverTAC & (is.na(converged_cx) | converged_cx)
  cap_ok     <- !hit & !is.na(saturated_cx) & saturated_cx
  unresolved <- (!hit & !choke_ok & !cap_ok) | OverTAC

  converged <- all(hit) && !any(OverTAC)
  saturated <- if (converged) NA else !any(unresolved)

  AtCeiling <- if (is.null(Ceiling)) rep(FALSE, ncol(CatchMat)) else Effort_final >= Ceiling * 0.99

  list(converged = converged, saturated = saturated, TAC = TAC_vec, Catch = Catch_vec,
       TACMatrix = TACMat, CatchMatrix = CatchMat, AtCeiling = AtCeiling,
       Unresolved = unresolved, Binding = Binding)
}

.ResolveChokeEffort <- function(Proj, sim, TSIndex, Year, Delta,
                                TAC_by_Complex, TACType_by_Complex,
                                TACUnit_by_Complex, Compliance,
                                MaxFleetEffort = NULL, Effort_start = NULL,
                                maxMixedIter = 20L, tol = 1e-3, ...) {

  Effort_curr <- Proj@Effort[sim, TSIndex, ]
  ProjTmp     <- .WriteStateToProj(Proj, sim, TSIndex,
                                   Effort = Effort_curr, Delta = Delta)

  # each complex solves only the fleets it binds, repeated until the combined effort settles
  HasTAC <- do.call(rbind, lapply(TAC_by_Complex, \(x) if (is.null(x)) NULL else is.finite(x)))
  Mixed  <- if (is.null(HasTAC)) logical(0) else apply(HasTAC, 2, any) & !apply(HasTAC, 2, all)

  TACMat    <- do.call(rbind, lapply(TAC_by_Complex, \(x) if (is.null(x)) rep(NA_real_, length(Effort_curr)) else as.numeric(x)))
  TAC_solve <- TAC_by_Complex
  EbyC_prev <- NULL
  LastKey   <- vector('list', length(TAC_by_Complex))
  for (it in seq_len(maxMixedIter)) {
    # a complex whose free fleets and held efforts are unchanged keeps its last solution
    Solve <- TAC_solve
    Reuse <- rep(FALSE, length(Solve))
    for (cx in seq_along(Solve)) {
      if (is.null(Solve[[cx]])) next
      Key <- list(Free = is.finite(Solve[[cx]]),
                  HeldE = ProjTmp@Effort[sim, TSIndex, !is.finite(Solve[[cx]])])
      Reuse[cx] <- !is.null(EbyC_prev) && identical(Key, LastKey[[cx]])
      if (Reuse[cx]) Solve[cx] <- list(NULL) else LastKey[[cx]] <- Key
    }

    EbyC <- .SolveEffortByComplex(ProjTmp, Year, TSIndex, sim,
                                  Solve, TACType_by_Complex,
                                  TACUnit_by_Complex, MaxFleetEffort,
                                  Effort_start = Effort_start, ...)
    Held <- matrix(FALSE, nrow(EbyC), ncol(EbyC))
    if (!is.null(EbyC_prev)) {
      for (attr_name in c('converged', 'saturated'))
        attr(EbyC, attr_name)[Reuse] <- attr(EbyC_prev, attr_name)[Reuse]
      EbyC[Reuse, ] <- EbyC_prev[Reuse, ]
      Held <- is.na(EbyC) & is.finite(EbyC_prev)
      EbyC[Held] <- EbyC_prev[Held]
    }

    Blend  <- .BlendEffortByCompliance(EbyC, Compliance)
    Effort <- Blend$Effort

    unset <- !is.finite(Effort)
    if (any(unset)) Effort[unset] <- Effort_curr[unset]

    Effort <- .ApplyEffortCeiling(Effort, MaxFleetEffort)

    BoundElsewhere <- is.finite(EbyC) & row(EbyC) != matrix(Blend$Binding, nrow(EbyC), ncol(EbyC), byrow = TRUE)
    BoundElsewhere[is.na(BoundElsewhere)] <- FALSE
    if (!any(Mixed) && !any(BoundElsewhere)) break

    # a held fleet whose catch now exceeds its TAC in a complex is solved by that complex again
    Over <- Held
    if (any(Held)) {
      CatchNow <- .CalcFleetCatch(.WriteStateToProj(ProjTmp, sim, TSIndex, Effort = Effort),
                                  sim, TSIndex, Year, TACType_by_Complex, TACUnit_by_Complex)
      Over <- Held & is.finite(TACMat) & CatchNow > TACMat * (1 + tol)
      BoundElsewhere[Over] <- FALSE
    }

    Assumed <- ProjTmp@Effort[sim, TSIndex, ]
    Settled <- all(abs(Effort - Assumed) <= tol * pmax(abs(Assumed), 1e-8))
    if (it > 1L && Settled && !any(Over)) break
    ProjTmp@Effort[sim, TSIndex, ] <- Effort
    TAC_solve <- TAC_by_Complex
    for (cx in seq_along(TAC_solve))
      if (!is.null(TAC_solve[[cx]]))
        TAC_solve[[cx]][BoundElsewhere[cx, ]] <- NA
    EbyC_prev    <- EbyC
    Effort_start <- EbyC
  }
  ProjTmp <- .WriteStateToProj(ProjTmp, sim, TSIndex,
                               Effort = Effort, Delta = Delta)

  list(Effort = Effort, Proj = ProjTmp, EffortByComplex = EbyC, Binding = Blend$Binding)
}


# Solve the targeting-mix (Delta) objective, with multi-start restarts
#
# Minimises `obj_fn` (a concave-in-catch, penalised-for-drift objective
# over the packed log targeting-mix parameters) via BFGS, with a
# Nelder-Mead fallback when BFGS doesn't converge - as before. On top of
# that single search, a small, fixed number of additional restarts are
# tried from deterministically offset starting points, and the best result
# (lowest `obj_fn` value) across all of them is kept.
.OptEffortMsSolver <- function(obj_fn, params_init, maxEval, tol,
                               n_restarts = 3, restart_scale = 2) {

  .RunOnce <- function(p0, budget) {
    opt <- tryCatch(
      optim(p0, obj_fn, method = "BFGS",
            control = list(maxit  = budget,
                           reltol = tol,
                           ndeps  = rep(1e-4, length(p0)))),
      error = function(e) list(convergence = 1L, par = p0,
                               counts = c(`function` = 0L))
    )
    eval_used <- as.integer(opt$counts["function"])
    converged <- opt$convergence == 0L

    if (!converged && eval_used < budget) {
      opt2 <- tryCatch(
        optim(opt$par, obj_fn, method = "Nelder-Mead",
              control = list(maxit  = budget - eval_used,
                             reltol = tol)),
        error = function(e) opt
      )
      if (opt2$convergence == 0L) {
        converged <- TRUE
        opt       <- opt2
      }
    }
    list(params = opt$par, converged = converged, value = obj_fn(opt$par))
  }

  best <- .RunOnce(params_init, maxEval)

  np <- length(params_init)
  if (n_restarts > 0 && np > 0) {
    restart_budget <- max(20L, as.integer(maxEval / (n_restarts + 1)))
    offsets        <- .WeylOffsets(np, n_restarts)

    for (i in seq_len(n_restarts)) {
      p0   <- params_init + restart_scale * offsets[, i]
      cand <- .RunOnce(p0, restart_budget)
      if (is.finite(cand$value) && cand$value < best$value) best <- cand
    }
  }

  list(params = best$params, converged = best$converged)
}


.WeylOffsets <- function(np, n) {
  primes <- c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53)
  irr    <- sqrt(primes[(seq_len(np) - 1) %% length(primes) + 1])
  offsets <- matrix(NA_real_, nrow = np, ncol = n)
  for (i in seq_len(n)) {
    frac          <- ((i + 1) * irr) %% 1
    offsets[, i] <- 2 * frac - 1
  }
  offsets
}
