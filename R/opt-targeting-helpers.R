
.PackDelta <- function(Delta, active_fleets, active_stock_list) {
  compute <- function(fl, active_s) {
    if (length(active_s) == 0L) return(numeric(0))
    log(pmax(Delta[fl, active_s], 1e-10))
  }
  purrr::map2(active_fleets, active_stock_list, compute) |> purrr::list_c()
}

.UnpackDelta <- function(params, active_fleets, active_stock_list, Delta_base,
                        log_delta_cap = NULL, log_delta_centre = NULL) {
  Delta <- Delta_base
  pos   <- 1L
  if (is.null(log_delta_cap))
    log_delta_cap <- matrix(.LOG_DELTA_CAP, nrow(Delta_base), ncol(Delta_base))

  for (k in seq_along(active_fleets)) {
    fl       <- active_fleets[k]
    active_s <- active_stock_list[[k]]
    nA       <- length(active_s)
    if (nA == 0L) next

    log_d <- params[pos:(pos + nA - 1L)]
    pos   <- pos + nA
    log_d <- .ClampLogDelta(log_d - mean(log_d), log_delta_cap[fl, active_s],
                            log_delta_centre[fl, active_s])

    Delta[fl, active_s] <- exp(log_d)
  }

  Delta
}

.OptTargetingMsObjective <- function(params,
                                      Proj,
                                      sim,
                                      TSIndex,
                                      Year,
                                      Effort_fixed,
                                      Delta_base,
                                      log_delta_prev,
                                      lambda_mat,
                                      active_fleets,
                                      active_complex_list,
                                      Complexes,
                                      StockNames,
                                      log_delta_cap = NULL,
                                      EffortFn = NULL,
                                      Within = NULL,
                                      log_delta_centre = NULL) {

  DeltaComplex <- .UnpackDelta(params, active_fleets, active_complex_list, Delta_base,
                               log_delta_cap, log_delta_centre)
  Delta <- .ExpandComplexDelta(DeltaComplex, Complexes, StockNames, Within)

  Effort <- if (is.null(EffortFn)) Effort_fixed else EffortFn(Delta)

  ProjTmp <- .WriteStateToProj(Proj, sim, TSIndex, Effort, Delta)

  Temp <- .CalcFisheryDynamics(Hist = ProjTmp,
                              Years = Year,
                              Sims = sim,
                              DoCalcSpawnProduction = 1,
                              DoCalcRecruitment = 1,
                              DoCalcNumberNext = 0,
                              DoCalcBiomass = 0,
                              DoCalcOverallF = 0,
                              InPlace = TRUE)

  fleet_catch_value <- function(fl, active_cx) {
    stock_idx <- unlist(Complexes[active_cx], use.names = FALSE)
    catch_s <- vapply(stock_idx, function(st)
      Temp@Landings[sim, st, TSIndex, fl] + Temp@Discards[sim, st, TSIndex, fl],
      numeric(1))
    sum(log1p(pmax(catch_s, 0)))
  }

  catch_value <- purrr::map2_dbl(active_fleets, active_complex_list, \(fl, active_cx) {
    if (!length(active_cx)) return(0)
    fleet_catch_value(fl, active_cx)
  }) |> sum()

  fleet_ridge <- function(fl, active_cx) {
    if (!length(active_cx)) return(0)
    log_d_cur  <- log(pmax(DeltaComplex[fl, active_cx], 1e-10))
    log_d_cur  <- log_d_cur - mean(log_d_cur)
    log_d_prev <- log_delta_prev[fl, active_cx]
    sum(lambda_mat[fl, active_cx] * (log_d_cur - log_d_prev)^2)
  }

  ridge_pen <- if (!any(lambda_mat > 0)) {
    0
  } else {
    purrr::map2_dbl(active_fleets, active_complex_list, fleet_ridge) |> sum()
  }

  -catch_value + ridge_pen
}
