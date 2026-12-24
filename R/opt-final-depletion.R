
#' Optimize Catchability to Match Final Depletion
#'
#' Internal function to adjust fleet-specific catchability (q) to match
#' the target final depletion for each stock in the historical operating model.
#'
#'
#' @param Hist A `Hist` object.
#' @param parallel Logical; if `TRUE`, optimizes catchability across
#'   simulations in parallel using a `future` plan established by
#'   [SetupParallel()]. Default `FALSE`.
#' @param silent Logical; if `TRUE`, suppress progress output.
#'
#' Stocks are grouped by `SRR@SPFrom` connectivity: within each
#' group, self-recruiting ("source") stocks each get an independently-fit
#' catchability scale, while `SPFrom`-dependent stocks' scale is derived as
#' the weighted average of their source(s)' fitted scale. The depletion
#' objective is evaluated once per group, against a target taken from the
#' group's source stock(s) only; a dependent's own `Depletion@Final`/
#' `Reference` (if set) has no effect.
#'
#' A fleet's final-year effort on a stock is its effort multiplied by the
#' stock targeting weight. Fleets with no landings of the stock in the final
#' year (zero effort, catchability or retention, or closed in every area) keep
#' the ratio of their input `Efficiency` to that of the first fleet with landings.
#' 
#' The function loops over all simulations (`nSim`) in `Hist` and performs
#' numeric optimization to scale the initial catchability to achieve the
#' desired final depletion specified in `Stock@Depletion@Final`.
#'
#' Uses `stats::optimize` with a fallback to `nlminb` if results are
#' near bounds.
#'
#' @return A modified [Hist()] object with optimized `Catchability@Efficiency`
#'   in each fleet of the operating model.
#'
#' @keywords internal
.OptFinalDepletion <- function(Hist, parallel=FALSE, silent=FALSE) {

  Groups <- .SPFromConnectedGroups(Hist@OM)
  .CheckSelfBlendDepletion(Groups, Hist@OM)

  AnyActive <- any(purrr::map_lgl(Groups, \(g)
    any(purrr::map_lgl(g$sources, \(s) length(Hist@OM@Stock[[s]]@Depletion@Final) > 0))
  ))
  if (!AnyActive) return(Hist)

  .MsgStep("Optimizing catchability (q) for final depletion",
           "Optimized catchability (q) for final depletion", silent)

  Hist@OM <- .CheckCatchFrac(Hist@OM)

  nStock <- nStock(Hist@OM)
  nFleet <- nFleet(Hist@OM)
  nSim <- Hist@OM@nSim
  nArea <- nArea(Hist)
  YearsHist <- Years(Hist@OM, 'Historical')

  .CheckDepletionFished(Hist, Groups)

  if (nFleet > 1)
    Hist <- .CheckTerminalEffort(Hist, nStock, nFleet, nSim)

  # List length nSim, each with a Hist object with 1 sim
  HistSim_List <- lapply(seq_len(nSim), function(i) Subset(Hist, i))

  # HistSim <- HistSim_List[[1]] # for debugging

  parallel <- CheckParallel(parallel)

  opt_q <- if (parallel) {
    CheckPackage('furrr')
    furrr::future_map(
      HistSim_List, .OptFinalDepletionSim, nStock, nFleet, nArea, YearsHist, Groups,
      .options = furrr::furrr_options(
        globals  = c('nStock', 'nFleet', 'nArea', 'YearsHist', 'Groups'),
        packages = "MSEtool",
        seed     = 101
      )
    )
  } else if (!.MsgShowProgress(silent)) {
    lapply(HistSim_List, .OptFinalDepletionSim, nStock, nFleet, nArea, YearsHist, Groups)
  } else {
    purrr::map(HistSim_List, \(HistSim) {
      .OptFinalDepletionSim(HistSim, nStock, nFleet, nArea, YearsHist, Groups)
    }, .progress = list(
      type = "iterator",
      format = "Optimizing catchability (q) for final depletion {cli::pb_bar} {cli::pb_percent}",
      clear = TRUE))
  }


  # Update Hist object
  for (st in 1:nStock)
    for (fl in 1:nFleet)
      Hist@OM@Fleet[[st]][[fl]]@Catchability@Efficiency <-
        ExtendSims(Hist@OM@Fleet[[st]][[fl]]@Catchability@Efficiency, length(opt_q))
  for (s in seq_along(opt_q)) {
    for (st in 1:nStock) {
      for (fl in 1:nFleet) {
        Hist@OM@Fleet[[st]][[fl]]@Catchability@Efficiency[s,] <- opt_q[[s]][[st]][[fl]]@Catchability@Efficiency[1,]
        Hist@Misc$Catchability[s,st,, fl] <- opt_q[[s]][[st]][[fl]]@Catchability@Efficiency[1,]
      }
    }
  }
  Hist
}


# Effort x stock targeting weight, 0 where catchability is 0: [Sim, Stock, Year, Fleet]
.FishingEffort <- function(Hist, Years) {
  Effort    <- .ArraySubsetYear(Hist@Effort, Years) |> AddDimension('Stock', pos = 2)
  Targeting <- .ArraySubsetYear(Hist@Misc$StockTargeting, Years) |>
    .Aperm(c('Sim', 'Stock', 'Year', 'Fleet'))
  Catches   <- (.ArraySubsetYear(Hist@Misc$Catchability, Years) > 0) * 1
  ArrayMultiply(ArrayMultiply(Effort, Targeting), Catches) |> ExtendSims(nSim(Hist))
}

# TRUE where the fleet can land the stock in `Year`: retained at some age in an open area. [Sim, Stock, Fleet]
.CanLand <- function(Hist, Year, nStock, nFleet, nArea) {
  Out <- array(TRUE, c(nSim(Hist), nStock, nFleet))
  for (st in seq_len(nStock)) {
    Retained <- ArrayMultiply(.ArraySubsetYear(Hist@Misc$SelAgeList[[st]], Year),
                              .ArraySubsetYear(Hist@Misc$RetAgeList[[st]], Year)) |>
      apply(c('Sim', 'Fleet', 'Area'), max)
    if (nArea > 1) {
      Open <- .ArraySubsetYear(Hist@Misc$Closure, Year)[, st, 1, , , drop = FALSE] |>
        DropDimension(c('Stock', 'Year'))
      Retained <- ArrayMultiply(Retained, Open)
    }
    Out[, st, ] <- ExtendSims(apply(Retained, c('Sim', 'Fleet'), max), nSim(Hist)) > 0
  }
  Out
}

# Final historical year, [Sim, Stock, Fleet]
.TerminalFishing <- function(Hist, nStock, nFleet, nArea) {
  Year   <- utils::tail(Years(Hist@OM, 'Historical'), 1)
  Dim    <- c(nSim(Hist), nStock, nFleet)
  Effort <- array(.FishingEffort(Hist, Year), Dim)
  q      <- array(ExtendSims(.ArraySubsetYear(Hist@Misc$Catchability, Year), nSim(Hist)), Dim)
  list(Effort  = Effort,
       q       = q,
       Landing = Effort > 0 & .CanLand(Hist, Year, nStock, nFleet, nArea))
}

.CheckDepletionFished <- function(Hist, Groups) {
  OM     <- Hist@OM
  Effort <- .FishingEffort(Hist, Years(OM, 'Historical'))
  Bad    <- character(0)
  for (g in Groups) {
    HasTarget <- purrr::map_lgl(g$sources, \(s) length(OM@Stock[[s]]@Depletion@Final) > 0)
    if (!any(HasTarget)) next
    Unfished <- which(apply(Effort[, g$members, , , drop = FALSE], 1, sum) == 0)
    if (length(Unfished))
      Bad <- c(Bad, cli::format_inline("{.val {StockNames(OM)[g$members]}}: {cli::qty(length(Unfished))}Sim{?s} {Unfished}"))
  }
  if (length(Bad))
    cli::cli_abort(c(
      'x' = '{.field Depletion@Final} is set for stocks that are not fished by any fleet in the historical years:',
      stats::setNames(Bad, rep('*', length(Bad))),
      'i' = 'Check the {.field Effort} and {.field Catchability@Efficiency} of the fleets, or remove {.field Depletion@Final}.'
    ), call = NULL)
  invisible(TRUE)
}

.CheckTerminalEffort <- function(Hist, nStock, nFleet, nSim) {
  FleetNames <- FleetNames(Hist@OM)
  StockNames <- StockNames(Hist@OM)
  Terminal   <- .TerminalFishing(Hist, nStock, nFleet, nArea(Hist))
  Bad <- NoCatch <- character(0)

  for (st in 1:nStock) {
    CF <- Hist@OM@CatchFrac[[st]]
    for (fl in 1:nFleet) {
      None <- !Terminal$Landing[, st, fl]
      CFfl <- if (is.null(CF)) rep(NA_real_, nSim) else rep_len(CF[, fl], nSim)
      # a CatchFrac of 0 for a fleet that fishes sets q to 0
      Kept <- which(None & !(CFfl %in% 0 & Terminal$Effort[, st, fl] > 0))
      if (length(Kept))
        NoCatch <- c(NoCatch, cli::format_inline("{.val {FleetNames[fl]}} ({.val {StockNames[st]}}): {cli::qty(length(Kept))}Sim{?s} {Kept}"))
      Wrong <- which(None & CFfl > 0)
      if (length(Wrong))
        Bad <- c(Bad, cli::format_inline("{.val {FleetNames[fl]}} ({.val {StockNames[st]}}): {cli::qty(length(Wrong))}Sim{?s} {Wrong}"))
    }
  }

  if (length(Bad))
    cli::cli_abort(c(
      'x' = '`OM@CatchFrac` must be zero for fleets with no landings in the final historical year (zero effort, catchability or retention, or closed in every area):',
      stats::setNames(Bad, rep('*', length(Bad)))
    ), call = NULL)

  if (length(NoCatch)) {
    Hist <- .CaptureLog(Hist,
                        string = cli::format_inline("No landings in the final historical year (zero effort, catchability or retention, or closed in every area) for: {paste(NoCatch, collapse = '; ')}"),
                        name = 'Catchability',
                        type = 'assumption')
    Hist <- .CaptureLog(Hist,
                        string = "Catchability of these fleets is set relative to the first fleet with final-year landings, by the ratio of their `Catchability@Efficiency`",
                        type = 'assumption')
  }
  Hist
}

.ResolveGroupTarget <- function(group, OM) {
  srcs <- group$sources
  finals <- purrr::map(srcs, \(s) OM@Stock[[s]]@Depletion@Final)
  has_final <- purrr::map_lgl(finals, \(f) length(f) > 0)

  if (!any(has_final))
    return(c(group, list(active = FALSE, value = NA_real_, reference = NA_character_)))

  set_srcs <- srcs[has_final]
  vals <- purrr::map_dbl(set_srcs, \(s) as.numeric(OM@Stock[[s]]@Depletion@Final))
  refs <- purrr::map_chr(set_srcs, \(s) OM@Stock[[s]]@Depletion@Reference)

  pairs <- paste(vals, refs, sep = "|")
  if (length(unique(pairs)) > 1)
    cli::cli_abort(c(
      "x" = "Stocks {.val {StockNames(OM)[set_srcs]}} are linked via {.field SRR@SPFrom} (as sources of a shared dependent) but specify conflicting {.field Depletion@Final}/{.field Depletion@Reference} targets.",
      "i" = "Only one distinct target/reference may be specified among the source stocks of an `SPFrom`-linked group."
    ))

  c(group, list(active = TRUE, value = vals[1], reference = refs[1]))
}

.CheckSelfBlendDepletion <- function(Groups, OM) {
  for (g in Groups) {
    self_blend <- g$dependents[purrr::map2_lgl(g$dependents, g$weights, \(d, w) d %in% w$from)]
    if (!length(self_blend)) next
    has_final <- purrr::map_lgl(g$members, \(s) length(OM@Stock[[s]]@Depletion@Final) > 0)
    if (any(has_final))
      cli::cli_abort(c(
        "x" = "{.field Depletion@Final} cannot be fitted for stock{?s} {.val {StockNames(OM)[self_blend]}}: {.field SRR@SPFrom} blends the stock's own spawning production with another stock's.",
        "i" = "Remove {.field Depletion@Final} from stocks {.val {StockNames(OM)[g$members]}} and set {.field Catchability@Efficiency} directly."
      ))
  }
  invisible(TRUE)
}

.ActiveGroupInfo <- function(ResolvedGroups) {
  active <- purrr::keep(ResolvedGroups, \(g) g$active)
  list(
    groups  = active,
    sources = unlist(lapply(active, `[[`, "sources")),
    stocks  = sort(unlist(lapply(active, `[[`, "members")))
  )
}

.DeriveStockQ <- function(qSource, ActiveInfo, nStock) {
  qStock <- rep(1, nStock)
  idx <- 1
  for (g in ActiveInfo$groups) {
    for (s in g$sources) {
      qStock[s] <- qSource[idx]
      idx <- idx + 1
    }
  }
  for (g in ActiveInfo$groups) {
    for (di in seq_along(g$dependents)) {
      d <- g$dependents[di]
      w <- g$weights[[di]]
      qStock[d] <- sum(qStock[w$from] * w$weight) / sum(w$weight)
    }
  }
  qStock
}


# First positive value, 0 if there are none
.FirstPositive <- function(x) c(x[x > 0], 0)[1]

.RelativeEfficiency <- function(Efficiency) {
  Ref <- .FirstPositive(Efficiency)
  if (Ref == 0) return(Efficiency)
  Efficiency / Ref
}

# Which fleet q-shares are estimated, and fixed log-offsets for fleets with no terminal landings; CatchFrac 0 fixes q at 0
.QFleetMap <- function(HistSim, nStock, nFleet, nArea, ActiveInfo) {
  Terminal <- .TerminalFishing(HistSim, nStock, nFleet, nArea) |>
    purrr::map(\(x) matrix(x, nStock, nFleet))
  Zero   <- .ZeroCatchFrac(HistSim@OM, nStock, nFleet) & Terminal$Effort > 0
  Active <- Terminal$Landing & !Zero
  Est    <- matrix(FALSE, nStock, nFleet)
  Offset <- matrix(0, nStock, nFleet)
  for (st in ActiveInfo$stocks) {
    Eff1 <- vapply(1:nFleet, \(fl) .FirstPositive(HistSim@OM@Fleet[[st]][[fl]]@Catchability@Efficiency), numeric(1))
    Ref  <- c(which(Active[st, ]), which(Eff1 > 0 & !Zero[st, ]))[1]
    # no fleet catches the stock: every q stays at 0
    if (is.na(Ref)) next
    Est[st, ] <- Active[st, ]
    Est[st, Ref] <- FALSE
    Fixed <- !Active[st, ]
    Offset[st, Fixed] <- log(Eff1[Fixed] / Eff1[Ref])
    Offset[st, Zero[st, ]] <- -Inf
  }
  list(Active = Active, Est = Est, Offset = Offset, Terminal = Terminal)
}

# [nStock x nFleet] TRUE where the first-sim CatchFrac is 0
.ZeroCatchFrac <- function(OM, nStock, nFleet) {
  Zero <- matrix(FALSE, nStock, nFleet)
  for (st in seq_len(nStock)) {
    CF <- OM@CatchFrac[[st]]
    if (!is.null(CF))
      Zero[st, ] <- (if (is.matrix(CF)) CF[1, ] else CF) == 0
  }
  Zero
}

.QFleet <- function(pars, nSrc, nStock, nFleet, QMap) {
  if (nFleet == 1) return(matrix(1, nStock, nFleet))
  qlogit <- QMap$Offset
  if (any(QMap$Est))
    qlogit[QMap$Est] <- pars[(nSrc + 1):length(pars)]
  ilogitm(qlogit)
}

.OptFinalDepletionSim <- function(HistSim, nStock, nFleet, nArea, YearsHist, Groups) {

  bounds <- c(1e-02, 3)
  tol <- 1E-5
  silent <- TRUE

  ResolvedGroups <- purrr::map(Groups, .ResolveGroupTarget, OM = HistSim@OM)
  ActiveInfo <- .ActiveGroupInfo(ResolvedGroups)

  if (!length(ActiveInfo$sources))
    return(HistSim@OM@Fleet)

  QMap <- .QFleetMap(HistSim, nStock, nFleet, nArea, ActiveInfo)

  if (nStock > 1 || nFleet > 1) {
    pars <- .OptimizeCatchabilityMulti(HistSim, nStock, nFleet,
                                       nArea, YearsHist, bounds, tol,
                                       silent, ActiveInfo, QMap)
  } else {
    pars <- .OptimizeCatchabilitySingle(HistSim, nStock, nFleet,
                                        nArea, YearsHist, bounds, tol,
                                        silent, ActiveInfo, QMap)
  }

  nSrc <- length(ActiveInfo$sources)
  qSource <- exp(pars[seq_len(nSrc)])
  qStock  <- .DeriveStockQ(qSource, ActiveInfo, nStock)
  qFleet  <- .QFleet(pars, nSrc, nStock, nFleet, QMap)

  for (st in ActiveInfo$stocks) {
    for (fl in 1:nFleet) {
      StCatchability <- .RelativeEfficiency(HistSim@OM@Fleet[[st]][[fl]]@Catchability@Efficiency)
      HistSim@OM@Fleet[[st]][[fl]]@Catchability@Efficiency <- StCatchability * qStock[st] * qFleet[st,fl]
    }
  }

  HistSim@OM@Fleet
}

.OptimizeCatchabilitySingle <- function(HistSim, nStock, nFleet, nArea, YearsHist, bounds, tol, silent, ActiveInfo, QMap, debug=FALSE) {

  doOpt <- stats::optimize(.OptCatchability,
                           log(bounds),
                           HistSim=HistSim,
                           nStock=nStock,
                           nFleet=nFleet,
                           nArea=nArea,
                           YearsHist=YearsHist,
                           ActiveInfo=ActiveInfo,
                           QMap=QMap,
                           debug=debug,
                           tol=tol)
  pars <- doOpt$minimum

  if (any(abs(exp(pars) - bounds) < 0.01)) {
    # more robust than optimize but slower
    doOpt <- stats::nlminb(mean(log(bounds)),
                           .OptCatchability,
                           HistSim=HistSim,
                           nStock=nStock,
                           nFleet=nFleet,
                           nArea=nArea,
                           YearsHist=YearsHist,
                           ActiveInfo=ActiveInfo,
                           QMap=QMap,
                           debug=debug,
                           lower=log(bounds[1]),
                           upper=log(bounds[2]))
    pars <- doOpt$par
  }
  pars

}

.OptCatchability <- function(pars, HistSim, nStock, nFleet, nArea, YearsHist, ActiveInfo, QMap, CatchFrac=NULL, debug=FALSE) {

  nSrc <- length(ActiveInfo$sources)
  qSource <- exp(pars[seq_len(nSrc)])
  qStock  <- .DeriveStockQ(qSource, ActiveInfo, nStock)
  qFleet  <- .QFleet(pars, nSrc, nStock, nFleet, QMap)

  for (st in ActiveInfo$stocks) {
    for (fl in 1:nFleet) {
      StCatchability <- .RelativeEfficiency(HistSim@OM@Fleet[[st]][[fl]]@Catchability@Efficiency)

      # update Misc used in C++
      HistSim@Misc$Catchability[1,st,,fl] <- StCatchability * qStock[st] * qFleet[st,fl]
    }
  }

  DoCalcCatch <- 0
  if (nFleet>1) DoCalcCatch <- 1

  PopDynamicsHistorical <- CalcFisheryDynamics_(HistSim,
                                                Years=YearsHist,
                                                AllYears=YearsHist,
                                                Sims=1,
                                                nSim=1,
                                                nStock,
                                                nFleet,
                                                nArea,
                                                DoCalcCatch=DoCalcCatch)


  # Depletion objective: once per SPFrom-connected group
  TermInd <- length(YearsHist)
  # unfished values are stored for their change-point years only
  TermRef <- \(x) .ArraySubsetYear(x, YearsHist[TermInd])[1, , 1]

  depOBJ <- 0
  for (g in ActiveInfo$groups) {
    if (g$reference == 'B0') {
      predNum <- sum(PopDynamicsHistorical@Biomass[1, g$members, TermInd])
      refNum  <- sum(TermRef(HistSim@Unfished@Equilibrium@Biomass)[g$members])
    } else if (g$reference == 'SB0') {
      predNum <- sum(PopDynamicsHistorical@SBiomass[1, g$sources, TermInd])
      refNum  <- sum(TermRef(HistSim@Unfished@Equilibrium@SBiomass)[g$sources])
    } else {
      cli::cli_abort("Currently only accepts `Depletion@Reference = 'B0' or 'SB0'")
    }
    depOBJ <- depOBJ + log((predNum/refNum) / g$value)^2
  }

  if (nFleet==1) {
    return(depOBJ)
  }

  # Catch objective
  predCatchFrac <- PopDynamicsHistorical@Landings[1,,length(YearsHist), ,drop=FALSE] |>
    abind::adrop(c(1,3))

  total <- matrix(apply(predCatchFrac, 1, sum), nrow=nStock, ncol=nFleet)
  total[total==0] <- tiny
  predCatchFrac <- predCatchFrac/total

  # fleets with no terminal landings carry no information on the catch split
  Use  <- QMap$Active
  cOBJ <- sum(log(CatchFrac[Use]/predCatchFrac[Use])^2)
  depOBJ <- depOBJ+cOBJ

  depOBJ

}


.OptimizeCatchabilityMulti <- function(HistSim, nStock, nFleet, nArea,
                                       YearsHist, bounds, tol, silent, ActiveInfo, QMap, debug=FALSE) {

  Terminal <- QMap$Terminal

  # effort x targeting x q where CatchFrac is not specified
  CatchFrac <- matrix(NA_real_, nStock, nFleet)
  for (st in 1:nStock) {
    CF <- HistSim@OM@CatchFrac[[st]]
    if (!is.null(CF)) {
      CatchFrac[st, ] <- if (is.matrix(CF)) CF[1, ] else CF
      next
    }
    relF <- Terminal$Effort[st, ] * Terminal$q[st, ] * Terminal$Landing[st, ]
    CatchFrac[st, ] <- if (sum(relF) > 0) relF/sum(relF) else 0
  }

  FDist <- CatchFrac/Terminal$Effort
  FDist[!is.finite(FDist)] <- tiny
  FDist <- FDist/apply(FDist[, , drop = FALSE], 1, sum)    # q ratio proxy (real space)

  nSrc <- length(ActiveInfo$sources)
  nEst <- sum(QMap$Est)

  lower <- c(rep(log(bounds[1]), nSrc), rep(-5, nEst))
  upper <- c(rep(log(bounds[2]), nSrc), rep(5,  nEst))

  # low initial F followed by logit guess at fraction based on Fdist
  # according to catch fraction in recent year
  pars <- c(rep(-5, nSrc), logit(FDist[QMap$Est]))

  # a near-zero catch fraction gives logit ~ -34, far outside the box
  pars <- pmin(pmax(pars, lower), upper)

  doOpt <- optim(pars,
                 .OptCatchability,
                 method = "L-BFGS-B",
                 lower = lower,
                 upper = upper,
                 HistSim = HistSim,
                 nStock = nStock,
                 nFleet = nFleet,
                 nArea = nArea,
                 YearsHist=YearsHist,
                 ActiveInfo = ActiveInfo,
                 QMap = QMap,
                 CatchFrac = CatchFrac,
                 debug=debug,
                 control = list(trace = ifelse(silent, 0, 1), factr = tol/.Machine$double.eps)
  )
  pars <- doOpt$par
  pars
}

