# .OptFinalDepletion() (R/opt-final-depletion.R) groups stocks by SRR@SPFrom
# connectivity (R/populate-om.R:.SPFromConnectedGroups()), independent of
# OM@Complexes. Source (self-recruiting) stocks get an independently-fit
# catchability scale; dependent stocks' scale is derived as the weighted
# average of their source(s)' fitted scale, and the depletion objective is
# matched once per group (not once per stock) against the group's source(s)'
# own Depletion@Final/Reference.

skip_on_cran()

.build_hist_for_depletion_test <- function(om) {
  OM   <- MSEtool:::.StartUp(om, NULL, silent = TRUE)
  Hist <- MSEtool:::.OM2Hist(OM, TRUE)
  Hist@Unfished@Equilibrium <- CalcUnfished_Equilibrium(OM, TRUE)
  Hist <- MSEtool:::.CalcDynamicInitial(Hist)
  MSEtool:::.PrepHistMisc(Hist)
}

.make_spfrom_depletion_om <- function(final1 = NULL, final2 = NULL, nSim = 2) {
  data(MultiStockOM, envir = environment())
  om <- MultiStockOM
  om@nSim <- nSim
  sn <- StockNames(om)

  om@Stock[[1]]@Depletion@Final <- final1
  if (!is.null(final1)) om@Stock[[1]]@Depletion@Reference <- 'B0'

  om@Stock[[2]]@SRR@SPFrom <- sn[1]
  om@Stock[[2]]@SRR@ShareSPFrom <- FALSE
  om@Stock[[2]]@Depletion@Final <- final2
  if (!is.null(final2)) om@Stock[[2]]@Depletion@Reference <- 'B0'

  om
}

## ---- Unit tests: .DeriveStockQ ----

test_that(".DeriveStockQ derives a dependent's scale as its source's scale (single source)", {
  ActiveInfo <- list(
    groups = list(list(members = 1:2, sources = 1L, dependents = 2L,
                        weights = list(list(from = 1L, weight = 1)))),
    sources = 1L,
    stocks  = 1:2
  )
  qStock <- MSEtool:::.DeriveStockQ(qSource = 2.5, ActiveInfo = ActiveInfo, nStock = 2)
  expect_equal(qStock, c(2.5, 2.5))
})

test_that(".DeriveStockQ computes a weighted average for a multi-source dependent", {
  ActiveInfo <- list(
    groups = list(list(members = 1:3, sources = c(1L, 2L), dependents = 3L,
                        weights = list(list(from = c(1L, 2L), weight = c(0.6, 0.4))))),
    sources = c(1L, 2L),
    stocks  = 1:3
  )
  qStock <- MSEtool:::.DeriveStockQ(qSource = c(2, 4), ActiveInfo = ActiveInfo, nStock = 3)
  expect_equal(qStock[3], 0.6 * 2 + 0.4 * 4)
})

## ---- Unit tests: .SPFromConnectedGroups / .ResolveGroupTarget ----

test_that(".SPFromConnectedGroups groups an SPFrom-linked pair and leaves an unrelated stock separate", {
  om <- .make_spfrom_depletion_om(final1 = c(0.3, 0.3), nSim = 1)
  stC <- om@Stock[[1]]
  Name(stC) <- "Stock C"
  om@Stock <- list(om@Stock[[1]], om@Stock[[2]], stC)
  om@Fleet <- c(om@Fleet, stats::setNames(list(om@Fleet[[1]]), "Stock C"))
  om@Obs   <- c(om@Obs,   stats::setNames(list(om@Obs[[1]]), "Stock C"))
  om@Imp   <- c(om@Imp,   stats::setNames(list(om@Imp[[1]]), "Stock C"))

  Groups <- MSEtool:::.SPFromConnectedGroups(om)
  expect_length(Groups, 2)

  sizes <- sort(purrr::map_int(Groups, \(g) length(g$members)))
  expect_equal(sizes, c(1, 2))

  pair <- purrr::keep(Groups, \(g) length(g$members) == 2)[[1]]
  expect_equal(pair$sources, 1L)
  expect_equal(pair$dependents, 2L)
})

test_that(".ResolveGroupTarget flags a group inactive when its source has no target", {
  om <- .make_spfrom_depletion_om(final1 = NULL, final2 = NULL, nSim = 1)
  Groups <- MSEtool:::.SPFromConnectedGroups(om)
  Resolved <- purrr::map(Groups, MSEtool:::.ResolveGroupTarget, OM = om)
  expect_false(Resolved[[1]]$active)
})

test_that(".ResolveGroupTarget ignores a dependent's own (differing) target", {
  om <- .make_spfrom_depletion_om(final1 = 0.3, final2 = 0.9, nSim = 1)
  Groups <- MSEtool:::.SPFromConnectedGroups(om)
  Resolved <- purrr::map(Groups, MSEtool:::.ResolveGroupTarget, OM = om)
  expect_true(Resolved[[1]]$active)
  expect_equal(Resolved[[1]]$value, 0.3)
})

test_that(".ResolveGroupTarget aborts when multiple sources of a shared dependent disagree", {
  om <- .make_spfrom_depletion_om(final1 = 0.3, nSim = 1)
  sn <- StockNames(om)
  stC <- om@Stock[[1]]
  Name(stC) <- "Stock C"
  stC@Depletion@Final <- 0.6  # conflicts with Stock 1's 0.3
  om@Stock <- list(om@Stock[[1]], om@Stock[[2]], stC)
  om@Fleet <- c(om@Fleet, stats::setNames(list(om@Fleet[[1]]), "Stock C"))
  om@Obs   <- c(om@Obs,   stats::setNames(list(om@Obs[[1]]), "Stock C"))
  om@Imp   <- c(om@Imp,   stats::setNames(list(om@Imp[[1]]), "Stock C"))

  # Stock 2 now draws from both Stock 1 and Stock C, which disagree
  om@Stock[[2]]@SRR@SPFrom <- c(0.5, 0.5) |> stats::setNames(c(sn[1], "Stock C"))

  Groups <- MSEtool:::.SPFromConnectedGroups(om)
  pair <- purrr::keep(Groups, \(g) length(g$members) == 3)[[1]]
  expect_error(MSEtool:::.ResolveGroupTarget(pair, om))
})

## ---- Integration tests: full .OptFinalDepletion() ----

test_that("an SPFrom-linked group's aggregate B0 depletion matches its source's target", {
  om <- .make_spfrom_depletion_om(final1 = c(0.3, 0.3), nSim = 2)
  Hist <- .build_hist_for_depletion_test(om)
  Hist <- MSEtool:::.OptFinalDepletion(Hist, silent = TRUE)

  TermInd <- length(Years(Hist@OM, 'Historical'))
  PopDyn <- CalcFisheryDynamics_(
    MSEtool:::.PrepHistMisc(Hist), Years = Years(Hist@OM, 'Historical'),
    AllYears = Years(Hist@OM, 'Historical'), Sims = seq_len(nSim(Hist)), nSim = nSim(Hist),
    nStock(Hist@OM), nFleet(Hist@OM), nArea(Hist), DoCalcCatch = 1)

  AggDep <- (PopDyn@Biomass[, 1, TermInd] + PopDyn@Biomass[, 2, TermInd]) /
    (B0(Hist, Reduce = FALSE)[, 1, TermInd] + B0(Hist, Reduce = FALSE)[, 2, TermInd])

  expect_equal(unname(AggDep), rep(0.3, nSim(Hist)), tolerance = 1e-3)
})

test_that("a group with no target on its source is left untouched", {
  om <- .make_spfrom_depletion_om(final1 = NULL, final2 = NULL, nSim = 1)
  Hist <- .build_hist_for_depletion_test(om)
  BaselineEff <- purrr::map(Hist@OM@Fleet, \(fl) purrr::map(fl, \(f) f@Catchability@Efficiency))

  HistOut <- MSEtool:::.OptFinalDepletion(Hist, silent = TRUE)
  OutEff <- purrr::map(HistOut@OM@Fleet, \(fl) purrr::map(fl, \(f) f@Catchability@Efficiency))

  expect_equal(OutEff, BaselineEff)
})

test_that("an unrelated independent stock is unaffected by a separate SPFrom-linked pair", {
  om <- .make_spfrom_depletion_om(final1 = c(0.3, 0.3), nSim = 1)
  stC <- om@Stock[[1]]
  Name(stC) <- "Stock C"
  stC@Depletion@Final <- c(0.5, 0.5)
  om@Stock <- list(om@Stock[[1]], om@Stock[[2]], stC)
  om@Fleet <- c(om@Fleet, stats::setNames(list(om@Fleet[[1]]), "Stock C"))
  om@Obs   <- c(om@Obs,   stats::setNames(list(om@Obs[[1]]), "Stock C"))
  om@Imp   <- c(om@Imp,   stats::setNames(list(om@Imp[[1]]), "Stock C"))

  Hist <- .build_hist_for_depletion_test(om)
  Hist <- MSEtool:::.OptFinalDepletion(Hist, silent = TRUE)

  TermInd <- length(Years(Hist@OM, 'Historical'))
  PopDyn <- CalcFisheryDynamics_(
    MSEtool:::.PrepHistMisc(Hist), Years = Years(Hist@OM, 'Historical'),
    AllYears = Years(Hist@OM, 'Historical'), Sims = 1, nSim = 1,
    nStock(Hist@OM), nFleet(Hist@OM), nArea(Hist), DoCalcCatch = 1)

  DepC <- PopDyn@Biomass[1, 3, TermInd] / B0(Hist, Reduce = FALSE)[1, 3, TermInd]
  expect_equal(DepC, 0.5, tolerance = 1e-3)
})

## ---- Fleets with zero effort in the final historical year ----

.two_fleet_zero_effort_om <- function(fleets, years = NULL) {
  om <- .StartUp(TwoFleetOM, nSim = 3, silent = TRUE)
  om@Fleet[[1]][[2]]@Catchability@Efficiency <- om@Fleet[[1]][[2]]@Catchability@Efficiency * 2
  nYear <- ncol(om@Fleet[[1]][[1]]@Effort@Effort)
  years <- years %||% nYear
  for (fl in fleets)
    om@Fleet[[1]][[fl]]@Effort@Effort[2, years] <- 0
  om
}

.terminal_depletion <- function(hist) {
  nYear <- length(Years(hist, 'H'))
  as.numeric(hist@Biomass[, 1, nYear] / B0(hist, Reduce = FALSE)[, 1, nYear])
}

.terminal_q <- function(hist, fl) {
  q <- hist@OM@Fleet[[1]][[fl]]@Catchability@Efficiency
  as.numeric(q[, ncol(q)])
}

test_that("q is calibrated when a fleet has zero effort in the final historical year", {
  base <- .two_fleet_zero_effort_om(integer(0))
  set.seed(1)
  Base <- Simulate(base, silent = TRUE)
  Target <- as.numeric(base@Stock[[1]]@Depletion@Final)

  for (fl in 1:2) {
    set.seed(1)
    Hist <- Simulate(.two_fleet_zero_effort_om(fl), silent = TRUE)
    expect_equal(.terminal_depletion(Hist), Target, tolerance = 1e-3, label = paste("depletion, fleet", fl))

    # the inactive fleet keeps its input Efficiency ratio (2) to the other fleet
    qRatio <- .terminal_q(Hist, 2)[2] / .terminal_q(Hist, 1)[2]
    expect_equal(qRatio, 2, tolerance = 1e-8, label = paste("q ratio, fleet", fl))

    for (Other in c(1, 3)) {
      expect_identical(.terminal_q(Hist, 1)[Other], .terminal_q(Base, 1)[Other])
      expect_identical(.terminal_q(Hist, 2)[Other], .terminal_q(Base, 2)[Other])
    }
  }
})

test_that("q is calibrated when all fleets have zero effort in the final historical years", {
  nYear <- length(Years(TwoFleetOM, 'H'))
  om <- .two_fleet_zero_effort_om(1:2, (nYear - 4):nYear)
  Hist <- Simulate(om, silent = TRUE)
  expect_equal(.terminal_depletion(Hist), as.numeric(om@Stock[[1]]@Depletion@Final), tolerance = 1e-3)
  expect_equal(.terminal_q(Hist, 2)[2] / .terminal_q(Hist, 1)[2], 2, tolerance = 1e-8)
  expect_true(any(grepl("No landings in the final historical year", unlist(Hist@Log))))
})

test_that("a user-supplied per-sim CatchFrac is matched, including a zero share for a fleet with no final-year effort", {
  om <- .two_fleet_zero_effort_om(2)
  om@CatchFrac <- list(matrix(c(0.7, 0.3, 1, 0, 0.4, 0.6), 3, 2, byrow = TRUE))
  Hist <- Simulate(om, silent = TRUE)

  nYear <- length(Years(Hist, 'H'))
  Landings <- Hist@Landings[, 1, nYear, ]
  Split <- Landings / rowSums(Landings)
  expect_equal(as.vector(Split), as.vector(om@CatchFrac[[1]]), tolerance = 1e-3)
  expect_equal(.terminal_depletion(Hist), as.numeric(om@Stock[[1]]@Depletion@Final), tolerance = 1e-3)

  Bad <- om
  Bad@CatchFrac <- list(matrix(c(0.7, 0.3), 1, 2))
  expect_error(Simulate(Bad, silent = TRUE), "Sim 2")

})

test_that("a zero CatchFrac for a fleet with effort sets its catchability to 0", {
  om <- .two_fleet_zero_effort_om(integer(0))
  om@CatchFrac <- list(matrix(c(1, 0), 1, 2))
  Hist <- Simulate(om, silent = TRUE)
  nYear <- length(Years(Hist, 'H'))
  q2 <- Hist@OM@Fleet[[1]][[2]]@Catchability@Efficiency
  expect_true(all(q2 == 0))
  expect_true(all(Hist@Landings[, 1, , 2] == 0))
  expect_true(all(Hist@Landings[, 1, nYear, 1] > 0))
  expect_equal(.terminal_depletion(Hist), as.numeric(om@Stock[[1]]@Depletion@Final), tolerance = 1e-3)
})

## ---- Fleets that do not catch a stock ----

.zero_fleet_om <- function(om, slot, years = TRUE, st = 1, fl = 1, nSim = 2) {
  om <- .StartUp(om, nSim = nSim, silent = TRUE)
  if (slot == 'Effort')
    om@Fleet[[st]][[fl]]@Effort@Effort[, years] <- 0
  if (slot == 'Efficiency')
    om@Fleet[[st]][[fl]]@Catchability@Efficiency[, years] <- 0
  if (slot == 'Retention') {
    om@Fleet[[st]][[fl]]@Retention@MeanAtAge[] <- 0
    om@Fleet[[st]][[fl]]@Retention@MeanAtLength <- NULL
  }
  om
}

.expect_targets_met <- function(Hist, om, label = NULL) {
  nYear <- length(Years(Hist, 'H'))
  for (st in seq_len(nStock(om))) {
    Achieved <- as.numeric(Hist@Biomass[, st, nYear] / B0(Hist, Reduce = FALSE)[, st, nYear])
    expect_equal(Achieved, as.numeric(om@Stock[[st]]@Depletion@Final), tolerance = 1e-3,
                 label = paste(label, "depletion, stock", st))
  }
}

test_that("q is calibrated when a fleet has zero Efficiency", {
  nYear <- length(Years(TwoFleetOM, 'H'))
  for (years in list(TRUE, 1, nYear)) {
    om <- .zero_fleet_om(TwoFleetOM, 'Efficiency', years)
    Hist <- Simulate(om, silent = TRUE)
    .expect_targets_met(Hist, om, paste("Efficiency 0 in", deparse(years)))
    q <- Hist@OM@Fleet[[1]][[1]]@Catchability@Efficiency
    expect_true(all(is.finite(q)))
    expect_true(all(q[, years] == 0))
    if (!isTRUE(years))
      expect_true(all(q[, 2:(nYear - 1)] > 0))
  }
})

test_that("q is calibrated when a fleet has zero effort for one stock only", {
  nYear <- length(Years(MultiStockOM, 'H'))
  for (years in list(TRUE, nYear)) {
    om <- .zero_fleet_om(MultiStockOM, 'Effort', years)
    Hist <- Simulate(om, silent = TRUE)
    .expect_targets_met(Hist, om, paste("Effort 0 in", deparse(years)))
    expect_true(all(Hist@Landings[, 1, nYear, 1] == 0))
    expect_true(all(Hist@Landings[, 2, nYear, ] > 0))
    expect_true(any(grepl("No landings in the final historical year", unlist(Hist@Log))))
  }

  om@CatchFrac <- list(matrix(c(0.5, 0.5), 1, 2), NULL)
  expect_error(Simulate(om, silent = TRUE), "no landings in the final historical year")
})

test_that("the default catch split accounts for stock targeting weights", {
  om <- .StartUp(MultiStockOM, nSim = 2, silent = TRUE)
  om@Fleet[[1]][[1]]@Effort@Effort <- om@Fleet[[1]][[1]]@Effort@Effort * 4
  Hist <- Simulate(om, silent = TRUE)
  .expect_targets_met(Hist, om)
  nYear <- length(Years(Hist, 'H'))
  expect_equal(as.numeric(Hist@Landings[, 1, nYear, 1] / Hist@Landings[, 1, nYear, 2]), c(4, 4), tolerance = 0.02)
})

test_that("a fleet with zero retention keeps its input q ratio", {
  om <- .zero_fleet_om(TwoFleetOM, 'Retention')
  om@Fleet[[1]][[1]]@Catchability@Efficiency <- om@Fleet[[1]][[1]]@Catchability@Efficiency * 0.5
  Hist <- Simulate(om, silent = TRUE)
  .expect_targets_met(Hist, om)
  nYear <- length(Years(Hist, 'H'))
  expect_true(all(Hist@Landings[, 1, nYear, 1] == 0))
  expect_equal(.terminal_q(Hist, 1) / .terminal_q(Hist, 2), c(0.5, 0.5), tolerance = 1e-8)
})

test_that("a depletion target for a stock that is never fished is an error", {
  expect_error(Simulate(.zero_fleet_om(SingleStockOM, 'Efficiency'), silent = TRUE), "not fished by any fleet")

  om <- .zero_fleet_om(MultiStockOM, 'Effort') |> .zero_fleet_om('Effort', fl = 2)
  expect_error(Simulate(om, silent = TRUE), "not fished by any fleet")
})

test_that("q is calibrated for one fleet with zero Efficiency in the first year", {
  om <- .zero_fleet_om(SingleStockOM, 'Efficiency', 1)
  Hist <- Simulate(om, silent = TRUE)
  .expect_targets_met(Hist, om)
  expect_true(all(is.finite(Hist@OM@Fleet[[1]][[1]]@Catchability@Efficiency)))
})

test_that("q is calibrated when a fleet is closed in every area in the final year", {
  om <- AddFleet(SeasonalSpatialOM, 'Second', SeasonalSpatialOM@Fleet[[1]][[1]]) |>
    .StartUp(nSim = 2, silent = TRUE)
  nYear <- length(Years(om, 'H'))
  Closure <- ExtendYears(om@Fleet[[1]][[1]]@Closure, Years = Years(om))
  Closure[, nYear, ] <- 0
  om@Fleet[[1]][[1]]@Closure <- Closure
  Hist <- Simulate(om, silent = TRUE)

  Achieved <- as.numeric(Hist@SBiomass[, 1, nYear] / SB0(Hist, Reduce = FALSE)[, 1, nYear])
  if (om@Stock[[1]]@Depletion@Reference == 'B0')
    Achieved <- as.numeric(Hist@Biomass[, 1, nYear] / B0(Hist, Reduce = FALSE)[, 1, nYear])
  expect_equal(Achieved, rep_len(as.numeric(om@Stock[[1]]@Depletion@Final), 2), tolerance = 1e-3)
  expect_true(all(Hist@Landings[, 1, nYear, 1] == 0))
  expect_true(all(Hist@Landings[, 1, nYear, 2] > 0))
  expect_equal(.terminal_q(Hist, 1), .terminal_q(Hist, 2), tolerance = 1e-8)
  expect_true(any(grepl("closed in every area", unlist(Hist@Log))))
})
