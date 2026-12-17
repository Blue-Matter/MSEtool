# TwoFleetOM has zero effort for every fleet in the first historical year;
# sim 2 is also zeroed in a later year so the fallback is per (sim, year).

.MaxSelBySimYear <- function(fleet)
  apply(fleet@Selectivity@MeanAtAge, c('Sim', 'Year'), max)

test_that("CombineFleets() keeps at-age curves defined in years where every fleet has zero F", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 3
  om@pYear <- 4
  om <- Populate(om, silent = TRUE)
  zeroYear <- dimnames(om@Fleet[[1]][[1]]@Effort@Effort)$Year[5]
  for (fl in 1:2) om@Fleet[[1]][[fl]]@Effort@Effort[2, zeroYear] <- 0

  src <- om@Fleet[[1]]
  expect_true(all(purrr::map_lgl(src, \(f) all(f@Effort@Effort[, 1] == 0))))

  omc <- CombineFleets(om, silent = TRUE)
  fleet <- omc@Fleet[[1]][[1]]

  expect_true(all(.MaxSelBySimYear(fleet) == 1))
  expect_true(all(apply(fleet@Retention@MeanAtAge, c('Sim', 'Year'), max) > 0))
  expect_true(all(WeightFleetSelected(fleet) > 0))
  expect_true(all(WeightFleetRetained(fleet) > 0))
  expect_equal(unname(fleet@Effort@Effort[2, zeroYear]), 0)

  q <- purrr::map_dbl(src, \(f) f@Catchability@Efficiency[2, zeroYear])
  qSel <- q[1] * src[[1]]@Selectivity@MeanAtAge[2, , 1, 1] +
    q[2] * src[[2]]@Selectivity@MeanAtAge[2, , 1, 1]
  expect_equal(fleet@Selectivity@MeanAtAge[2, , zeroYear, 1], qSel / max(qSel))

  set.seed(1)
  hist <- Simulate(omc, silent = TRUE)
  expect_true(all(.MaxSelBySimYear(hist@OM@Fleet[[1]][[1]]) > 0))
  expect_no_error(
    Project(hist, MPs = "CurrentCatch", parallel = FALSE, silent = TRUE)
  )
})

test_that("CombineFleets() preserves the dead discards of the fleets", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 2
  om@pYear <- 2
  om <- Populate(om, silent = TRUE)
  offYear <- dimnames(om@Fleet[[1]][[2]]@Effort@Effort)$Year[10]
  onYear  <- dimnames(om@Fleet[[1]][[2]]@Effort@Effort)$Year[15]
  om@Fleet[[1]][[2]]@Effort@Effort[, offYear] <- 0

  # at-age curve in effect in a year (time-invariant dimensions have length 1)
  AtAge <- \(x, sim, year) {
    yr <- findInterval(as.numeric(year), as.numeric(dimnames(x)$Year))
    x[min(sim, dim(x)[1]), , yr, 1]
  }
  # total dead F-at-age of a stock's fleets: retained plus dead discards
  DeadF <- \(fleets, sim, year) purrr::map(fleets, \(f) {
    ret <- AtAge(f@Retention@MeanAtAge, sim, year)
    f@Effort@Effort[sim, year] * f@Catchability@Efficiency[sim, year] *
      AtAge(f@Selectivity@MeanAtAge, sim, year) *
      (ret + (1 - ret) * AtAge(f@DiscardMortality@MeanAtAge, sim, year))
  }) |> Reduce(f = `+`)

  # every fleet with a discard mortality of 1
  om1 <- om
  for (fl in 1:2) {
    om1@Fleet[[1]][[fl]]@Retention@MeanAtAge[] <- 0.5
    om1@Fleet[[1]][[fl]]@DiscardMortality@MeanAtAge[] <- 1
  }
  omc <- CombineFleets(om1, silent = TRUE)
  expect_equal(range(omc@Fleet[[1]][[1]]@DiscardMortality@MeanAtAge), c(1, 1))
  expect_equal(DeadF(omc@Fleet[[1]], 1, onYear), DeadF(om1@Fleet[[1]], 1, onYear))

  # fleets that differ in retention and discard mortality, including a value of 1
  omMix <- om1
  omMix@Fleet[[1]][[1]]@Retention@MeanAtAge[] <- 0.8
  omMix@Fleet[[1]][[1]]@DiscardMortality@MeanAtAge[] <- 0.2
  omMix@Fleet[[1]][[2]]@Retention@MeanAtAge[] <- 0
  omc <- CombineFleets(omMix, silent = TRUE)
  for (sim in 1:2)
    expect_equal(DeadF(omc@Fleet[[1]], sim, onYear), DeadF(omMix@Fleet[[1]], sim, onYear))

  # no discards: weighted by total F, so between the values of the fleets
  omRet <- om1
  for (fl in 1:2) {
    omRet@Fleet[[1]][[fl]]@Retention@MeanAtAge[] <- 1
    omRet@Fleet[[1]][[fl]]@DiscardMortality@MeanAtAge[] <- c(0.2, 0.4)[fl]
  }
  disc <- CombineFleets(omRet, silent = TRUE)@Fleet[[1]][[1]]@DiscardMortality@MeanAtAge
  disc <- AtAge(disc, 1, onYear)
  expect_true(all(disc[disc > 0] >= 0.2 & disc[disc > 0] <= 0.4))
  expect_true(any(disc > 0.2 & disc < 0.4))

  # a fleet with no F in a year does not affect the combined value
  om2 <- om
  om2@Fleet[[1]][[1]]@DiscardMortality@MeanAtAge[] <- 0.2
  om2@Fleet[[1]][[2]]@DiscardMortality@MeanAtAge[] <- 1
  disc <- CombineFleets(om2, silent = TRUE)@Fleet[[1]][[1]]@DiscardMortality@MeanAtAge
  sel  <- AtAge(om2@Fleet[[1]][[1]]@Selectivity@MeanAtAge, 1, offYear) > 0
  expect_equal(range(AtAge(disc, 1, offYear)[sel]), c(0.2, 0.2))
})

test_that(".FillZeroWeights() fills only the (sim, year) cells where weights sum to zero", {
  dn <- list(Sim = 1:2, Year = 2001:2002)
  w1 <- array(c(0, 1, 0, 2), c(2, 2), dn)
  w2 <- array(c(0, 3, 0, 0), c(2, 2), dn)
  fill1 <- array(5, c(2, 2), dn)
  fill2 <- array(7, c(2, 2), dn)

  out <- .FillZeroWeights(list(w1, w2), list(fill1, fill2))
  expect_equal(out[[1]], array(c(5, 1, 5, 2), c(2, 2), dn))
  expect_equal(out[[2]], array(c(7, 3, 7, 0), c(2, 2), dn))

  eq <- .FillZeroWeights(list(w1, w2))
  expect_equal(eq[[1]], array(c(1, 1, 1, 2), c(2, 2), dn))
  expect_equal(eq[[2]], array(c(1, 3, 1, 0), c(2, 2), dn))
})

test_that(".FleetCommonOrWeightedMean() keeps a value shared by every fleet exactly", {
  dn <- list(Sim = 1, Year = 2001:2003)
  w  <- list(array(c(0.1, 0.7, 1/3), c(1, 3), dn), array(c(0.9, 0.3, 2/3), c(1, 3), dn))

  same <- list(array(1, c(1, 3), dn), array(1, c(1, 3), dn))
  expect_identical(.FleetCommonOrWeightedMean(same, w), same[[1]])

  diff <- list(array(1, c(1, 3), dn), array(2, c(1, 3), dn))
  expect_equal(.FleetCommonOrWeightedMean(diff, w), .FleetWeightedMean(diff, w))
})

test_that(".CheckEffortAcrossStocks() ignores rounding differences between stocks", {
  FleetWithTargeting <- function(Targeting) {
    fleet <- methods::new('fleet')
    fleet@Effort@Targeting <- Targeting
    fleet
  }
  dn <- list(Sim = 1, Year = 2001:2006)
  # F-weighted mean of Targeting = 1 for every fleet, as CombineFleets() made it
  stock1 <- array(1 + c(-3, 0, 4, -1, 2, 0) * 1e-16, c(1, 6), dn)
  stock2 <- array(1 + c(-2, 0, 4, 0, 0, 0) * 1e-16, c(1, 6), dn)
  expect_no_error(.CheckEffortAcrossStocks(list(
    Female = list(Combined = FleetWithTargeting(stock1)),
    Male   = list(Combined = FleetWithTargeting(stock2)))))

  expect_error(.CheckEffortAcrossStocks(list(
    Female = list(Combined = FleetWithTargeting(1)),
    Male   = list(Combined = FleetWithTargeting(2)))),
    "differs between stocks")
})

# Two stocks and two or three fleets in one area. The stocks' effort trends differ, so
# the targeting weights vary by year, fleet and stock.
.TargetingOM <- function(nFleet = 3, nSim = 2) {
  om <- MultiStockOM
  om@nSim  <- nSim
  om@pYear <- 3
  for (st in 1:2) {
    om@Stock[[st]]@Spatial <- new('spatial')
    om@Stock[[st]]@Depletion@Final <- NULL
  }
  om <- Populate(om, silent = TRUE)
  if (nFleet == 3) {
    om <- AddFleet(om, 'Third', om@Fleet[[1]][[1]])
    om@Fleet[[2]][['Third']] <- om@Fleet[[2]][[1]]
    for (st in 1:2) om@Fleet[[st]][['Third']]@Name <- 'Third'
  }
  om@StockTargeting <- new('stocktargeting')
  nHist <- length(Years(om, 'Historical'))
  Trend <- list(seq(0.4, 1.6, length.out = nHist),
                seq(1.5, 0.5, length.out = nHist),
                seq(0.8, 1.3, length.out = nHist))
  for (fl in seq_len(nFleet)) {
    for (st in 1:2)
      om@Fleet[[st]][[fl]]@Catchability@Efficiency[] <- 0.05 * fl * st
    Effort <- om@Fleet[[2]][[fl]]@Effort@Effort
    om@Fleet[[2]][[fl]]@Effort@Effort <- sweep(Effort, 2, Trend[[fl]], '*')
  }
  Populate(om, silent = TRUE)
}

# F-at-age of a stock summed over fleets, at the stock's targeting weights
.TargetedF <- function(om, st, fleets, sim, year) {
  AtYear <- \(x) x[min(sim, dim(x)[1]), , findInterval(as.numeric(year), as.numeric(dimnames(x)$Year)), 1]
  Targ   <- om@StockTargeting@Targeting
  purrr::map(fleets, \(fl) {
    f <- om@Fleet[[st]][[fl]]
    f@Effort@Effort[min(sim, nrow(f@Effort@Effort)), year] *
      ExtendYears(f@Catchability@Efficiency, Years(om))[min(sim, nrow(f@Catchability@Efficiency)), year] *
      Targ[min(sim, dim(Targ)[1]), st, fl, year] * AtYear(f@Selectivity@MeanAtAge)
  }) |> Reduce(f = `+`)
}

test_that("CombineFleets() preserves F-at-age of every stock with stock targeting", {
  skip_on_cran()
  om  <- .TargetingOM()
  Targ <- om@StockTargeting@Targeting
  expect_gt(max(abs(Targ[, , 1, ] - Targ[, , 2, ])), 0.5)

  Groups <- list(Combined = FleetNames(om)[2:3])
  omc <- CombineFleets(om, Groups, silent = TRUE)
  expect_equal(dimnames(omc@StockTargeting@Targeting)$Fleet, FleetNames(omc))
  expect_equal(dimnames(omc@StockTargeting@Mean)$Fleet, FleetNames(omc))
  expect_equal(FleetNames(omc), c(FleetNames(om)[1], 'Combined'))

  for (st in 1:2) for (sim in 1:2) for (year in as.character(Years(om, 'Historical'))) {
    expect_equal(.TargetedF(omc, st, 2, sim, year), .TargetedF(om, st, 2:3, sim, year))
    expect_equal(.TargetedF(omc, st, 1, sim, year), .TargetedF(om, st, 1, sim, year))
  }

  hist  <- Simulate(om, silent = TRUE)
  histc <- Simulate(omc, silent = TRUE)
  expect_equal(histc@Biomass, hist@Biomass, tolerance = 1e-6)
})

test_that("a combined OM with stock targeting projects the same biomass as the separate fleets", {
  skip_on_cran()
  om    <- .TargetingOM(nFleet = 2)
  hist  <- Simulate(om, silent = TRUE)
  histc <- Simulate(CombineFleets(om, silent = TRUE), silent = TRUE)
  expect_equal(histc@Biomass, hist@Biomass, tolerance = 1e-6)
  mse  <- Project(hist, MPs = 'CurrentEffort', parallel = FALSE, silent = TRUE)
  msec <- Project(histc, MPs = 'CurrentEffort', parallel = FALSE, silent = TRUE)
  expect_equal(unname(msec@Biomass[, , 1, 1]), unname(mse@Biomass[, , 1, 1]), tolerance = 0.01)
})

test_that("CombineFleets() weights the targeting of the source fleets by their own F", {
  skip_on_cran()
  om  <- .TargetingOM()
  omc <- CombineFleets(om, list(Combined = FleetNames(om)[1:2]), silent = TRUE)
  yr  <- as.character(max(Years(om, 'Historical')))
  for (st in 1:2) {
    w <- purrr::map_dbl(1:2, \(fl) {
      f <- om@Fleet[[st]][[fl]]
      f@Effort@Effort[1, yr] * ExtendYears(f@Catchability@Efficiency, Years(om))[1, yr]
    })
    tau <- ExtendSims(om@StockTargeting@Targeting, 2)[1, st, 1:2, yr]
    expect_equal(omc@StockTargeting@Targeting[1, st, 1, yr], stats::weighted.mean(tau, w))
  }
})

test_that("CombineFleets() preserves F where the first fleet does not catch the first stock", {
  skip_on_cran()
  om <- .TargetingOM()
  om@Fleet[[1]][[1]]@Catchability@Efficiency[] <- 0
  omc <- CombineFleets(om, silent = TRUE)
  for (st in 1:2) for (year in as.character(Years(om, 'Historical')))
    expect_equal(.TargetedF(omc, st, 1, 1, year), .TargetedF(om, st, 1:3, 1, year))
})

test_that("a combined multi-stock OM with depletion targets and zero-effort years simulates and projects", {
  skip_on_cran()
  for (om in list(MultiStockOM, HermOM)) {
    om@nSim  <- 2
    om@pYear <- 2
    om  <- Populate(om, silent = TRUE)
    expect_true(all(om@Fleet[[1]][[1]]@Effort@Effort[, 1] == 0))
    omc <- CombineFleets(om, silent = TRUE)
    for (st in 1:2)
      expect_true(all(omc@Fleet[[st]][[1]]@Catchability@Efficiency > 0))
    hist <- Simulate(omc, silent = TRUE)
    expect_s4_class(Project(hist, MPs = 'CurrentEffort', parallel = FALSE, silent = TRUE), 'mse')
  }
})
