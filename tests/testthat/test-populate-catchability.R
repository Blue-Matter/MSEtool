# qInc/qCV must be applied to projection Efficiency once, however often the fleet is re-populated

ProjEfficiency <- function(om, pYear) {
  q <- om@Fleet[[1]][[1]]@Catchability@Efficiency
  q[, tail(colnames(q), pYear), drop = FALSE]
}

test_that("re-populating a Catchability object does not re-apply qInc or qCV", {
  C0 <- Catchability(Efficiency = 0.5, qInc = c(-1, 3), qCV = 0.2)
  set.seed(1)
  Pop <- PopulateCatchability(C0, nSim = 3, HistYears = 2001:2010,
                              ProjYears = 2011:2015)
  expect_length(Pop@qInc, 3)
  expect_equal(Pop@qCV, 0.2)

  set.seed(99)
  RePop <- PopulateCatchability(Pop, nSim = 3, HistYears = 2001:2010,
                                ProjYears = 2011:2015)
  expect_identical(RePop@Efficiency, Pop@Efficiency)
  expect_identical(RePop@qInc, Pop@qInc)
  expect_identical(RePop@qCV, Pop@qCV)
})

test_that("qInc compounds per calendar year in a seasonal model", {
  Pop <- PopulateCatchability(Catchability(qInc = c(2, -4)), nSim = 2,
                              HistYears = 2010 + (0:7) / 4,
                              ProjYears = 2012 + (0:7) / 4)
  Elapsed <- (1:8) / 4
  expect_equal(unname(Pop@Efficiency[, as.character(2012 + (0:7) / 4)]),
               rbind(1.02^Elapsed, 0.96^Elapsed))
})

test_that("editing a populated fleet and re-populating leaves projection Efficiency unchanged", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 3
  om@pYear <- 5
  om@Fleet[[1]][[1]]@Catchability@qInc <- 2
  om@Fleet[[1]][[1]]@Catchability@qCV <- 0.2

  om <- Populate(om, silent = TRUE)
  q1 <- ProjEfficiency(om, 5)

  om@Fleet[[1]][[1]]@Effort@Effort[, 1] <- 1e-6
  om <- Populate(om, silent = TRUE)
  expect_identical(ProjEfficiency(om, 5), q1)

  om <- Populate(om, silent = TRUE, force = TRUE)
  expect_identical(ProjEfficiency(om, 5), q1)
})

test_that("changing qInc after populating replaces the trend and keeps the qCV deviations", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 3
  om@pYear <- 5
  om@Fleet[[1]][[1]]@Catchability@qInc <- 2
  om@Fleet[[1]][[1]]@Catchability@qCV <- 0.2
  om <- Populate(om, silent = TRUE)

  q <- om@Fleet[[1]][[1]]@Catchability@Efficiency
  LastHist <- q[, ncol(q) - 5]
  qCVMult <- om@Fleet[[1]][[1]]@Catchability@Misc$qAdjust$qCV$Multiplier

  om@Fleet[[1]][[1]]@Catchability@qInc <- 3
  om <- Populate(om, silent = TRUE)
  expected <- LastHist * outer(rep(1, 3), 1.03^(1:5)) * qCVMult
  expect_equal(unname(ProjEfficiency(om, 5)), unname(expected))

  om@Fleet[[1]][[1]]@Catchability@qInc <- 0
  om <- Populate(om, silent = TRUE)
  expect_null(om@Fleet[[1]][[1]]@Catchability@qInc)
  expect_equal(unname(ProjEfficiency(om, 5)), unname(LastHist * qCVMult))
})

test_that("a user Efficiency spans the historical and projection years", {
  Pop <- PopulateCatchability(Catchability(Efficiency = 0.5), nSim = 2,
                              HistYears = 2001:2010, ProjYears = 2011:2013)
  expect_equal(colnames(Pop@Efficiency), as.character(2001:2013))
  expect_true(all(Pop@Efficiency == 0.5))

  Pop <- PopulateCatchability(Catchability(Efficiency = 0.5, qInc = 2), nSim = 2,
                              HistYears = 2001:2010, ProjYears = 2011:2013)
  expect_true(all(Pop@Efficiency[, as.character(2001:2010)] == 0.5))
  expect_equal(unname(Pop@Efficiency[1, as.character(2011:2013)]), 0.5 * 1.02^(1:3))
})

test_that("an OM with Efficiency set for some fleets only simulates and projects", {
  skip_on_cran()
  for (Name in c('TwoFleetOM', 'MultiStockOM')) {
    om <- get(Name)
    om@nSim  <- 2
    om@pYear <- 3
    st <- length(om@Fleet)
    om@Fleet[[st]][[2]]@Catchability@Efficiency <- 0.1
    Hist <- Simulate(om, silent = TRUE)
    q <- Hist@OM@Fleet[[st]][[2]]@Catchability@Efficiency
    expect_equal(ncol(q), length(Years(Hist@OM, 'Historical')) + 3, label = Name)
    MSE <- Project(Hist, MPs = 'CurrentEffort', parallel = FALSE, silent = TRUE)
    expect_length(MSE@Log$error, 0)
    expect_true(all(is.finite(MSE@Landings)), label = Name)
  }
})
