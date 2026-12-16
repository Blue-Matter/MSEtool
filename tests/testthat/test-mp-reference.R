# Regression tests for the reference MPs (R/mp-reference.R). Real
# Simulate()/Project() calls on the seasonal example OM, so kept out of the
# CRAN check budget -- see skip_on_cran() below.

test_that("refMSY* realises its annual MSY target on a seasonal OM", {
  skip_on_cran()
  # .RefMSYAdvice() returns a fixed annual removals figure (fraction * MSY)
  # as `Advice@TAC`. refMSY* has `Interval = 1` (year) and no `EverySeason`,
  # so the framework's `SeasonalAllocation` weighting distributes that
  # annual figure across the OM's seasons automatically.
  data(SeasonalSpatialOM, envir = environment())
  om <- SeasonalSpatialOM
  om@nSim <- 1
  set.seed(1)
  hist <- Simulate(om, silent = TRUE)

  # refMSY50 (fraction = 0.5) is used rather than refMSY (fraction = 1)
  # because fishing this particular stock at exactly 100% of MSY as a
  # constant catch is genuinely unstable (a known property of constant-
  # catch strategies under recruitment variability) and collapses the
  # stock after a few years regardless of the seasonal-scaling fix under
  # test. refMSY50 exercises the same `.RefMSYAdvice()` code path and
  # stays stable, isolating the behaviour this test targets.
  mse <- Project(hist, MPs = "refMSY50", parallel = FALSE, silent = TRUE)

  expect_s4_class(mse, "mse")
  expect_false(anyNA(mse@SBiomass))
  expect_gt(min(mse@SBiomass), 0)

  TotalRemovals <- mse@Landings + mse@Discards
  PerSeason     <- apply(TotalRemovals, 3, sum)

  Seasons      <- om@Seasons
  FirstYearIdx <- seq_len(Seasons)
  AnnualCatch  <- sum(PerSeason[FirstYearIdx])

  MSYTarget <- 0.5 * (as.numeric(MSYLandings(hist)) + as.numeric(MSYDiscards(hist)))

  # Under `FullComplianceImp`, realised removals should match the intended
  # annual target closely (not the ~Seasons-fold overcatch of the bug).
  expect_equal(AnnualCatch, MSYTarget, tolerance = 0.01)
})

.ProjMean <- function(df, Years) {
  df <- df[df$Period == 'Projection' & floor(df$Year) %in% Years, ]
  as.vector(tapply(df$Value, df$Sim, mean))
}

test_that("refFMSY fishes a seasonal OM at FMSY and reaches SBMSY", {
  skip_on_cran()
  om <- SeasonalSpatialOM
  om@nSim  <- 2
  om@pYear <- 60
  om@Stock[[1]]@SRR@SD <- 0
  om@Stock[[1]]@Spatial <- new('spatial')
  for (i in seq_along(om@Fleet[[1]]))
    om@Fleet[[1]][[i]]@Closure <- NULL
  hist <- Simulate(om, silent = TRUE)
  mse  <- Project(hist, MPs = "refFMSY", parallel = FALSE, silent = TRUE)

  LastYrs <- max(floor(Years(hist, 'P'))) - 4:0
  expect_equal(.ProjMean(F_FMSY(mse), LastYrs), c(1, 1), tolerance = 1e-3)
  expect_equal(.ProjMean(SB_SBMSY(mse), LastYrs), c(1, 1), tolerance = 0.01)
})

test_that("refFMSY reaches SBMSY and MSY on an annual OM", {
  skip_on_cran()
  om <- SingleStockOM
  om@nSim  <- 3
  om@pYear <- 80
  om@Stock[[1]]@SRR@SD <- 0
  om@Stock[[1]]@Spatial <- new('spatial')
  om@Stock[[1]]@Depletion@Final <- 0.4
  hist <- Simulate(om, silent = TRUE)
  mse  <- Project(hist, MPs = "refFMSY", parallel = FALSE, silent = TRUE)

  LastYr <- max(Years(hist, 'P'))
  expect_equal(.ProjMean(SB_SBMSY(mse), LastYr), rep(1, 3), tolerance = 1e-3)

  Removals <- ExtendSims(apply(ArraySum(mse@Landings, mse@Discards), c(1, 3), sum), 3)
  MSY <- ExtendSims(hist@Reference@MSY@MSYLandings, 3)[, 1, 1] +
    ExtendSims(hist@Reference@MSY@MSYDiscards, 3)[, 1, 1]
  expect_equal(unname(Removals[, as.character(LastYr)] / MSY), rep(1, 3), tolerance = 1e-3)
})

.RefFMSYHist <- function(RefYears = NULL) {
  om <- SingleStockOM
  om@nSim  <- 2
  om@pYear <- 3
  om@Control$RefYears <- RefYears
  Simulate(om, silent = TRUE)
}

.ExpectFishedAtFMSY <- function(Hist) {
  mse <- Project(Hist, MPs = "refFMSY", parallel = FALSE, silent = TRUE)
  df  <- F_FMSY(mse)
  expect_equal(df$Value[df$Period == 'Projection'], rep(1, 6), tolerance = 1e-3)
}

test_that("refFMSY fishes at FMSY when the reference points are recalculated after Simulate()", {
  skip_on_cran()
  hist <- .RefFMSYHist()
  FCurrent <- hist@Reference@MSY@Misc$FCurrent
  for (Fun in list(CalcMSY, CalcMSYCpp)) {
    hist@Reference@MSY <- Fun(hist, silent = TRUE)
    expect_equal(as.vector(hist@Reference@MSY@Misc$FCurrent), as.vector(FCurrent))
    .ExpectFishedAtFMSY(hist)
  }
  hist@Reference@MSY <- CalcMSY(hist, Years = c(2010, 2028), silent = TRUE)
  .ExpectFishedAtFMSY(hist)
})

test_that("refFMSY fishes at FMSY when RefYears is not the last historical year", {
  skip_on_cran()
  Last <- max(Years(SingleStockOM, 'Historical'))
  .ExpectFishedAtFMSY(.RefFMSYHist(Last - 10))
  .ExpectFishedAtFMSY(.RefFMSYHist(c(Last, Last + 2)))
})

test_that("CalcMSY() keeps the annual current fishing mortality of a seasonal hist", {
  skip_on_cran()
  om <- SeasonalSpatialOM
  om@nSim  <- 2
  om@pYear <- 3
  hist <- Simulate(om, silent = TRUE)
  FCurrent <- hist@Reference@MSY@Misc$FCurrent
  hist@Reference@MSY <- CalcMSY(hist, silent = TRUE)
  expect_equal(as.vector(hist@Reference@MSY@Misc$FCurrent), as.vector(FCurrent))
})

test_that("CalcMSY() has no current fishing mortality for an OM", {
  skip_on_cran()
  om <- SingleStockOM
  om@nSim <- 2
  expect_null(CalcMSY(om, silent = TRUE)@Misc$FCurrent)
})

test_that("refFMSY records a warning when the current fishing mortality is not available", {
  skip_on_cran()
  hist <- .RefFMSYHist()
  hist@Reference@MSY@Misc$FCurrent <- NULL
  mse <- Project(hist, MPs = c("refFMSY", "refMSY"), parallel = FALSE, silent = TRUE)
  Msg <- vapply(mse@Log$warning, \(w) w$message, character(1))
  MP  <- vapply(mse@Log$warning, \(w) w$mp %||% '', character(1))
  Hit <- grepl("last historical year is not available", Msg)
  expect_true(any(Hit))
  expect_true(all(MP[Hit] == "refFMSY"))
})
