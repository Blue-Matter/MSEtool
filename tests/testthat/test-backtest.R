.BTCache <- new.env()

.BTHist <- function(name, nSim = 2, pYear = 5) {
  key <- paste(name, nSim, pYear)
  if (is.null(.BTCache[[key]])) {
    OM <- get(name)
    nSim(OM)  <- nSim
    pYear(OM) <- pYear
    .BTCache[[key]] <- Simulate(OM, silent = TRUE)
  }
  .BTCache[[key]]
}

# realised (original) values of the moved years in `Hist` vs the first MP of `MSE`
.ExpectReproduced <- function(Hist, MSE, Years) {
  yc <- as.character(Years)
  SB <- MSE@SBiomass[, , yc, 1, drop = FALSE]
  expect_equal(as.vector(SB), as.vector(ExtendSims(Hist@SBiomass[, , yc, drop = FALSE], dim(SB)[1])),
               tolerance = 1e-8)
  L <- MSE@Landings[, , yc, , 1, drop = FALSE]
  expect_equal(as.vector(L), as.vector(ExtendSims(Hist@Landings[, , yc, , drop = FALSE], dim(L)[1])),
               tolerance = 1e-8)
  E <- MSE@Effort[, yc, , 1, drop = FALSE]
  expect_equal(as.vector(E), as.vector(ExtendSims(Hist@Effort[, yc, , drop = FALSE], dim(E)[1])),
               tolerance = 1e-8)
}

.BoundRecDevs <- function(Hist) {
  purrr::map(Hist@OM@Stock, \(st) {
    H <- st@SRR@RecDevHist
    P <- st@SRR@RecDevProj
    n <- max(dim(H)[1], dim(P)[1])
    cbind(ExtendSims(H, n), ExtendSims(P, n))
  })
}

test_that("Backtest() moves the final historical year and keeps the timeline", {
  skip_on_cran()
  Hist <- .BTHist("SingleStockOM")
  CY   <- CurrentYear(Hist) - 4
  BT   <- Backtest(Hist, CY)

  expect_equal(CurrentYear(BT), CY)
  expect_equal(nYear(BT), nYear(Hist) - 4)
  expect_equal(pYear(BT), pYear(Hist) + 4)
  expect_equal(Years(BT), Years(Hist))
  expect_equal(BT@OM@Stock[[1]]@CurrentYear, CY)
  expect_equal(BT@OM@Fleet[[1]][[1]]@nYear, nYear(BT))
  expect_equal(as.numeric(dimnames(BT@SBiomass)$Year), Years(BT, 'H'))
  expect_equal(as.numeric(dimnames(BT@Number[[1]])$Year), Years(BT, 'H'))
  expect_equal(as.numeric(dimnames(BT@OM@Stock[[1]]@SRR@RecDevHist)$Year), Years(BT, 'H'))
  expect_equal(as.numeric(dimnames(BT@OM@Stock[[1]]@SRR@RecDevProj)$Year), Years(BT, 'P'))
  expect_equal(.BoundRecDevs(BT), .BoundRecDevs(Hist))

  Data <- BT@Data[[1]][[1]]
  expect_equal(max(Data@Years), CY)
  expect_equal(Data@YearLH, CY)
  expect_equal(max(as.numeric(dimnames(Data@Landings@Value)[[1]])), CY)

  expect_equal(BT@OM@Misc$Backtest$CurrentYear, CurrentYear(Hist))
  expect_equal(as.numeric(dimnames(BT@OM@Misc$Backtest$Effort)$Year), CY + 1:4)
})

test_that("Backtest() returns the object unchanged for the current final year and checks its arguments", {
  skip_on_cran()
  Hist <- .BTHist("SingleStockOM")
  CY   <- CurrentYear(Hist)

  expect_identical(Backtest(Hist, CY), Hist)
  expect_error(Backtest(Hist, CY + 1), "within the historical period")
  expect_error(Backtest(Hist, min(Years(Hist)) - 1), "within the historical period")
  expect_error(Backtest(Hist, CY - 0.5), "whole year")
  expect_error(Backtest(Hist, CY - 2, pYear = pYear(Hist) + 3), "extends past")
  expect_error(Backtest(Hist, CY - 2, pYear = 0), "positive whole number")
  expect_error(Backtest(Hist@OM, CY - 2))
})

test_that("RealisedMP() reproduces the realised history", {
  skip_on_cran()
  for (om in c("SingleStockOM", "TwoFleetOM", "SeasonalSpatialOM", "ComplexOM", "HermOM", "MultiStockOM")) {
    Hist <- .BTHist(om)
    BT   <- Backtest(Hist, CurrentYear(Hist) - 3, pYear = 3)
    MSE  <- Project(BT, MPs = list(Realised = RealisedMP(Hist), CurrentCatch = CurrentCatch), silent = TRUE)
    .ExpectReproduced(Hist, MSE, Years(BT, 'P'))
    expect_equal(dimnames(MSE@SBiomass)$MP, c("Realised", "CurrentCatch"), label = om)
  }
})

test_that("Backtest() re-derives allocations derived from recent history", {
  skip_on_cran()
  Hist <- .BTHist("TwoFleetOM")
  expect_true("FleetAllocation" %in% names(Hist@OM@Misc$DerivedAllocation))

  BT <- Backtest(Hist, CurrentYear(Hist) - 3)
  for (sl in names(Hist@OM@Misc$DerivedAllocation))
    expect_true(all(purrr::map_lgl(methods::slot(BT@OM, sl), is.null)), label = sl)

  Derived <- .CheckFleetAllocation(BT)@OM@FleetAllocation[[1]]
  Removals <- apply(ArraySum(BT@Landings, BT@Discards), c(1, 3, 4), sum)
  expect_equal(unname(Derived), unname(.RecentShare(Removals)$Share))
})

test_that("Backtest() to the first year and chained backtests match a direct backtest", {
  skip_on_cran()
  Hist <- .BTHist("SingleStockOM")
  First <- min(Years(Hist))

  BT1 <- Backtest(Hist, First)
  expect_equal(nYear(BT1), 1)
  MSE <- Project(BT1, MPs = list(Realised = RealisedMP(Hist)), silent = TRUE)
  .ExpectReproduced(Hist, MSE, Years(Hist, 'H')[-1])

  CY <- CurrentYear(Hist)
  Chained <- Backtest(Backtest(Hist, CY - 2), CY - 5)
  Direct  <- Backtest(Hist, CY - 5)
  expect_equal(Chained@OM@Misc$Backtest, Direct@OM@Misc$Backtest)
  expect_equal(Chained@SBiomass, Direct@SBiomass)
  expect_equal(.BoundRecDevs(Chained), .BoundRecDevs(Direct))
  expect_equal(Chained@Data, Direct@Data)
  D <- Direct@Data[[1]][[1]]
  D@Misc$AdviceYear <- CY - 1
  D@Misc$Sim <- 2
  expect_equal(RealisedMP(Chained)(D), RealisedMP(Hist)(D))
  expect_equal(RealisedMP(Hist)(D)@Effort, Hist@Effort[min(2, nSim(Hist)), as.character(CY - 1), ],
               ignore_attr = TRUE)
})

test_that("Backtest() shortens the projection period with pYear", {
  skip_on_cran()
  Hist <- .BTHist("SingleStockOM")
  CY   <- CurrentYear(Hist) - 4
  BT   <- Backtest(Hist, CY, pYear = 2)

  expect_equal(Years(BT), seq(min(Years(Hist)), CY + 2))
  expect_equal(BT@OM@Stock[[1]]@Years, Years(BT))
  expect_equal(as.numeric(dimnames(BT@OM@Stock[[1]]@SRR@RecDevProj)$Year), CY + 1:2)
  expect_equal(max(as.numeric(dimnames(BT@OM@Fleet[[1]][[1]]@Catchability@Efficiency)$Year)), CY + 2)
  expect_equal(max(as.numeric(dimnames(BT@Unfished@Dynamic@SBiomass)$Year)), CY + 2)
})

test_that("Backtest() works with Subset(Sims =) before or after", {
  skip_on_cran()
  Hist <- .BTHist("SingleStockOM", nSim = 3)
  CY   <- CurrentYear(Hist) - 3
  MP   <- list(Realised = RealisedMP(Hist), CurrentCatch = CurrentCatch)

  Before <- Project(Backtest(Subset(Hist, Sims = 2:3), CY, pYear = 3), MPs = MP, silent = TRUE)
  After  <- Project(Subset(Backtest(Hist, CY, pYear = 3), Sims = 2:3), MPs = MP, silent = TRUE)
  Full   <- Project(Backtest(Hist, CY, pYear = 3), MPs = MP, silent = TRUE)

  expect_equal(Before@SBiomass, After@SBiomass)
  expect_equal(unname(Before@SBiomass), unname(Full@SBiomass[2:3, , , , drop = FALSE]))
  expect_equal(unname(Before@Landings), unname(Full@Landings[2:3, , , , , drop = FALSE]))

  Sub <- Subset(Hist, Sims = 2:3)
  Own <- Project(Backtest(Sub, CY, pYear = 3), MPs = list(Realised = RealisedMP(Sub)), silent = TRUE)
  expect_equal(Own@SBiomass[, , , 1], Before@SBiomass[, , , 1])
})

test_that("Backtest() recalculates FCurrent for the new final year", {
  skip_on_cran()
  Hist <- .BTHist("SingleStockOM")
  CY   <- CurrentYear(Hist) - 4
  BT   <- Backtest(Hist, CY)

  Expected <- .FCurrentApical(BT) |> ReduceDims()
  expect_equal(BT@Reference@MSY@Misc$FCurrent, Expected)
  expect_equal(dimnames(BT@Reference@MSY@Misc$FCurrent)$Year, as.character(CY))

  Hist@OM@Control$RefYears <- CY - 5
  BT <- Backtest(Hist, CY)
  expect_equal(BT@Reference@MSY@Misc$FCurrent, Expected)
})

test_that("Backtest() with a conditioned index reproduces the observed index and drops later observations", {
  skip_on_cran()
  OM <- SingleStockOM
  nSim(OM)  <- 2
  pYear(OM) <- 3
  Hist0 <- Simulate(OM, silent = TRUE)
  fl <- FleetNames(Hist0)[1]
  HistYears <- Years(Hist0, 'H')
  ProjYears <- Years(Hist0, 'P')

  set.seed(3)
  Obs <- as.numeric(Hist0@SBiomass[1, 1, ]) * exp(stats::rnorm(length(HistYears), 0, 0.2))
  ProjValue <- c(NA, 1, NA)
  Index <- matrix(c(Obs / mean(Obs), ProjValue), ncol = 1,
                  dimnames = list(as.character(c(HistYears, ProjYears)), fl))
  OM@Data <- list(Data(Years = c(HistYears, ProjYears), CPUE = IndicesData(Name = fl, Value = Index)))
  Hist <- Simulate(OM, silent = TRUE)

  CY <- CurrentYear(Hist) - 4
  BT <- Backtest(Hist, CY)
  OMIndex <- BT@OM@Data[[1]]@CPUE@Value
  expect_false(any(as.numeric(rownames(OMIndex)) %in% (CY + 1:4)))
  expect_equal(OMIndex[as.character(ProjYears), 1], ProjValue, ignore_attr = TRUE)

  MSE <- Project(BT, MPs = list(Realised = RealisedMP(Hist)), silent = TRUE)
  Moved <- as.character(CY + 1:3)
  for (s in seq_len(nSim(Hist))) {
    Proj <- MSE@PPD[[1]][[s]][[1]]@CPUE@Value[Moved, fl]
    Real <- Hist@Data[[min(s, length(Hist@Data))]][[1]]@CPUE@Value[Moved, fl]
    expect_equal(unname(Proj), unname(Real), tolerance = 1e-8)
  }
})

test_that("index qInc counts from the original final historical year", {
  OM <- new("om")
  OM@nYear <- 10
  OM@pYear <- 5
  OM@CurrentYear <- 2020
  OM@Seasons <- 1
  expect_equal(.qIncElapsed(OM, 2019:2022), c(0, 0, 1, 2))
  OM@Misc$Backtest <- list(LastTimeStep = 2024)
  expect_equal(.qIncElapsed(OM, c(2021, 2024, 2026)), c(0, 0, 2))
})
