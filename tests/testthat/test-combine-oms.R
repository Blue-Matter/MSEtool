skip_on_cran()

.SmallOM <- function(Stock = NULL) {
  OM <- SingleStockOM
  nSim(OM)  <- 2
  pYear(OM) <- 2
  if (!is.null(Stock)) Stock(OM) <- Stock
  OM
}

.CheckCombined <- function(OM) {
  Hist <- Simulate(OM, silent = TRUE)
  expect_equal(names(Hist@Data[[1]]), StockNames(OM))
  for (d in Hist@Data[[1]]) expect_gt(sum(d@Landings@Value, na.rm = TRUE), 0)
  expect_s4_class(Project(Hist, MPs = "refFCurr", silent = TRUE), "mse")
  Hist
}

A <- .SmallOM()
B <- .SmallOM(ButterfishExStock)

test_that("OMs with no data can be combined, simulated and projected", {
  OM <- CombineOMs(list(A = A, B = B), silent = TRUE)
  expect_null(OM@Data)
  .CheckCombined(OM)
})

test_that("an OM with data can be combined with one without", {
  Real <- Simulate(A, silent = TRUE)@Data[[1]]
  WithData <- A
  WithData@Data <- Real
  Value <- Real[[1]]@Landings@Value

  for (OMs in list(list(A = WithData, B = B), list(B = B, A = WithData))) {
    OM <- CombineOMs(OMs, silent = TRUE)
    expect_equal(names(OM@Data), StockNames(OM))
    Hist <- .CheckCombined(OM)
    expect_equal(unname(Hist@Data[[1]][[StockNames(A)]]@Landings@Value[, 1]), unname(Value[, 1]))
  }
})

.Rename <- function(OM, Names) {
  names(OM@Stock) <- NULL
  for (i in seq_along(OM@Stock)) OM@Stock[[i]]@Name <- Names[i]
  OM
}

# recruitment deviations supplied, so they are the same in the combined OM
.FixRecDevs <- function(OM) {
  OM <- Populate(OM, silent = TRUE)
  for (i in seq_along(OM@Stock)) {
    Dev <- OM@Stock[[i]]@SRR@RecDevHist
    OM@Stock[[i]]@SRR@RecDevHist[] <- seq(0.8, 1.2, length.out = length(Dev))
    OM@Stock[[i]]@SRR@RecDevInit[] <- 1
  }
  OM
}

# the historical dynamics of every stock equal those of its own OM
.ExpectSameHistory <- function(OM_List, tolerance = 1e-3) {
  OM   <- CombineOMs(OM_List, silent = TRUE)
  Hist <- Simulate(OM, silent = TRUE)
  for (x in OM_List) {
    Own <- Simulate(x, silent = TRUE)
    st  <- match(StockNames(x), StockNames(OM))
    yr  <- match(Years(x, "H"), Years(OM, "H"))
    expect_equal(unname(Hist@Biomass[, st, yr, drop = FALSE]), unname(Own@Biomass), tolerance = tolerance)
    expect_equal(sum(Hist@Landings[, st, -yr, ]), 0)
  }
  expect_s4_class(Project(Hist, MPs = "refFCurr", silent = TRUE), "mse")
  Hist
}

test_that("the history of each stock is unchanged, including when it starts later", {
  A2 <- .FixRecDevs(A)
  B2 <- .FixRecDevs(B)
  Late <- B
  nYear(Late) <- 15
  Late <- .FixRecDevs(Late)
  .ExpectSameHistory(list(A = A2, B = B2))
  .ExpectSameHistory(list(A = A2, B = Late))
  .ExpectSameHistory(list(B = Late, A = A2))
})

test_that("seasonal OMs can be combined", {
  S1 <- SeasonalSpatialOM
  nSim(S1)  <- 2
  pYear(S1) <- 2
  S1 <- .FixRecDevs(S1)
  OM <- CombineOMs(list(A = S1, B = .Rename(S1, "S2")), silent = TRUE)
  expect_equal(c(OM@nYear, OM@pYear, OM@CurrentYear), c(S1@nYear, S1@pYear, S1@CurrentYear))
  .ExpectSameHistory(list(A = S1, B = .FixRecDevs(.Rename(S1, "S2"))))
})

test_that("stock complexes and Herm are combined", {
  Small <- function(OM) {
    nSim(OM)  <- 2
    pYear(OM) <- 2
    OM
  }
  Herm <- Small(HermOM)
  Herm@Herm[[1]]@From <- 1
  Herm@Herm[[1]]@To   <- 2
  OM <- CombineOMs(list(A = .Rename(Small(TwoFleetOM), "Other"), B = Herm), silent = TRUE)
  expect_equal(OM@Complexes, list(Other = 1L, Grouper = 2:3))
  expect_equal(c(OM@Herm[[1]]@From, OM@Herm[[1]]@To), StockNames(HermOM))
  Hist <- Simulate(OM, silent = TRUE)
  expect_equal(names(Hist@Data[[1]]), c("Other", "Grouper"))
  expect_s4_class(Project(Hist, MPs = "refFCurr", silent = TRUE), "mse")

  Cx <- Small(ComplexOM)
  OM <- CombineOMs(list(M = Cx, N = .Rename(Cx, c("X1", "X2"))), silent = TRUE)
  expect_equal(OM@Complexes, list("M StockComplex" = 1:2, "N StockComplex" = 3:4))
  expect_equal(names(OM@Obs), names(OM@Complexes))
})

test_that("Imp and allocations are combined", {
  X <- TwoFleetOM
  nSim(X)  <- 2
  pYear(X) <- 2
  Y <- X
  Stock(Y) <- ButterfishExStock
  ImpX <- Imp()
  ImpX@TAC@Mean <- 0.5
  X@Imp <- ImpX
  X@CatchFrac       <- list(matrix(c(0.8, 0.2), 1))
  X@Allocation      <- list(matrix(c(0.1, 0.9), 1))
  Y@EffortAllocation <- list(matrix(c(0.3, 0.7), 1))

  OM <- CombineOMs(list(A = X, B = Y), silent = TRUE)
  expect_equal(unname(OM@CatchFrac[[1]]), matrix(c(0.8, 0.2), 1))
  expect_equal(unname(OM@FleetAllocation[[1]]), matrix(c(0.1, 0.9), 1))
  expect_equal(unname(OM@EffortAllocation[[2]]), matrix(c(0.3, 0.7), 1))
  expect_null(OM@CatchFrac[[2]])
  expect_null(OM@EffortAllocation[[1]])

  OM <- Populate(OM, silent = TRUE)
  expect_true(all(OM@Imp[[1]][[1]]@TAC@Error == 0.5))

  Hist  <- Simulate(OM, silent = TRUE)
  Catch <- Hist@Landings[1, 1, nYear(OM), ]
  expect_equal(unname(Catch / sum(Catch)), c(0.8, 0.2), tolerance = 0.01)
  expect_s4_class(Project(Hist, MPs = "refFCurr", silent = TRUE), "mse")
})

test_that("observation errors are independent between stocks and user values are kept", {
  Error <- matrix(seq(0.5, 1.5, length.out = 44), 2, 22)
  X <- A
  X@Obs[[1]][[1]]@Landings <- CatchObs(CV = 0.1, Error = Error)
  Late <- B
  nYear(Late) <- 15
  OM <- Populate(CombineOMs(list(A = X, B = Late), silent = TRUE), silent = TRUE)
  expect_equal(unname(OM@Obs[[1]][[1]]@Landings@Error), Error)

  OM <- Populate(CombineOMs(list(A = A, B = B), silent = TRUE), silent = TRUE)
  expect_false(isTRUE(all.equal(OM@Obs[[1]][[1]]@Landings@Error, OM@Obs[[2]][[1]]@Landings@Error)))
})

test_that("InterimAdvice is combined when MPStartYear is the same", {
  Interim <- function(OM, TAC) {
    Yrs <- Years(OM, "P")
    OM@MPStartYear   <- Yrs[2]
    OM@InterimAdvice <- data.frame(Year = Yrs[1], Type = "TAC", Mean = TAC)
    OM
  }
  OM <- CombineOMs(list(A = Interim(A, 100), B = Interim(B, 5)), silent = TRUE)
  expect_equal(OM@InterimAdvice$Complex, StockNames(OM))
  expect_equal(OM@InterimAdvice$Mean, c(100, 5))
  .CheckCombined(OM)

  expect_warning(OM <- CombineOMs(list(A = Interim(A, 100), B = B), silent = TRUE), "MPStartYear")
  expect_null(OM@MPStartYear)
})

test_that("OMs with different current and projection years can be combined", {
  Interim <- function(OM, TAC) {
    Yrs <- Years(OM, "P")
    OM@MPStartYear   <- 2029
    OM@InterimAdvice <- data.frame(Year = Yrs[Yrs < 2029], Type = "TAC", Mean = TAC)
    OM
  }
  A4 <- A
  pYear(A4) <- 4
  B5 <- B
  CurrentYear(B5) <- CurrentYear(A) - 1
  nYear(B5) <- nYear(A) - 1
  pYear(B5) <- 5
  OM <- CombineOMs(list(A = Interim(A4, 100), B = Interim(B5, 5)), silent = TRUE)
  expect_equal(pYear(OM), 4)
  expect_true(all(OM@InterimAdvice$Year > CurrentYear(OM)))
  .CheckCombined(OM)
})

test_that("values named by a complex follow its new name", {
  Cx <- ComplexOM
  nSim(Cx)  <- 2
  pYear(Cx) <- 2
  Cx@Obs[[1]][[1]]@Landings <- list(StockComplex = CatchObs(CV = 0.1))
  OM <- CombineOMs(list(M = Cx, N = .Rename(Cx, c("X1", "X2"))), silent = TRUE)
  Hist <- Simulate(OM, silent = TRUE)
  for (d in Hist@Data[[1]]) expect_gt(sum(d@Landings@Value), 0)
})

test_that("stock names must be unique", {
  expect_error(CombineOMs(list(A = A, B = A), silent = TRUE), "Stock names must be different")
})

test_that("Reorder keeps complexes matched to their stocks", {
  for (OM in list(CombineOMs(list(A = A, B = B), silent = TRUE), Populate(MultiStockOM, silent = TRUE))) {
    Out <- Populate(Reorder(OM, Stocks = rev(StockNames(OM))), silent = TRUE)
    expect_equal(StockNames(Out), rev(StockNames(OM)))
    expect_equal(names(Out@Complexes), StockNames(Out))
    expect_equal(unname(unlist(Out@Complexes)), 1:2)
  }
  Out <- Reorder(ComplexOM, Stocks = rev(StockNames(ComplexOM)))
  expect_equal(Out@Complexes, list(StockComplex = 1:2))
})

test_that("OMs with different seeds have the same history as their own OM", {
  B7 <- B
  B7@Seed <- 7
  HA <- Simulate(A, silent = TRUE)
  HB <- Simulate(B7, silent = TRUE)
  for (OMs in list(list(A = A, B = B7), list(A = Populate(A, silent = TRUE), B = Populate(B7, silent = TRUE)))) {
    Hist <- Simulate(CombineOMs(OMs, silent = TRUE), silent = TRUE)
    expect_equal(unname(Hist@Biomass[, 1, ]), unname(HA@Biomass[, 1, ]), tolerance = 1e-3)
    expect_equal(unname(Hist@Biomass[, 2, ]), unname(HB@Biomass[, 1, ]), tolerance = 1e-3)
    expect_equal(unname(Hist@Data[[2]][[2]]@Landings@Value), unname(HB@Data[[2]][[1]]@Landings@Value),
                 tolerance = 1e-2)
  }
})

test_that("OMs with different seeds have the same composition data as their own OM", {
  # seeded counts only match when the dynamics do: one area and no fitted catchability
  Exact <- function(Stock, Seed) {
    Stock@Depletion@Final <- NULL
    Stock@Spatial <- Spatial()
    OM <- .SmallOM(Stock)
    OM@Seed <- Seed
    OM
  }
  A1 <- Exact(SingleStockOM@Stock[[1]], A@Seed)
  B7 <- Exact(ButterfishExStock, 7)
  HB <- Simulate(B7, silent = TRUE)
  for (OMs in list(list(A = A1, B = B7), list(A = Populate(A1, silent = TRUE), B = Populate(B7, silent = TRUE)))) {
    Hist <- Simulate(CombineOMs(OMs, silent = TRUE), silent = TRUE)
    expect_equal(unname(Hist@Biomass[, 2, ]), unname(HB@Biomass[, 1, ]), tolerance = 1e-10)
    for (sim in 1:2) {
      Value <- unname(HB@Data[[sim]][[1]]@LandingsAtAge@Value)
      expect_gt(sum(Value), 0)
      expect_equal(unname(Hist@Data[[sim]][[2]]@LandingsAtAge@Value), Value)
    }
  }
})

test_that("OMs with the same seed have independent draws", {
  Big <- function(OM) {
    nSim(OM) <- 30
    OM@Obs[[1]][[1]]@Landings <- CatchObs(CV = c(0.1, 0.3), Bias = c(0.8, 1.2))
    OM
  }
  Draws <- function(OM, i) {
    Landings <- OM@Obs[[i]][[1]]@Landings
    list(Linf = OM@Stock[[i]]@Length@Pars$Linf, RecDev = log(OM@Stock[[i]]@SRR@RecDevHist),
         CV = Landings@CV, Bias = Landings@Bias, Error = Landings@Error)
  }
  OMs <- list(A = Big(A), B = Big(B))
  First <- NULL
  for (x in list(OMs, lapply(OMs, Populate, silent = TRUE))) {
    OM <- Populate(CombineOMs(x, silent = TRUE), silent = TRUE)
    D1 <- Draws(OM, 1)
    D2 <- Draws(OM, 2)
    for (nm in names(D1)) expect_lt(abs(cor(as.numeric(D1[[nm]]), as.numeric(D2[[nm]]))), 0.6)
    expect_equal(D1, Draws(Populate(OMs$A, silent = TRUE), 1), ignore_attr = TRUE)
    First <- First %||% D2
    expect_equal(D2, First)
  }
})

test_that("missing effort is filled by season", {
  Effort <- array(rep(c(1, 2, 3, 4), 3), c(1, 12),
                  list(Sim = 1, Year = rep(2001:2003, each = 4) + (0:3) / 4))
  HistYears <- rep(2001:2005, each = 4) + (0:3) / 4
  Fill <- .ForwardFillArray(Effort, HistYears, list(nYears = 2, SD = 0), 2, Seasons = 4)
  expect_equal(unname(Fill), matrix(rep(1:4, 5), 2, 20, byrow = TRUE))

  Effort[1, 9:12] <- 5:8
  Fill <- .ForwardFillArray(Effort, HistYears, list(nYears = 2, SD = 0), 1, Seasons = 4)
  expect_equal(unname(Fill[1, 13:16]), 3:6)
  Fill <- .ForwardFillArray(Effort, HistYears, list(nYears = 2, SD = 0, Mean = 9), 1, Seasons = 4)
  expect_equal(unname(Fill[1, 13:20]), rep(9, 8))
})

test_that("seasons with no recruitment have none in the filled years", {
  HistYears <- rep(2001:2006, each = 2) + c(0, 0.5)
  Stock <- new("stock")
  Stock@nSim <- 2
  Stock@Seasons <- 2
  Stock@SRR@SD <- array(0.5, c(1, 1), list(Sim = 1, Year = 2001))
  Stock@SRR@AC <- array(0.3, c(1, 1), list(Sim = 1, Year = 2001))
  Stock@SRR@TruncSD <- 3
  Dev <- array(rep(c(1.1, 0), 4), c(1, 8), list(Sim = 1, Year = HistYears[1:8]))
  Fill <- .SimulateRecDevAR1(Dev, HistYears[9:12], HistYears, Stock)
  expect_true(all(Fill[, c(10, 12)] == 0))
  expect_true(all(is.finite(Fill[, c(9, 11)]) & Fill[, c(9, 11)] > 0))
})

test_that("complexes of the same name keep their own seeds", {
  C1 <- C2 <- ComplexOM
  nSim(C1)  <- nSim(C2)  <- 2
  pYear(C1) <- pYear(C2) <- 2
  C2 <- .Rename(C2, c("X1", "X2"))
  C2@Seed <- 7
  OM <- Populate(CombineOMs(list(M = C1, N = C2), silent = TRUE), silent = TRUE)
  expect_equal(unname(vapply(OM@Misc$Seeds$Complex, \(x) x[["Seed"]], numeric(1))), c(101, 7))
  expect_equal(names(OM@Misc$Seeds$Complex), names(OM@Complexes))
  expect_equal(OM@Obs[[2]][[1]]@Landings@Error, Populate(C2, silent = TRUE)@Obs[[1]][[1]]@Landings@Error)
})
