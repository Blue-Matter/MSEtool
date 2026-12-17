skip_on_cran()

TwoStockEffortOM <- function() {
  OM <- ComplexOM
  OM@nSim <- 2
  Yrs <- Years(OM, 'H')
  nY  <- length(Yrs)
  MkE <- \(x) matrix(x, OM@nSim, nY, byrow = TRUE, dimnames = list(Sim = 1:OM@nSim, Year = Yrs))
  E   <- list(MkE(seq(0.2, 1, length.out = nY)), MkE(seq(1, 0.3, length.out = nY)))
  q   <- c(0.3, 0.5)
  for (st in 1:2) {
    OM@Stock[[st]]@Spatial   <- Spatial()
    OM@Stock[[st]]@Depletion <- Depletion()
    fl <- OM@Fleet[[st]][[1]]
    fl@Effort@Effort       <- E[[st]]
    fl@Effort@Distribution <- NULL
    fl@Catchability        <- Catchability(Efficiency = q[st])
    OM@Fleet[[st]] <- list(fl)
  }
  list(OM = OM, E = E, q = q)
}

ApicalF <- function(x, ...) {
  d <- FDead(x, byFleet = FALSE, byAge = FALSE, ...)
  d[order(d$Stock, d$Sim, d$Year), ]
}

test_that("StandardizeEffort targeting reproduces per-stock F in a single-complex OM", {
  Case <- TwoStockEffortOM()
  Hist <- suppressMessages(suppressWarnings(Simulate(Case$OM, silent = TRUE)))
  expect_length(Hist@OM@Complexes, 1)

  F <- ApicalF(Hist)
  for (st in 1:2) {
    Fst <- F$Value[F$Stock == StockNames(Hist)[st] & F$Sim == 1]
    expect_equal(Fst, Case$q[st] * as.numeric(Case$E[[st]][1, ]), tolerance = 1e-6)
  }
})

test_that("single-complex projections hold the last historical targeting weights", {
  Case <- TwoStockEffortOM()
  Hist <- suppressMessages(suppressWarnings(Simulate(Case$OM, silent = TRUE)))
  MSE  <- suppressMessages(suppressWarnings(Project(Hist, MPs = c('CurrentEffort', 'CurrentCatch'),
                                                    silent = TRUE)))
  LastHist <- max(Years(Hist@OM, 'H'))
  FirstProj <- min(Years(Hist@OM, 'P'))
  F <- ApicalF(MSE)
  Ratio <- \(d) d$Value[d$Stock == StockNames(Hist)[1]] / d$Value[d$Stock == StockNames(Hist)[2]]

  HistRatio <- Ratio(F[F$Year == LastHist & F$Sim == 1, ])
  for (mp in c('CurrentEffort', 'CurrentCatch')) {
    ProjRatio <- Ratio(F[F$Year == FirstProj & F$Sim == 1 & F$MP == mp, ])
    expect_equal(ProjRatio, HistRatio, tolerance = 1e-6)
  }
})

test_that("complex targeting weights keep the within-complex stock split", {
  Complexes <- list(A = 1:2, B = 3L)
  DeltaStock <- matrix(c(2, 0.5, 1.5,
                         1, 0,   0.8), nrow = 2, byrow = TRUE,
                       dimnames = list(c('f1', 'f2'), c('s1', 's2', 's3')))
  Within <- .WithinComplexShare(DeltaStock, Complexes)
  expect_equal(unname(Within[1, ]), c(2, 0.5, 1))
  expect_equal(unname(Within[2, ]), c(1, 0, 1))

  DeltaComplex <- matrix(c(1, 1.5, 1, 0.8), nrow = 2, byrow = TRUE)
  Expanded <- .ExpandComplexDelta(DeltaComplex, Complexes, colnames(DeltaStock), Within)
  expect_equal(unname(Expanded), unname(DeltaStock))
})

test_that("one effort specification gives the same effort for every stock", {
  for (OM in list(ComplexOM, HermOM, MultiStockOM)) {
    OM@nSim <- 3
    OM <- suppressMessages(suppressWarnings(PopulateOM(OM, silent = TRUE)))
    for (fl in seq_len(nFleet(OM)))
      expect_identical(OM@Fleet[[2]][[fl]]@Effort@Effort, OM@Fleet[[1]][[fl]]@Effort@Effort)
    expect_true(all(OM@StockTargeting@Targeting == 1))
  }
})

test_that("GenerateStockTargeting projection broadcasts single-sim historical targeting", {
  OM <- suppressMessages(StandardizeEffort(MultiStockOM))
  Hist <- OM@StockTargeting@Targeting
  OM <- GenerateStockTargeting(OM, Period = "Projection")
  Targ <- OM@StockTargeting@Targeting
  expect_equal(dim(Targ)[1], nSim(OM))
  expect_equal(dimnames(Targ)$Year, as.character(c(Years(OM, 'H'), Years(OM, 'P'))))
  HistYrs <- dimnames(Hist)$Year
  for (s in seq_len(nSim(OM)))
    expect_equal(unname(Targ[s, , , HistYrs]), unname(Hist[min(s, dim(Hist)[1]), , , ]))
})

# the stocks' effort differs for fleet 1 and is the same for fleet 2
.MixedTargetingOM <- function() {
  OM <- MultiStockOM
  OM@nSim  <- 2
  OM@pYear <- 2
  for (st in 1:2) OM@Stock[[st]]@Depletion <- Depletion()
  OM <- Populate(OM, silent = TRUE)
  OM@StockTargeting <- new('stocktargeting')
  Effort <- OM@Fleet[[2]][[1]]@Effort@Effort
  OM@Fleet[[2]][[1]]@Effort@Effort <- sweep(Effort, 2, seq(0.4, 1.6, length.out = ncol(Effort)), '*')
  OM
}

test_that("targeting weights are kept when only some fleets differ in effort among stocks", {
  Raw <- .MixedTargetingOM()
  OM  <- Populate(Raw, silent = TRUE)
  Targ <- ExtendSims(OM@StockTargeting@Targeting, 2)
  expect_false(anyNA(OM@StockTargeting@Mean))
  expect_false(anyNA(OM@StockTargeting@Covariance))
  expect_gt(max(abs(Targ[, , 1, -1] - 1)), 0.2)
  expect_true(all(Targ[, , 2, ] == 1))

  Again <- Populate(OM, silent = TRUE, force = TRUE)
  expect_equal(ExtendSims(Again@StockTargeting@Targeting, 2), Targ)
  expect_equal(Again@StockTargeting@Mean, OM@StockTargeting@Mean)

  # OMs populated without fitted values for the first fleet
  OM@StockTargeting@Mean[, , 1] <- NA
  OM@StockTargeting@Covariance[, , , 1] <- NA
  Again2 <- Populate(OM, silent = TRUE, force = TRUE)
  expect_equal(ExtendSims(Again2@StockTargeting@Targeting, 2), Targ)
  expect_equal(Again2@StockTargeting@Mean, Again@StockTargeting@Mean)
})

test_that("Simulate() gives the same F for a populated and an unpopulated OM with mixed targeting", {
  Raw  <- .MixedTargetingOM()
  Hist <- Simulate(Populate(Raw, silent = TRUE), silent = TRUE)
  F    <- ApicalF(Simulate(Raw, silent = TRUE))
  expect_equal(ApicalF(Hist)$Value, F$Value, tolerance = 1e-8)
  expect_s4_class(suppressWarnings(Project(Hist, MPs = c('CurrentEffort', 'CurrentCatch'), silent = TRUE)), 'mse')
})

test_that("FitStockTargeting() fits each fleet without values and keeps the others", {
  OM  <- Populate(.MixedTargetingOM(), silent = TRUE)
  All <- OM
  All@StockTargeting@Mean[]       <- NA
  All@StockTargeting@Covariance[] <- NA
  All <- FitStockTargeting(All)
  expect_equal(All@StockTargeting@Mean, OM@StockTargeting@Mean)
  expect_equal(All@StockTargeting@Covariance, OM@StockTargeting@Covariance)

  User <- OM
  User@StockTargeting@Mean[, , 1] <- NA
  User@StockTargeting@Mean[, , 2] <- 0.7
  User <- FitStockTargeting(User)
  expect_equal(User@StockTargeting@Mean[, , 1], OM@StockTargeting@Mean[, , 1])
  expect_true(all(User@StockTargeting@Mean[, , 2] == 0.7))
})

test_that("FitStockTargeting() has a mean of 1 for a fleet with no targeted stocks", {
  OM <- Populate(.MixedTargetingOM(), silent = TRUE)
  OM@StockTargeting@Targeting[, , 2, ] <- 0
  OM@StockTargeting@Mean[, , 2] <- NA
  expect_true(all(FitStockTargeting(OM)@StockTargeting@Mean[, , 2] == 1))
})
