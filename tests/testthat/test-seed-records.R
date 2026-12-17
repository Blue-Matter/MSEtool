skip_on_cran()

.Small <- function(OM, n = 4) {
  nSim(OM)  <- n
  pYear(OM) <- 2
  OM
}

.Quiet <- function(x) suppressWarnings(suppressMessages(x))

# every array of two objects is equal
.ExpectSameArrays <- function(a, b, label) {
  Arrays <- function(x, path = "", out = list()) {
    if (isS4(x)) {
      for (s in setdiff(methods::slotNames(x), "Misc")) out <- Arrays(methods::slot(x, s), paste0(path, "@", s), out)
    } else if (is.list(x) && !is.data.frame(x)) {
      for (i in seq_along(x)) out <- Arrays(x[[i]], paste0(path, "$", i), out)
    } else if (is.array(x) && is.numeric(x)) {
      out[[path]] <- x
    }
    out
  }
  A <- Arrays(a)
  B <- Arrays(b)
  expect_gt(length(A), 20)
  expect_equal(names(A), names(B), info = label)
  for (nm in names(A)) expect_equal(unname(A[[nm]]), unname(B[[nm]]), info = paste(label, nm))
}

.SecondSeed <- function(OM) .Quiet(Populate(.UniqueSeeds(list(OM, OM))[[2]], silent = TRUE))

.RangeOM <- function() {
  OM <- .Small(SingleStockOM)
  Fleet <- OM@Fleet[[1]][[1]]
  Fleet@Catchability@qInc <- c(1, 5)
  Fleet@Catchability@qCV  <- 0.1
  OM@Fleet[[1]][[1]] <- Fleet
  OM@Imp <- Imp(TAC = ImpSlot(Mean = c(0.8, 1.2), SD = c(0.1, 0.2)))
  OM@Obs[[1]][[1]]@Landings <- CatchObs(CV = c(0.1, 0.3), Bias = c(0.8, 1.2))
  OM@Obs[[1]][[1]]@LandingsAtAge <- CompObs(SampleSize = c(50, 100), ESS = c(20, 40))
  OM@Stock[[1]]@Depletion@Final <- c(0.2, 0.5)
  OM
}

test_that("a populated OM is drawn again as if it was not populated", {
  OMs <- list(Single = .Small(SingleStockOM), TwoFleet = .Small(TwoFleetOM), Complex = .Small(ComplexOM),
              Herm = .Small(HermOM), Seasonal = .Small(SeasonalSpatialOM), Ranges = .RangeOM())
  OMs$AlphaBeta <- OMs$Single
  OMs$AlphaBeta@Stock[[1]]@SRR <- SRR(Pars = list(alpha = c(1500, 2500), beta = c(5000, 9000)),
                                      Model = "BevertonHolt", SD = c(0.3, 0.6), AC = c(0, 0.4))
  for (nm in names(OMs))
    .ExpectSameArrays(.SecondSeed(OMs[[nm]]), .SecondSeed(.Quiet(Populate(OMs[[nm]], silent = TRUE))), nm)
})

test_that("fewer simulations can be drawn again, and edited values are kept", {
  Pop <- Populate(.Small(SingleStockOM, 6), silent = TRUE)
  nSim(Pop) <- 4
  .ExpectSameArrays(.SecondSeed(.Small(SingleStockOM)), .SecondSeed(Populate(Pop, silent = TRUE)), "nSim")

  Pop <- Populate(.Small(SingleStockOM), silent = TRUE)
  Pop@Stock[[1]]@Length@Pars$Linf[] <- 100
  expect_true(all(.SecondSeed(Pop)@Stock[[1]]@Length@Pars$Linf == 100))
})

test_that("values are not drawn again when Seed is changed after population", {
  Pop <- Populate(.Small(MultiStockOM), silent = TRUE)
  New <- Pop
  New@Seed <- 9
  expect_warning(New <- Populate(New, silent = TRUE), "are not redrawn")
  .ExpectSameArrays(Pop@Stock, New@Stock, "Seed")
})

test_that("the length key follows Pars after repeated population", {
  OldestLength <- function(OM) {
    OM@Stock[[1]]@Length@Pars$Linf[] <- 100
    L <- Populate(OM, silent = TRUE)@Stock[[1]]@Length
    n <- dim(L@ALK)[2]
    sum(L@ALK[1, n, , 1] * as.numeric(L@Classes))
  }
  Pop    <- Populate(.Small(SingleStockOM, 6), silent = TRUE)
  Again  <- Populate(Pop, silent = TRUE, force = TRUE)
  Fewer  <- Pop
  nSim(Fewer) <- 4
  Fewer  <- Populate(Fewer, silent = TRUE)
  expect_equal(OldestLength(Again), OldestLength(Pop))
  expect_equal(OldestLength(Fewer), OldestLength(Pop))
})

test_that("Reorder gives the same stocks and data", {
  Check <- function(OM, Order, tolerance = 1e-2) {
    Names <- StockNames(OM)
    H1 <- .Quiet(Simulate(OM, silent = TRUE))
    for (x in list(OM, .Quiet(Populate(OM, silent = TRUE)))) {
      H2 <- .Quiet(Simulate(Reorder(x, Stocks = Order), silent = TRUE))
      expect_equal(StockNames(H2), Order)
      for (nm in Names)
        expect_equal(H2@Biomass[, nm, ], H1@Biomass[, nm, ], tolerance = tolerance)
      for (cx in names(H1@Data[[2]]))
        expect_equal(H2@Data[[2]][[cx]]@Landings@Value, H1@Data[[2]][[cx]]@Landings@Value, tolerance = tolerance)
    }
  }
  Check(.Small(MultiStockOM, 2), rev(StockNames(MultiStockOM)))
  Check(.Small(ComplexOM, 2), rev(StockNames(ComplexOM)))

  # stocks given by index
  Herm <- .Small(HermOM, 2)
  Names <- StockNames(Herm)
  Herm@Herm <- lapply(.NameHermStocks(Herm@Herm, Names), \(h) {
    h@From <- match(h@From, Names)
    h@To   <- match(h@To, Names)
    h
  })
  Check(Herm, rev(Names))
})

test_that("Reorder gives the same fleets", {
  OM <- .Small(TwoFleetOM, 2)
  Fleets <- FleetNames(OM)
  H1 <- Simulate(OM, silent = TRUE)
  H2 <- Simulate(Reorder(OM, Fleets = rev(Fleets)), silent = TRUE)
  expect_equal(H2@Landings[, , , Fleets], H1@Landings[, , , Fleets])
  expect_equal(H2@Data[[1]][[1]]@Landings@Value[, Fleets], H1@Data[[1]][[1]]@Landings@Value[, Fleets])
})

test_that("a new stock takes an index that is not used", {
  Records <- .SeedRecords(list(B = c(Seed = 101, Index = 1)), c("A", "B", "C"), 101)
  expect_equal(vapply(Records, \(x) x[["Index"]], numeric(1)), c(A = 2, B = 1, C = 3))
})

test_that("observations by area are drawn again", {
  OM <- .Small(SeasonalSpatialOM)
  OM@Obs[[1]][[1]]@Landings <- CatchObs(CV = c(0.1, 0.3), Bias = c(0.8, 1.2), ByArea = TRUE)
  Landings <- \(x) x@Obs[[1]][[1]]@Landings
  Pop <- .Quiet(Populate(OM, silent = TRUE))
  A <- Landings(.SecondSeed(OM))
  B <- Landings(.SecondSeed(Pop))
  for (sl in c("CV", "Bias", "Error")) {
    expect_equal(slot(A, sl), slot(B, sl))
    expect_false(isTRUE(all.equal(slot(B, sl), slot(Landings(Pop), sl))))
  }
})

test_that("a hist object can be subset when allocations are derived", {
  Hist <- .Quiet(Simulate(.Small(SeasonalSpatialOM, 3), silent = TRUE))
  expect_equal(nSim(Subset(Hist, Sims = 1:2)), 2)
})
