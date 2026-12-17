# Changes to a populated multi-stock OM. `.Eff()` is effort x targeting weight, which sets F.

skip_on_cran()

.EditOM <- function(Targeted = TRUE) {
  OM <- MultiStockOM
  OM@nSim  <- 2
  OM@pYear <- 2
  for (st in 1:2) OM@Stock[[st]]@Depletion <- Depletion()
  OM <- Populate(OM, silent = TRUE)
  if (!Targeted) return(OM)
  Effort <- OM@Fleet[[2]][[1]]@Effort@Effort
  OM@Fleet[[2]][[1]]@Effort@Effort <- sweep(Effort, 2, seq(0.4, 1.6, length.out = ncol(Effort)), '*')
  Effort <- OM@Fleet[[2]][[2]]@Effort@Effort
  OM@Fleet[[2]][[2]]@Effort@Effort <- sweep(Effort, 2, seq(2, 0.7, length.out = ncol(Effort)), '*')
  OM@StockTargeting <- new('stocktargeting')
  Populate(OM, silent = TRUE)
}

.Eff <- function(OM, st, fl = 1) {
  Yrs <- as.character(Years(OM, 'Historical'))
  E <- unname(ExtendSims(OM@Fleet[[st]][[fl]]@Effort@Effort, nSim(OM))[, Yrs])
  if (nStock(OM) == 1) return(E)
  E * unname(ExtendSims(OM@StockTargeting@Targeting, nSim(OM))[, st, fl, Yrs])
}

.Scale <- function(OM, st, fl, x) {
  OM@Fleet[[st]][[fl]]@Effort@Effort <- OM@Fleet[[st]][[fl]]@Effort@Effort * x
  OM
}

.Refit <- function(OM) {
  OM@StockTargeting@Mean <- OM@StockTargeting@Covariance <- NULL
  FitStockTargeting(OM)@StockTargeting
}

.ExpectRefitted <- function(OM) {
  New <- .Refit(OM)
  expect_equal(OM@StockTargeting@Mean, New@Mean)
  expect_equal(OM@StockTargeting@Covariance, New@Covariance)
}

.Pop <- function(OM) Populate(OM, silent = TRUE)

test_that("editing one stock's effort changes only that stock's F and refits the targeting", {
  for (Targeted in c(TRUE, FALSE)) {
    OM  <- .EditOM(Targeted)
    New <- .Pop(.Scale(OM, 2, 1, 2))
    expect_equal(.Eff(New, 1), .Eff(OM, 1))
    expect_equal(.Eff(New, 2), .Eff(OM, 2) * 2)
    for (st in 1:2) expect_equal(.Eff(New, st, 2), .Eff(OM, st, 2))
    .ExpectRefitted(New)
    expect_false(isTRUE(all.equal(New@StockTargeting@Mean, OM@StockTargeting@Mean)))
  }
})

test_that("scaling the effort of every stock keeps the weights", {
  OM  <- .EditOM()
  New <- .Pop(.Scale(.Scale(OM, 1, 1, 3), 2, 1, 3))
  expect_equal(New@StockTargeting@Targeting, OM@StockTargeting@Targeting)
  expect_equal(New@StockTargeting@Mean, OM@StockTargeting@Mean)
  for (st in 1:2) expect_equal(.Eff(New, st), .Eff(OM, st) * 3)
})

test_that("populating again without changes keeps the targeting", {
  OM  <- .EditOM()
  New <- Populate(OM, silent = TRUE, force = TRUE)
  expect_equal(New@StockTargeting, OM@StockTargeting)
  for (st in 1:2) expect_identical(New@Fleet[[st]][[1]]@Effort@Effort, OM@Fleet[[st]][[1]]@Effort@Effort)
})

test_that("effort edits that vary by simulation are applied in each simulation", {
  for (Targeted in c(TRUE, FALSE)) {
    OM <- .EditOM(Targeted)
    for (st in 1:2)
      OM@Fleet[[st]][[1]]@Effort@Effort <- ExtendSims(OM@Fleet[[st]][[1]]@Effort@Effort, 2)
    New <- .Pop(.Scale(OM, 2, 1, c(1, 3)))
    expect_equal(.Eff(New, 1), .Eff(OM, 1))
    expect_equal(.Eff(New, 2), .Eff(OM, 2) * c(1, 3))
  }
})

test_that("effort added in a year with no effort is used", {
  OM <- .EditOM()
  expect_true(all(.Eff(OM, 1)[, 1] == 0))

  Both <- OM
  for (st in 1:2) Both@Fleet[[st]][[1]]@Effort@Effort[, 1] <- 0.5
  Both <- .Pop(Both)
  for (st in 1:2) expect_equal(.Eff(Both, st)[, 1], c(0.5, 0.5))

  One <- OM
  One@Fleet[[2]][[1]]@Effort@Effort[, 1] <- 0.5
  One <- .Pop(One)
  expect_equal(.Eff(One, 1)[, 1], c(0, 0))
  expect_equal(.Eff(One, 2)[, 1], c(0.5, 0.5))
})

test_that("a stock that was not targeted stays so unless its own effort is changed", {
  OM <- .EditOM(FALSE)
  OM@Fleet[[2]][[1]]@Effort@Effort[, 10] <- 0
  OM <- .Pop(OM)
  expect_true(all(.Eff(OM, 2)[, 10] == 0))

  expect_true(all(.Eff(.Pop(.Scale(OM, 1, 1, 2)), 2)[, 10] == 0))
  expect_true(all(.Eff(.Pop(.Scale(.Scale(OM, 1, 1, 2), 2, 1, 2)), 2)[, 10] == 0))

  New <- OM
  New@Fleet[[2]][[1]]@Effort@Effort[, 10] <- 0.3
  New <- .Pop(New)
  expect_equal(.Eff(New, 2)[, 10], c(0.3, 0.3))
  expect_equal(.Eff(New, 1), .Eff(OM, 1))
})

test_that("editing the weights refits the mean and covariance", {
  OM <- .EditOM()
  Edited <- OM
  Edited@StockTargeting@Targeting[, 2, 1, ] <- Edited@StockTargeting@Targeting[, 2, 1, ] * 3
  New <- .Pop(Edited)
  expect_equal(New@StockTargeting@Targeting, Edited@StockTargeting@Targeting)
  .ExpectRefitted(New)
  expect_equal(FitStockTargeting(Edited)@StockTargeting@Mean, New@StockTargeting@Mean)
})

test_that("a mean or covariance set by the user is kept after effort is edited", {
  OM <- .EditOM()
  OM@StockTargeting@Mean <- ExtendSims(OM@StockTargeting@Mean, 2)
  OM@StockTargeting@Mean[, , 1] <- rep(c(0.6, 1.5), each = 2)
  New <- .Pop(.Scale(.Scale(.Pop(OM), 2, 1, 2), 2, 2, 2))
  expect_equal(unname(New@StockTargeting@Mean[1, , 1]), c(0.6, 1.5))
  Refit <- .Refit(New)
  expect_equal(New@StockTargeting@Mean[, , 2], Refit@Mean[, , 2])
  expect_equal(New@StockTargeting@Covariance, Refit@Covariance)
})

test_that("fleets and stocks are matched by name when they are added, removed, renamed or reordered", {
  OM <- .EditOM()
  Fl <- FleetNames(OM)

  Add <- AddFleet(OM, 'New', OM@Fleet[[1]][[1]], Obs = OM@Obs[[1]][[1]], Imp = OM@Imp[[1]][[1]])
  for (st in 1:2) {
    Add@Fleet[[st]]$New <- OM@Fleet[[st]][[1]]
    Add@Fleet[[st]]$New@Name <- 'New'
  }
  Add <- .Pop(Add)
  expect_equal(dimnames(Add@StockTargeting@Targeting)$Fleet, c(Fl, 'New'))
  for (st in 1:2) {
    for (fl in 1:2) expect_equal(.Eff(Add, st, fl), .Eff(OM, st, fl))
    expect_equal(.Eff(Add, st, 3), unname(ExtendSims(OM@Fleet[[st]][[1]]@Effort@Effort, 2)))
  }
  .ExpectRefitted(Add)

  Keep <- function(x, i) {
    for (st in 1:2) {
      x@Fleet[[st]] <- x@Fleet[[st]][i]
      x@Obs[[st]]   <- x@Obs[[st]][i]
      x@Imp[[st]]   <- x@Imp[[st]][i]
    }
    .Pop(x)
  }
  Drop <- Keep(OM, 2)
  expect_equal(dimnames(Drop@StockTargeting@Targeting)$Fleet, Fl[2])
  Swap <- Keep(OM, 2:1)
  Ren  <- .Pop(Rename(OM, Stocks = c(S1 = StockNames(OM)[1]), Fleets = c(F2 = Fl[2])))
  for (st in 1:2) {
    expect_equal(.Eff(Drop, st, 1), .Eff(OM, st, 2))
    expect_equal(.Eff(Swap, st, 1), .Eff(OM, st, 2))
    expect_equal(.Eff(Swap, st, 2), .Eff(OM, st, 1))
    expect_equal(.Eff(Ren, st, 2), .Eff(OM, st, 2))
  }
  expect_equal(unname(Drop@StockTargeting@Mean[, , 1]), unname(OM@StockTargeting@Mean[, , 2]))
})

test_that("a subset of simulations or stocks keeps each stock's F", {
  OM <- .EditOM()
  for (st in 1:2)
    OM@Fleet[[st]][[1]]@Effort@Effort <- ExtendSims(OM@Fleet[[st]][[1]]@Effort@Effort, 2)
  OM  <- .Pop(.Scale(OM, 2, 1, c(1, 3)))

  Sim2 <- Subset(OM, Sims = 2)
  for (st in 1:2) expect_equal(.Eff(.Pop(Sim2), st), .Eff(OM, st)[2, ])
  New <- .Pop(.Scale(Sim2, 2, 1, 2))
  expect_equal(.Eff(New, 1), .Eff(OM, 1)[2, ])
  expect_equal(.Eff(New, 2), .Eff(OM, 2)[2, ] * 2)
  .ExpectRefitted(New)

  One <- .Pop(Subset(OM, Stocks = 2))
  for (fl in 1:2) expect_equal(.Eff(One, 1, fl), .Eff(OM, 2, fl))
})

test_that("CombineOMs() keeps the F of stocks with targeting weights", {
  A <- .EditOM()
  B <- .Pop(Rename(.Scale(A, 2, 1, 2) |> .Pop(), Stocks = stats::setNames(StockNames(A), c('S3', 'S4'))))
  AB <- CombineOMs(list(A, B), silent = TRUE)
  for (st in 1:2) for (fl in 1:2) {
    expect_equal(.Eff(AB, st, fl), .Eff(A, st, fl))
    expect_equal(.Eff(AB, st + 2, fl), .Eff(B, st, fl))
  }
})

test_that("differences are found when effort is in very small units", {
  OM <- .EditOM(FALSE)
  for (st in 1:2) {
    OM@Fleet[[st]][[1]]@Effort@Effort <- OM@Fleet[[st]][[1]]@Effort@Effort * 1e-8
    OM@Fleet[[st]][[1]]@Catchability@Efficiency <- OM@Fleet[[st]][[1]]@Catchability@Efficiency * 1e8
  }
  OM  <- .Pop(OM)
  New <- .Pop(.Scale(OM, 2, 1, 2))
  expect_equal(.Eff(New, 1) * 1e8, .Eff(OM, 1) * 1e8)
  expect_equal(.Eff(New, 2) * 1e8, .Eff(OM, 2) * 2e8)
})

test_that("OMs without a record of the standardized effort are handled", {
  OM <- .EditOM()
  OM@StockTargeting@Misc <- list()
  New <- .Pop(.Scale(OM, 2, 1, 2))
  expect_equal(.Eff(New, 1), .Eff(OM, 1))
  expect_equal(.Eff(New, 2), .Eff(OM, 2) * 2)
  .ExpectRefitted(New)
  Scaled <- .Pop(.Scale(.Scale(OM, 1, 1, 2), 2, 1, 2))
  .ExpectRefitted(.Pop(.Scale(Scaled, 2, 1, 2)))

  OM@StockTargeting@Mean <- ExtendSims(OM@StockTargeting@Mean, 2)
  OM@StockTargeting@Mean[, , 1] <- 0.6
  expect_true(all(.Pop(.Scale(OM, 2, 1, 2))@StockTargeting@Mean[, , 1] == 0.6))
})

test_that("the fitted targeting of combined fleets is refitted, and set values are averaged", {
  OM  <- .EditOM()
  Cmb <- CombineFleets(OM, silent = TRUE)
  .ExpectRefitted(Cmb)
  New <- .Pop(.Scale(Cmb, 2, 1, 2))
  expect_equal(.Eff(New, 1), .Eff(Cmb, 1))
  .ExpectRefitted(New)

  OM@StockTargeting@Mean <- ExtendSims(OM@StockTargeting@Mean, 2)
  OM@StockTargeting@Mean[, , 1] <- 0.6
  OM@StockTargeting@Mean[, , 2] <- 0.6
  Cmb <- CombineFleets(OM, silent = TRUE)
  expect_equal(as.vector(Cmb@StockTargeting@Mean), rep(0.6, length(Cmb@StockTargeting@Mean)))
})

test_that("an edited OM simulates the same F as an OM built with the same effort", {
  OM  <- .EditOM()
  New <- .Scale(OM, 2, 1, 2)
  Raw <- .EditOM(FALSE)
  for (st in 1:2) for (fl in 1:2) {
    E <- .Eff(OM, st, fl) * (if (st == 2 && fl == 1) 2 else 1)
    Raw@Fleet[[st]][[fl]]@Effort@Effort <- array(E, dim(E), list(Sim = 1:2, Year = Years(OM, 'Historical')))
  }
  Raw@StockTargeting <- new('stocktargeting')
  F1 <- FDead(Simulate(New, silent = TRUE), byFleet = FALSE, byAge = FALSE)
  H2 <- Simulate(Raw, silent = TRUE)
  F2 <- FDead(H2, byFleet = FALSE, byAge = FALSE)
  expect_equal(F1$Value, F2$Value, tolerance = 1e-8)
  expect_s4_class(Project(H2, MPs = 'CurrentEffort', silent = TRUE), 'mse')
})
