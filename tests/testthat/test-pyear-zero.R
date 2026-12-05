# An OM with no projection years simulates its history; projecting it aborts clearly

test_that("multi-stock OMs with pYear = 0 simulate the same history as with projection years", {
  skip_on_cran()
  for (Name in c('MultiStockOM', 'ComplexOM', 'HermOM')) {
    om <- get(Name)
    nSim(om)  <- 2
    pYear(om) <- 0
    H0 <- Simulate(om, silent = TRUE)
    pYear(om) <- 3
    H3 <- Simulate(om, silent = TRUE)
    Yr <- dimnames(H0@SBiomass)$Year
    expect_equal(H0@SBiomass, H3@SBiomass[, , Yr, drop = FALSE], label = Name)
    expect_equal(H0@Landings, H3@Landings[, , Yr, , drop = FALSE], label = Name)
  }
})

test_that("projecting a hist with no projection years aborts with a clear message", {
  om <- SingleStockOM
  nSim(om)  <- 2
  pYear(om) <- 0
  Hist <- Simulate(om, silent = TRUE)
  expect_error(Project(Hist, MPs = 'CurrentEffort', silent = TRUE), "no projection years")
})
