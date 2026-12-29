# Subset(Fleets = ) keeps the fleet order of the object, so lists and arrays stay aligned.

test_that("the order of `Fleets` does not change the subset or its projection", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 2
  pYear(om) <- 3
  hist <- suppressMessages(Simulate(om, silent = TRUE))
  Fleets <- FleetNames(hist)
  # fleets with different effort, so misaligned fleets change the results
  hist@Effort[, , 2] <- 5 * hist@Effort[, , 2]

  rev_hist <- Subset(hist, Fleets = rev(Fleets))
  expect_identical(names(rev_hist@OM@Fleet[[1]]), Fleets)
  expect_identical(dimnames(rev_hist@Effort)$Fleet, Fleets)
  expect_identical(rev_hist, Subset(hist, Fleets = Fleets))

  HalfEffort <- function(Data) Advice(Effort = 0.5)
  class(HalfEffort) <- "mp"
  assign("HalfEffort", HalfEffort, envir = globalenv())
  withr::defer(rm("HalfEffort", envir = globalenv()))
  mse     <- Project(hist, MPs = "HalfEffort", silent = TRUE)
  rev_mse <- Project(rev_hist, MPs = "HalfEffort", silent = TRUE)
  expect_equal(rev_mse@Biomass, mse@Biomass)
  expect_equal(Landings(rev_mse, byFleet = TRUE), Landings(mse, byFleet = TRUE))

  expect_identical(names(Subset(mse, Fleets = rev(Fleets))@OM@Fleet[[1]]), Fleets)
})

test_that("numeric `Fleets` are the same as fleet names", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 2
  pYear(om) <- 3
  hist <- suppressMessages(Simulate(om, silent = TRUE))
  mse  <- Project(hist, MPs = "CurrentEffort", silent = TRUE)
  Fleets <- FleetNames(hist)

  for (object in list(om, hist, mse)) {
    for (fl in 1:2) {
      sub <- Subset(object, Fleets = fl)
      expect_identical(sub, Subset(object, Fleets = Fleets[fl]))
      expect_identical(FleetNames(sub), Fleets[fl])
    }
    expect_identical(Subset(object, Fleets = 2:1), Subset(object, Fleets = Fleets))
    expect_error(Subset(object, Fleets = 3), "out of range")
  }
  expect_identical(dimnames(Subset(hist, Fleets = 2)@Effort)$Fleet, Fleets[2])
})

test_that("unknown fleet names are an error", {
  skip_on_cran()
  om <- TwoFleetOM
  om@nSim <- 2
  pYear(om) <- 3
  hist <- suppressMessages(Simulate(om, silent = TRUE))
  mse  <- Project(hist, MPs = "CurrentEffort", silent = TRUE)
  Fleets <- FleetNames(hist)

  for (object in list(om, hist, mse, hist@Effort, hist@Data[[1]], hist@Data[[1]][[1]])) {
    expect_error(Subset(object, Fleets = "zz"), "zz")
    expect_error(Subset(object, Fleets = c(Fleets[1], "zz")), "zz")
    expect_no_error(Subset(object, Fleets = Fleets[1]))
  }
})

test_that("survey names are accepted with fleet names", {
  data <- TwoFleetExData
  Fleets  <- FleetNames(data)
  Surveys <- setdiff(IndexNames(data), Fleets)
  expect_gt(length(Surveys), 0)

  om <- TwoFleetOM
  om@Data <- list(data)
  expect_no_error(Subset(om, Fleets = c(FleetNames(om)[1], Surveys)))
  expect_error(Subset(om, Fleets = Surveys), "not found")
  expect_no_error(Subset(data, Fleets = c(Fleets[1], Surveys)))
})
