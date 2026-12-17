.CatchData <- function(Units) {
  CatchData(Name = "F1", Units = Units,
            Value = array(1, c(1, 1), list(Year = 2000, Fleet = "F1")))
}

.MakeData <- function(Landings = "t", Discards = "t") {
  d <- new("data")
  d@Years  <- 2000
  d@YearLH <- 2000
  if (!is.null(Landings)) d@Landings <- .CatchData(Landings)
  if (!is.null(Discards)) d@Discards <- .CatchData(Discards)
  d
}

test_that("CheckCatch checks every complex of an om", {
  OM <- new("om")
  OM@Data <- list(Cod = .MakeData(), Hake = .MakeData(Discards = "kg"))
  Msgs <- capture_messages(CheckCatch(OM))
  expect_length(Msgs, 1)
  expect_match(Msgs, "Hake.*not in the same units")

  expect_no_message(CheckCatch(OM, incUnits = FALSE))

  OM@Data <- list(Cod = .MakeData(NULL, NULL), Hake = .MakeData())
  Msgs <- capture_messages(CheckCatch(OM))
  expect_length(Msgs, 1)
  expect_match(Msgs, "data for.*Cod")
})

test_that("CheckCatch checks the first simulation of a hist", {
  Hist <- new("hist")
  BySim <- list(Cod = .MakeData(Discards = "kg"))
  Hist@Data <- list(`1` = BySim, `2` = BySim)
  expect_length(capture_messages(CheckCatch(Hist)), 1)

  # a hist subset to later simulations
  Hist@Data[[1]]$Cod@Misc$Sim <- 5
  expect_message(CheckCatch(Hist), "Cod.*not in the same units")
})

test_that("CheckCatch accepts a list of data objects", {
  expect_message(CheckCatch(list(Hake = .MakeData(Discards = "kg"))), "Hake.*not in the same units")
  expect_no_message(CheckCatch(list(Cod = .MakeData())))
})

test_that("CheckCatch reports an object with no data, and rejects other classes", {
  expect_message(CheckCatch(new("om")), "to check")
  expect_message(CheckCatch(new("hist")), "to check")
  expect_error(CheckCatch(NULL), "must be class")
  expect_error(CheckCatch(new("stock")), "must be class")
  expect_error(CheckCatch(list(1)), "must be class")
})

test_that("CheckCatch on a data object is silent after the first advice and first simulation", {
  d <- .MakeData(Discards = "kg")
  expect_message(CheckCatch(d), "not in the same units")
  d@Misc$FirstAdvice <- FALSE
  expect_no_message(CheckCatch(d))
  d@Misc <- list(Sim = 2)
  expect_no_message(CheckCatch(d))
})

test_that("CheckCatch works on a simulated hist and its om", {
  skip_on_cran()
  OM <- MultiStockOM
  nSim(OM) <- 2
  Hist <- Simulate(OM, silent = TRUE)
  expect_no_message(CheckCatch(Hist))
  expect_null(CheckCatch(Hist))
})
