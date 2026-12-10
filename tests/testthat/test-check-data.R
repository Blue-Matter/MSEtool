# A data object holds one simulation: .CheckData() in Data() and PopulateOM()

.Yrs <- as.character(2001:2005)

.Catch2D <- function() {
  array(1:10, c(5, 2), list(Year = .Yrs, Fleet = c("F1", "F2")))
}

.LH <- function(Pars = list(Linf = 100, K = 0.2, t0 = 0)) {
  LH <- LifeHistoryData()
  LH@Length@Pars <- Pars
  LH@Length@Model <- "vonBert"
  LH
}

test_that("valid one-simulation data pass", {
  Area <- array(1:20, c(5, 2, 2), list(Year = .Yrs, Fleet = c("F1", "F2"), Area = c("1", "2")))
  Comp <- array(1, c(5, 2, 3), list(Year = .Yrs, Fleet = c("F1", "F2"), Class = 1:3))
  CompArea <- array(1, c(5, 2, 3, 2), list(Year = .Yrs, Fleet = c("F1", "F2"), Class = 1:3,
                                           Area = c("1", "2")))
  LH <- .LH(list(Linf = 100, Linf_CV = c(0.1, 0.2), CV_K = c(0.1, 0.1), K = 0.2, t0 = 0))
  LH@Maturity@MeanAtAge <- array(0.5, c(1, 3, 1), list(Sim = 1, Age = 0:2, Year = "2005"))
  expect_no_error(Data(
    Years = 2001:2005,
    Landings = CatchData(Value = .Catch2D(), CV = .Catch2D() * 0 + 0.1),
    Discards = list(StockA = CatchData(Value = Area)),
    Effort = EffortData(Value = .Catch2D()),
    CPUE = IndicesData(Name = "I1", Value = array(1, c(5, 1), list(Year = .Yrs, Index = "I1"))),
    LandingsAtAge = CompData(Value = Comp, Classes = 1:3),
    LandingsAtSize = CompData(Value = CompArea),
    LifeHistory = list(StockA = LH)
  ))
})

test_that("a Sim dimension in a data array is rejected", {
  Value <- array(1, c(3, 5, 2), list(Sim = 1:3, Year = .Yrs, Fleet = c("F1", "F2")))
  expect_error(Data(Landings = CatchData(Value = Value)),
               "Data@Landings@Value` has a Sim dimension", fixed = TRUE)
  Value1 <- array(1, c(1, 5, 2), list(Sim = 1, Year = .Yrs, Fleet = c("F1", "F2")))
  expect_error(Data(Effort = EffortData(Value = Value1)), "Data@Effort@Value", fixed = TRUE)
  Index <- array(1, c(2, 5), list(Sim = 1:2, Year = .Yrs))
  expect_error(Data(Survey = IndicesData(Value = Index)), "Data@Survey@Value", fixed = TRUE)
})

test_that("arrays with more dimensions than the documented shape are rejected", {
  expect_error(Data(Landings = CatchData(Value = array(1, c(5, 2, 2)))),
               "Dimension 3 of `Data@Landings@Value` is not named \"Area\"", fixed = TRUE)
  expect_error(Data(Landings = CatchData(Value = .Catch2D(), CV = array(0.1, c(5, 2, 2, 2)))),
               "`Data@Landings@CV` has 4 dimensions", fixed = TRUE)
  expect_error(Data(CPUE = IndicesData(Value = array(1, c(5, 1, 2)))),
               "`Data@CPUE@Value` has 3 dimensions", fixed = TRUE)
  expect_error(Data(LandingsAtAge = CompData(Value = array(1, c(5, 2, 3, 2, 2)))),
               "`Data@LandingsAtAge@Value` has 5 dimensions", fixed = TRUE)
  expect_error(Data(SurveyAtAge = CompData(Value = array(1, c(5, 1, 3, 2)))),
               "`Data@SurveyAtAge@Value` has 4 dimensions", fixed = TRUE)
})

test_that("the element of a stock-specific slot is named in the message", {
  Value <- array(1, c(2, 5, 2), list(Sim = 1:2, Year = .Yrs, Fleet = c("F1", "F2")))
  expect_error(Data(Landings = list(StockA = CatchData(Value = .Catch2D()),
                                    StockB = CatchData(Value = Value))),
               "Data@Landings[[\"StockB\"]]@Value", fixed = TRUE)
})

test_that("LifeHistory and Exploitation parameters must hold one value", {
  expect_error(Data(LifeHistory = .LH(list(Linf = c(100, 110, 120), K = 0.2))),
               "`Data@LifeHistory@Length@Pars` entry \"Linf\" has more than one value", fixed = TRUE)
  expect_error(Data(LifeHistory = list(StockA = .LH(list(Linf = 1:2, K = 1:2)))),
               "Data@LifeHistory[[\"StockA\"]]@Length@Pars", fixed = TRUE)

  Ex <- ExploitationData()
  Ex@Selectivity@Pars <- list(L50 = c(30, 32), L50_95 = 5)
  expect_error(Data(Exploitation = list(StockA = list(F1 = Ex))),
               "Data@Exploitation[[\"StockA\"]][[\"F1\"]]@Selectivity@Pars", fixed = TRUE)
})

test_that("schedules with several simulations are rejected", {
  LH <- LifeHistoryData()
  LH@Maturity@MeanAtAge <- array(0.5, c(3, 3, 1), list(Sim = 1:3, Age = 0:2, Year = "2005"))
  expect_error(Data(LifeHistory = LH), "Data@LifeHistory@Maturity@MeanAtAge` has a Sim dimension",
               fixed = TRUE)
})

test_that("PopulateOM rejects OM@Data with several simulations", {
  skip_on_cran()
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 2
  Fleet <- FleetNames(OM)
  Years <- as.character(Years(OM, "H"))

  d <- Data(Years = as.numeric(Years))
  d@Landings <- CatchData(Name = Fleet,
                          Value = array(1, c(2, length(Years), 1),
                                        list(Sim = 1:2, Year = Years, Fleet = Fleet)))
  OM@Data <- list(d)
  expect_error(PopulateOM(OM, silent = TRUE), "OM@Data[[1]]@Landings@Value", fixed = TRUE)

  d <- Data(Years = as.numeric(Years))
  d@LifeHistory <- .LH(list(Linf = c(100, 110), K = 0.2, t0 = 0))
  OM@Data <- list(d)
  expect_error(PopulateOM(OM, silent = TRUE), "OM@Data[[1]]@LifeHistory", fixed = TRUE)
})
