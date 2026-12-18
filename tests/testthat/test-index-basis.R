# Fish represented by an index: retained catch of a fleet (CPUE), selected catch of a fleet (survey), or the stock

.BasisOM <- function(Type = "CPUE", Units = "Biomass", Selectivity = NULL, nSim = 2) {
  OM <- SingleStockOM
  OM@nSim <- nSim
  OM@pYear <- 5
  Fleet <- OM@Fleet
  if (is.list(Fleet)) Fleet <- Fleet[[1]]
  if (is.list(Fleet)) Fleet <- Fleet[[1]]
  Fleet@Retention <- Retention(Pars = list(RL50 = 60, RL50_95 = 10))
  OM@Fleet <- Fleet
  OM <- Populate(OM, silent = TRUE)
  Years <- Years(OM, "Historical")
  set.seed(1)
  AddIndex(OM, stats::setNames(exp(stats::rnorm(length(Years), 0, 0.2)), Years),
           Name = FleetNames(OM)[1], Units = Units, Type = Type, Selectivity = Selectivity)
}

.BasisObs <- function(Hist, Type = "CPUE") slot(Hist@OM@Obs[[1]][[1]], Type)

.BasisNominal <- function(Hist, Units = "Biomass", Type = "CPUE")
  .CalcNomIndex(Hist@Number[1], Hist, 1, FleetNames(Hist)[1], .BasisObs(Hist, Type), Years(Hist, "H"),
                Units = Units, type = Type)

# [Sim, Year] index calculated from the schedules of the fleet
.BasisExpected <- function(Hist, Schedules, Weight = NULL) {
  HistYears <- Years(Hist, "H")
  Fleet <- Hist@OM@Fleet[[1]][[1]]
  N <- SumOverArea(Hist@Number[[1]]) |> .ArraySubsetYear(HistYears)
  for (sl in Schedules)
    N <- ArrayMultiply(N, slot(Fleet, sl)@MeanAtAge |> .ArraySubsetYear(HistYears) |> DropDimension("Area", warn = FALSE))
  if (!is.null(Weight)) N <- ArrayMultiply(N, .ArraySubsetYear(Weight, HistYears))
  apply(N, c("Sim", "Year"), sum)
}

test_that("the CPUE of a fleet is calculated from retained fish by default", {
  skip_on_cran()
  Hist  <- Simulate(.BasisOM(), silent = TRUE)
  Fleet <- Hist@OM@Fleet[[1]][[1]]
  expect_lt(min(Fleet@Retention@MeanAtAge), 0.9)
  expect_gt(max(abs(Fleet@WeightFleetRetained - Fleet@WeightFleetSelected)), 0)

  expect_equal(unname(.BasisNominal(Hist)),
               unname(.BasisExpected(Hist, c("Selectivity", "Retention"), Fleet@WeightFleetRetained)),
               tolerance = 1e-8)
  expect_equal(unname(.BasisNominal(Hist, "Number")),
               unname(.BasisExpected(Hist, c("Selectivity", "Retention"))), tolerance = 1e-8)

})

test_that("a survey with the selectivity of a fleet is calculated from the selected fish", {
  skip_on_cran()
  Hist <- Simulate(.BasisOM("Survey"), silent = TRUE)
  Fleet <- Hist@OM@Fleet[[1]][[1]]
  expect_equal(unname(.BasisNominal(Hist, Type = "Survey")),
               unname(.BasisExpected(Hist, "Selectivity", Fleet@WeightFleetSelected)), tolerance = 1e-8)
  expect_equal(unname(.BasisNominal(Hist, "Number", Type = "Survey")),
               unname(.BasisExpected(Hist, "Selectivity")), tolerance = 1e-8)

  Hist <- Simulate(.BasisOM("Survey", Selectivity = c("5" = 1)), silent = TRUE)
  HistYears <- Years(Hist, "H")
  N <- SumOverArea(Hist@Number[[1]])[, "5", as.character(HistYears)]
  W <- .ArraySubsetYear(Hist@OM@Stock[[1]]@Weight@MeanAtAge, HistYears)[, "5", ]
  expect_equal(unname(.BasisNominal(Hist, Type = "Survey")), unname(N * W), tolerance = 1e-8)
})

test_that("selectivity set on a CPUE is used as supplied, with the weight of the retained fish", {
  skip_on_cran()
  Hist <- Simulate(.BasisOM(Selectivity = c("5" = 1)), silent = TRUE)
  HistYears <- Years(Hist, "H")
  N <- SumOverArea(Hist@Number[[1]])[, "5", as.character(HistYears)]
  W <- .ArraySubsetYear(Hist@OM@Fleet[[1]][[1]]@WeightFleetRetained, HistYears)[, "5", ]
  expect_equal(unname(.BasisNominal(Hist)), unname(N * W), tolerance = 1e-8)

  Hist <- Simulate(.BasisOM(Selectivity = "Biomass"), silent = TRUE)
  expect_equal(unname(.BasisNominal(Hist)),
               unname(.BasisExpected(Hist, character(), Hist@OM@Stock[[1]]@Weight@MeanAtAge)),
               tolerance = 1e-8)
})

test_that("the CPUE of a fleet that retains nothing is calculated from selected fish", {
  OM <- .BasisOM()
  OM@Fleet[[1]][[1]]@Retention@MeanAtAge[] <- 0
  fl <- FleetNames(OM)[1]
  expect_equal(.IndexBasis(IndicesObs(), "CPUE", fl, OM, 1), "Selected")
  expect_equal(.IndexBasis(IndicesObs(), "Survey", fl, OM, 1), "Selected")
  expect_equal(.IndexBasis(IndicesObs(Selectivity = "Biomass"), "CPUE", fl, OM, 1), "Stock")
  expect_equal(.IndexBasis(IndicesObs(), "CPUE", "Other", OM, 1), "Stock")
})

test_that("the CPUE of a fleet uses the selected fish in the sim-years it retains no fish", {
  skip_on_cran()
  Hist  <- Simulate(.BasisOM(), silent = TRUE)
  Years <- Years(Hist, "H")
  Fleet <- Hist@OM@Fleet[[1]][[1]]
  Expected <- .BasisExpected(Hist, c("Selectivity", "Retention"), Fleet@WeightFleetRetained)
  Selected <- .BasisExpected(Hist, "Selectivity", Fleet@WeightFleetSelected)
  y <- as.character(Years[c(10, 12)])
  Expected[2, y] <- Selected[2, y]

  Retention <- Fleet@Retention@MeanAtAge |> .ArraySubsetYear(Years) |> ExtendSims(2)
  Retention[2, , y, ] <- 0
  Hist@OM@Fleet[[1]][[1]]@Retention@MeanAtAge <- Retention
  expect_equal(unname(.BasisNominal(Hist)), unname(Expected), tolerance = 1e-8)
  expect_identical(.IndexRetainedFleet(Fleet), Fleet)
})

test_that("projected CPUE follows retention changed by an MP; a fleet survey does not", {
  skip_on_cran()
  SizeLimit <- function(Data) {
    Advice <- Advice()
    Advice@Effort <- 1
    Advice@Retention <- Retention(Pars = list(RL50 = 85, RL50_95 = 10))
    Advice
  }
  class(SizeLimit) <- "mp"
  assign("SizeLimit", SizeLimit, envir = globalenv())
  withr::defer(rm("SizeLimit", envir = globalenv()))

  Run <- \(Type) Project(Simulate(.BasisOM(Type), silent = TRUE), MPs = c("CurrentEffort", "SizeLimit"),
                          parallel = FALSE, silent = TRUE)
  fl <- FleetNames(SingleStockOM)[1]
  # first year of the size limit, before the stock responds
  First <- \(MSE, MP, Type = "CPUE")
    sapply(MSE@PPD[[MP]], \(D) slot(D[[1]], Type)@Value[as.character(min(Years(MSE, "P"))), 1])

  Retained <- Run("CPUE")
  Selected <- Run("Survey")
  expect_true(all(First(Retained, "SizeLimit") < 0.8 * First(Retained, "CurrentEffort")))
  expect_equal(First(Selected, "SizeLimit", "Survey"), First(Selected, "CurrentEffort", "Survey"), tolerance = 1e-6)
  expect_null(Retained@Misc$FleetWeight$CurrentEffort)
  expect_false(is.null(Retained@Misc$FleetWeight$SizeLimit))

  # simulated index / error is the true index for both MPs
  for (Run in list(list(Retained, "CPUE"), list(Selected, "Survey"), list(Subset(Retained, Sims = 2), "CPUE"))) {
    MSE <- Run[[1]]
    Type <- Run[[2]]
    Fit <- .BuildIndexFitDF(MSE, Type) |> dplyr::filter(.data$Period == "Projection")
    Wide <- dplyr::inner_join(dplyr::filter(Fit, .data$Series == "Index"),
                              dplyr::filter(Fit, .data$Series == "True"), by = c("Sim", "Year", "MP"))
    expect_setequal(unique(Wide$MP), c("CurrentEffort", "SizeLimit"))
    Error <- slot(MSE@OM@Obs[[1]][[1]], Type)@Error
    Error <- Error[cbind(Wide$Sim, match(Wide$Year, as.numeric(colnames(Error))))]
    expect_equal(Wide$Value.x, Wide$Value.y * Error, tolerance = 1e-6)
  }
})

test_that("CombineFleets() keeps the CPUE of a source fleet", {
  skip_on_cran()
  OM <- TwoFleetOM
  OM@nSim <- 2
  OM@pYear <- 3
  for (fl in seq_along(OM@Fleet[[1]]))
    OM@Fleet[[1]][[fl]]@Retention <- Retention(Pars = list(RL50 = 60, RL50_95 = 10))
  OM <- Populate(OM, silent = TRUE)
  Years <- Years(OM, "Historical")
  Value <- stats::setNames(rep(1, length(Years)), Years)
  Fleets <- FleetNames(OM)
  OM <- AddIndex(OM, Value, Name = Fleets[1], Type = "CPUE")
  OM <- AddIndex(OM, Value, Name = Fleets[2], Type = "CPUE", Units = "Number")
  Sep <- Simulate(OM, silent = TRUE)
  Com <- Simulate(CombineFleets(OM, silent = TRUE), silent = TRUE)
  HistYears <- Years(Sep, "H")
  for (i in 1:2) {
    Units <- c("Biomass", "Number")[i]
    a <- .CalcNomIndex(Sep@Number[1], Sep, 1, Fleets[i], Sep@OM@Obs[[1]][[Fleets[i]]]@CPUE, HistYears, Units = Units)
    b <- .CalcNomIndex(Sep@Number[1], Com, 1, Fleets[i], Com@OM@Obs[[1]][[Fleets[i]]]@CPUE, HistYears, Units = Units)
    expect_equal(unname(a), unname(b), tolerance = 1e-6)
  }
})
