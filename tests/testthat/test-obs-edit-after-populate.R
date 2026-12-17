# Observation settings changed on an OM that has already been populated (as
# imported OMs are) or conditioned.

skip_on_cran()

data(SingleStockOM, envir = environment())
OM0 <- SingleStockOM
nSim(OM0) <- 3
HistYears <- Years(OM0, 'Historical')
ProjYears <- as.character(Years(OM0, 'Projection'))
FleetName <- FleetNames(OM0)[1]

set.seed(101)
IndexValue <- setNames(runif(length(HistYears), 0.5, 1.5), HistYears)

SurveyOM  <- AddIndex(OM0, IndexValue, Name = 'Surv', Selectivity = 'Biomass')
Populated <- Populate(SurveyOM, silent = TRUE)
Hist0     <- Simulate(SurveyOM, silent = TRUE)

.Survey <- function(Hist) Hist@OM@Obs[[1]][['Surv']]@Survey
.ProjSD <- function(x) apply(log(x@Error[, ProjYears]), 1, sd)

test_that("index CV and AC set after populating or conditioning are used in projections", {
  Before <- AddIndex(OM0, IndexValue, Name = 'Surv', Selectivity = 'Biomass',
                     IndexObs = IndicesObs(CV = 0.05, AC = 0))
  Expected <- .Survey(Simulate(Before, silent = TRUE))

  for (OM in list(Populated, Hist0@OM)) {
    CV(OM@Obs[[1]][['Surv']]@Survey) <- 0.05
    AC(OM@Obs[[1]][['Surv']]@Survey) <- 0
    x <- .Survey(Simulate(OM, silent = TRUE))
    expect_setequal(x@Misc$UserSupplied, c('CV', 'AC'))
    expect_equal(unique(as.numeric(x@CV)), 0.05)
    expect_equal(x@Error, Expected@Error)
  }
})

test_that("an edit that keeps the dimnames is recognised", {
  OM <- Hist0@OM
  x  <- OM@Obs[[1]][['Surv']]@Survey
  OM@Obs[[1]][['Surv']]@Survey@CV <- x@CV / 10
  y <- .Survey(Simulate(OM, silent = TRUE))
  expect_equal(y@Misc$UserSupplied, 'CV')
  expect_equal(as.numeric(y@CV), as.numeric(x@CV) / 10)
  expect_true(all(.ProjSD(y) < .ProjSD(x) / 5))
})

test_that("index Error set after populating is used in projections", {
  OM <- Hist0@OM
  OM@Obs[[1]][['Surv']]@Survey@Error[, ProjYears] <- 1.1
  x <- .Survey(Simulate(OM, silent = TRUE))
  expect_true(all(x@Error[, ProjYears] == 1.1))
  expect_equal(x@Error[, as.character(HistYears)], .Survey(Hist0)@Error[, as.character(HistYears)])
})

test_that("conditioned and populated values are not taken as user-supplied", {
  x <- .Survey(Simulate(Hist0@OM, silent = TRUE))
  expect_equal(x@Misc$UserSupplied, character(0))
  expect_equal(x@Error, .Survey(Hist0)@Error)

  OM <- Hist0@OM
  nSim(OM) <- 2
  x <- .Survey(Simulate(OM, silent = TRUE))
  expect_equal(x@Misc$UserSupplied, character(0))

  # no Obs object before conditioning
  Landings <- apply(Hist0@Landings, c('Sim', 'Year'), sum)[1, as.character(HistYears)]
  OM <- OM0
  OM@Obs[[1]][[FleetName]] <- Obs()
  Data(OM) <- Data(Years = HistYears,
                   Landings = CatchData(Name = FleetName, Units = 'Biomass',
                                        Value = matrix(Landings * exp(rnorm(length(Landings), 0, 0.2)), ncol = 1,
                                                       dimnames = list(Year = HistYears, Fleet = FleetName))))
  Fit <- Simulate(OM, silent = TRUE)
  x <- Simulate(Fit@OM, silent = TRUE)@OM@Obs[[1]][[FleetName]]@Landings
  expect_equal(x@Misc$UserSupplied, character(0))
  expect_equal(as.numeric(x@CV), as.numeric(Fit@OM@Obs[[1]][[FleetName]]@Landings@CV))
})

test_that("removing a user-supplied CV returns to the conditioned value", {
  OM <- Populated
  CV(OM@Obs[[1]][['Surv']]@Survey) <- 0.05
  OM <- Populate(OM, silent = TRUE)
  CV(OM@Obs[[1]][['Surv']]@Survey) <- NULL
  x <- .Survey(Simulate(OM, silent = TRUE))
  expect_equal(x@Misc$UserSupplied, character(0))
  expect_equal(x@CV, .Survey(Hist0)@CV)
})

test_that("errors are redrawn when the CV is changed and there are no real data", {
  Before <- OM0
  Before@Obs[[1]][[FleetName]]@Landings <- CatchObs(CV = 0.5)
  Expected <- Populate(Before, silent = TRUE)@Obs[[1]][[FleetName]]@Landings

  OM <- OM0
  OM@Obs[[1]][[FleetName]]@Landings <- CatchObs(CV = 0.1)
  OM <- Populate(OM, silent = TRUE)
  CV(OM@Obs[[1]][[FleetName]]@Landings) <- 0.5
  x <- Populate(OM, silent = TRUE)@Obs[[1]][[FleetName]]@Landings
  expect_equal(x@CV, Expected@CV)
  expect_equal(x@Error, Expected@Error)
  expect_equal(Populate(OM, silent = TRUE)@Obs[[1]][[FleetName]]@Landings@Bias,
               OM@Obs[[1]][[FleetName]]@Landings@Bias)

  # a user-supplied Error is kept
  Error(OM@Obs[[1]][[FleetName]]@Landings) <- x@Error * 2
  OM <- Populate(OM, silent = TRUE)
  CV(OM@Obs[[1]][[FleetName]]@Landings) <- 0.2
  y <- Populate(OM, silent = TRUE)@Obs[[1]][[FleetName]]@Landings
  expect_equal(y@Error, x@Error * 2)
})

test_that("ESS follows a SampleSize changed after populating unless it is set", {
  Pop <- \(x) PopulateCompObs(x, nSim = 3, HistYears = 2001:2010, ProjYears = 2011:2015, Bins = 1:4)
  x <- Pop(CompObs(SampleSize = 100))
  x@SampleSize <- 50
  expect_true(all(Pop(x)@ESS == 50))

  x <- Pop(CompObs(SampleSize = 100, ESS = 30))
  x@SampleSize <- 50
  expect_true(all(Pop(x)@ESS == 30))
  expect_true(all(Pop(x)@SampleSize == 50))
})

test_that("a Bias that is the same in every simulation is kept when populated again", {
  OM <- OM0
  OM@Obs[[1]][[FleetName]]@Landings <- CatchObs(CV = 0.1)
  OM@Obs[[1]][[FleetName]]@Effort   <- EffortObs(CV = 0.1, Bias = rep(1.2, 3))
  Obs <- Simulate(Populate(OM, silent = TRUE), silent = TRUE)@OM@Obs[[1]][[FleetName]]
  expect_true(all(Obs@Landings@Bias == 1))
  expect_true(all(Obs@Effort@Bias == 1.2))
})

test_that("in-place edits that reuse existing values are recognised", {
  Edits <- list(OneValue = \(x) { x[] <- x[1]; x }, Reordered = \(x) { x[] <- x[c(2, 1, 3)]; x })
  for (nm in names(Edits)) {
    OM <- Hist0@OM
    OM@Obs[[1]][['Surv']]@Survey@CV <- Edits[[nm]](OM@Obs[[1]][['Surv']]@Survey@CV)
    x <- .Survey(Simulate(OM, silent = TRUE))
    expect_equal(x@Misc$UserSupplied, 'CV', info = nm)
    expect_equal(.SimValues(x@CV, 3), as.numeric(OM@Obs[[1]][['Surv']]@Survey@CV), info = nm)
  }

  OM <- Hist0@OM
  x  <- OM@Obs[[1]][['Surv']]@Survey
  OM@Obs[[1]][['Surv']]@Survey@Error[, ProjYears] <- x@Error[1, 1]
  y <- .Survey(Simulate(OM, silent = TRUE))
  expect_equal(y@Misc$UserSupplied, 'Error')
  expect_true(all(y@Error[, ProjYears] == x@Error[1, 1]))
})

test_that("subsetting and reordering simulations is not an edit", {
  Sub <- Subset(Hist0, Sims = c(3, 1, 2))
  expect_equal(.Survey(Simulate(Sub@OM, silent = TRUE))@Misc$UserSupplied, character(0))
})

test_that("index errors are redrawn when TruncSD is changed and there are no real data", {
  Pop <- \(x) PopulateIndexObs(x, nSim = 50, HistYears = 2001:2020, ProjYears = 2021:2040)
  Lim <- sdconv(1, 0.2)
  x   <- Pop(IndicesObs(CV = 0.2))
  expect_gt(max(abs(log(x@Error))), 2.5 * Lim)
  expect_identical(Pop(x)@Error, x@Error)
  x@TruncSD <- 1
  expect_lt(max(abs(log(Pop(x)@Error))), 2.1 * Lim)

  # an object with no record of the filled values is left as it is
  x <- Pop(IndicesObs(CV = 0.2))
  x@Misc$Filled <- NULL
  expect_identical(Pop(x)@Error, x@Error)
})

test_that("implementation Error follows Mean and SD changed after populating", {
  Pop <- \(x) PopulateImp(x, nSim = 50, HistYears = 2001:2020, ProjYears = 2021:2040)
  x   <- Pop(Imp(TAC = ImpSlot(Mean = 1, SD = 0.1)))
  expect_identical(Pop(x)@TAC@Error, x@TAC@Error)
  expect_null(Pop(x)@Effort@Error)

  y <- x
  y@TAC@SD <- 0.5
  expect_equal(stats::sd(log(Pop(y)@TAC@Error)), sdconv(1, 0.5), tolerance = 0.1)

  y <- x
  y@TAC@Mean <- 0.7
  expect_equal(mean(Pop(y)@TAC@Error), 0.7, tolerance = 0.02)

  # a user-supplied Error is kept
  y <- x
  y@TAC@Error[] <- 1.2
  y <- Pop(y)
  y@TAC@SD <- 0.5
  expect_true(all(Pop(y)@TAC@Error == 1.2))
})

test_that("implementation SD changed on a populated OM is used, for fewer simulations too", {
  OM <- OM0
  nSim(OM) <- 20
  OM@Imp <- Imp(TAC = ImpSlot(Mean = 1, SD = c(0.05, 0.15)))
  OM <- Populate(OM, silent = TRUE)
  OM2 <- OM
  nSim(OM2) <- 10
  Kept <- Simulate(OM2, silent = TRUE)@OM@Imp[[1]][[1]]@TAC@Error
  expect_equal(as.numeric(Kept[1:10, ProjYears]), as.numeric(OM@Imp[[1]][[1]]@TAC@Error[1:10, ProjYears]))

  OM@Imp[[1]][[1]]@TAC@SD <- 0.5
  Error <- Simulate(OM, silent = TRUE)@OM@Imp[[1]][[1]]@TAC@Error
  expect_equal(stats::sd(log(Error)), sdconv(1, 0.5), tolerance = 0.1)
})
