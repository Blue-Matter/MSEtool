skip_on_cran()

.SmallOM <- function(OM) {
  nSim(OM)  <- 2
  pYear(OM) <- 2
  OM
}

# mean landings by fleet, from the dynamics and from the generated data
.TrueLandings <- function(Hist, Stocks = 1)
  apply(Hist@Landings[, Stocks, , , drop = FALSE], 'Fleet', sum) / nSim(Hist)

.DataLandings <- function(Hist, Complex = 1)
  colSums(Hist@Data[[1]][[Complex]]@Landings@Value, na.rm = TRUE)

.Projects <- function(Hist)
  inherits(Project(Hist, MPs = "refFCurr", silent = TRUE), "mse")

test_that("AddFleet works with the default fleet for every example OM", {
  for (OM in list(SingleStockOM, MultiStockOM, ComplexOM, HermOM, SeasonalSpatialOM)) {
    OM  <- .SmallOM(OM)
    New <- AddFleet(OM, "New")
    expect_null(New@Data)
    expect_equal(FleetNames(New), c(FleetNames(OM), "New"))

    Before <- Simulate(OM, silent = TRUE)
    Hist   <- Simulate(New, silent = TRUE)
    expect_equal(sum(Hist@Landings[, , , "New"]), 0)
    expect_equal(names(Hist@Data[[1]]), names(Before@Data[[1]]))
    expect_gt(sum(.DataLandings(Hist)), 0)
    expect_true(.Projects(Hist))
  }
})

test_that("the new fleet's name, Obs and data match its catch when the OM has a survey", {
  OM <- .SmallOM(SingleStockOM)
  Yrs <- Years(OM, "H")
  OM <- AddIndex(OM, setNames(seq(1.5, 0.5, length.out = length(Yrs)), Yrs), Name = "Surv",
                 Selectivity = "Biomass")
  ObsNew <- OM@Obs[[1]][[1]]
  ObsNew@Landings <- CatchObs(CV = 1e-4)
  New <- AddFleet(OM, "New", Fleet = OM@Fleet[[1]][[1]], Obs = ObsNew)

  expect_equal(names(New@Obs[[1]]), c(FleetNames(OM), "New", "Surv"))
  expect_equal(New@Fleet[[1]][["New"]]@Name, "New")

  Hist <- Simulate(New, silent = TRUE)
  expect_equal(colnames(Hist@Data[[1]][[1]]@Landings@Value), FleetNames(New))
  expect_equal(.DataLandings(Hist)[["New"]], sum(Hist@Landings[1, 1, , "New"]), tolerance = 0.01)
  expect_true(.Projects(Hist))
})

test_that("a survey with the name of the new fleet is kept as its own index", {
  Index <- function(OM, Name, Type) {
    Yrs <- Years(OM, "H")
    AddIndex(OM, setNames(seq(1.5, 0.5, length.out = length(Yrs)), Yrs), Name = Name,
             CV = 0.2, Selectivity = "Biomass", Type = Type)
  }
  OM <- .SmallOM(TwoFleetOM) |> Index("Surv", "Survey") |> Index("Ind", "CPUE")
  Ages <- OM@Stock[[1]]@Ages@Classes
  Comp <- array(10, c(length(Years(OM, "H")), 1, length(Ages)),
                list(Year = Years(OM, "H"), Fleet = "Surv", Age = Ages))
  OM@Data[[1]]@Years <- Years(OM, "H")
  OM@Data[[1]]@SurveyAtAge <- CompData(Name = "Surv", Value = Comp, Classes = Ages, Units = "years")
  Base <- Simulate(OM, silent = TRUE)
  Fl   <- FleetNames(OM)

  New <- list(
    Add     = AddFleet(OM, "Surv") |> AddFleet("Ind"),
    Rename  = Rename(OM, Fleets = c("Surv", "Ind")),
    RenameP = Rename(Populate(OM, silent = TRUE), Fleets = c("Surv", "Ind")),
    Combine = CombineFleets(OM, list(Surv = Fl), silent = TRUE) |> AddFleet("Ind")
  )
  for (om in New) {
    expect_equal(names(om@Obs[[1]]), c(FleetNames(om), "Surv Survey", "Ind CPUE"))
    expect_equal(om@Data[[1]]@Survey@Name, "Surv Survey")
    expect_equal(om@Data[[1]]@CPUE@Name, "Ind CPUE")
    expect_equal(dimnames(om@Data[[1]]@SurveyAtAge@Value)[[2]], "Surv Survey")
    expect_equal(IndexSelectivity(om, "Surv Survey"), "Biomass")
    expect_match(unlist(om@Data[[1]]@Log$assumption), "is now named", all = FALSE)

    Hist <- Simulate(om, silent = TRUE)
    expect_equal(as.numeric(Hist@OM@Obs[[1]][["Surv Survey"]]@Survey@Efficiency),
                 as.numeric(Base@OM@Obs[[1]][["Surv"]]@Survey@Efficiency), tolerance = 1e-3)
    expect_equal(as.numeric(Hist@OM@Obs[[1]][["Ind CPUE"]]@CPUE@Efficiency),
                 as.numeric(Base@OM@Obs[[1]][["Ind"]]@CPUE@Efficiency), tolerance = 1e-3)
    expect_equal(Hist@Data[[1]][[1]]@SurveyAtAge@Name, "Surv Survey")
    expect_true(.Projects(Hist))
  }
})

test_that("surveys keep their names when no fleet takes them", {
  OM  <- .SmallOM(TwoFleetOM)
  Yrs <- Years(OM, "H")
  OM  <- AddIndex(OM, setNames(seq(1.5, 0.5, length.out = length(Yrs)), Yrs), Name = "Surv",
                  Selectivity = "Biomass")
  Fl  <- FleetNames(OM)
  expect_equal(AddFleet(OM, "New")@Data[[1]]@Survey@Name, "Surv")
  expect_equal(Rename(OM, Fleets = c("A", "B"))@Data[[1]]@Survey@Name, "Surv")
  Swap <- Rename(OM, Fleets = setNames(Fl, rev(Fl)))
  expect_equal(FleetNames(Swap), rev(Fl))
  expect_equal(Swap@Data[[1]]@Survey@Name, "Surv")
})

test_that("Fleet can be a list with one fleet for each stock", {
  OM  <- .SmallOM(MultiStockOM)
  Pop <- Populate(OM, silent = TRUE)
  ByStock <- lapply(Pop@Fleet, `[[`, 1)

  Single <- AddFleet(OM, "New", Fleet = ByStock[[1]])
  expect_error(Simulate(Single, silent = TRUE), "age classes")
  expect_error(AddFleet(OM, "New", Fleet = ByStock[1]), "one <fleet> for each stock")
  expect_error(AddFleet(OM, "New", Fleet = setNames(ByStock, c("A", "B"))), "stock names")
  expect_error(AddFleet(OM, "New", Fleet = 1), "must be class")

  New <- AddFleet(OM, "New", Fleet = rev(ByStock))
  for (st in StockNames(OM)) {
    expect_equal(New@Fleet[[st]][["New"]]@Selectivity, ByStock[[st]]@Selectivity)
    expect_equal(New@Fleet[[st]][["New"]]@Name, "New")
  }
  Hist <- Simulate(New, silent = TRUE)
  expect_true(all(.TrueLandings(Hist, 1) > 0) && all(.TrueLandings(Hist, 2) > 0))
  expect_true(.Projects(Hist))
})

test_that("the new fleet has a share of 0 in the allocations that are set", {
  OM <- .SmallOM(TwoFleetOM)
  Shares <- list(matrix(c(0.6, 0.4), 1))
  OM@CatchFrac <- OM@FleetAllocation <- OM@EffortAllocation <- Shares
  New <- expect_no_warning(AddFleet(OM, "New"))
  for (sl in c("CatchFrac", "FleetAllocation", "EffortAllocation")) {
    expect_equal(unname(slot(New, sl)[[1]]), matrix(c(0.6, 0.4, 0), 1))
    expect_equal(colnames(slot(New, sl)[[1]]), FleetNames(New))
  }
  Hist <- Simulate(New, silent = TRUE)
  expect_equal(sum(Hist@Landings[, , , "New"]), 0)
  expect_true(.Projects(Hist))

  expect_warning(AddFleet(OM, "New", Fleet = OM@Fleet[[1]][[1]]), "share of 0")
})

test_that("AddFleet extends SeasonalAllocation", {
  OM <- .SmallOM(SeasonalSpatialOM)
  OM@SeasonalAllocation <- list(array(c(0.5, rep(0.5 / 11, 11)), c(1, 12, 1)))
  New <- AddFleet(OM, "New")
  Out <- New@SeasonalAllocation[[1]]
  expect_equal(dim(Out), c(1, 12, 2))
  expect_equal(Out[1, 1, 1], 0.5)
  expect_equal(unname(Out[1, , 2]), rep(1 / 12, 12))
  expect_true(.Projects(Simulate(New, silent = TRUE)))
})

test_that("AddFleet adds a column to catch data held by stock", {
  Catch <- \(x) CatchData(Name = "F1", Units = "Biomass",
                          Value = array(x, c(2, 1), list(Year = 1:2, Fleet = "F1")))
  d <- Data(Name = "x")
  d@Landings <- list(A = Catch(1), B = Catch(2))
  Out <- .AddFleetData(d, "New")@Landings
  expect_equal(names(Out), c("A", "B"))
  expect_equal(colnames(Out$B@Value), c("F1", "New"))
  expect_true(all(is.na(Out$B@Value[, "New"])))
})

test_that("an OM with an empty list for Data is treated as having no data", {
  OM <- Populate(.SmallOM(SingleStockOM), silent = TRUE)
  OM@Data <- list()
  expect_length(Simulate(OM, silent = TRUE)@Data, 2)
})

test_that("an OM with a fleet closed in every area in some years can be projected", {
  OM  <- Populate(.SmallOM(TwoFleetOM), silent = TRUE)
  Yrs <- Years(OM, "H")
  Closure <- array(1, c(1, length(Yrs), nArea(OM)),
                   list(Sim = 1, Year = Yrs, Area = seq_len(nArea(OM))))
  Closure[, 1:3, ] <- 0
  OM@Fleet[[1]][[2]]@Closure <- Closure
  expect_true(.Projects(Simulate(OM, silent = TRUE)))

  # area shares of zero supplied by the user
  OM@Fleet[[1]][[2]]@Effort@Distribution <- Closure * 0
  expect_error(Simulate(OM, silent = TRUE), "sum to 1")
})

test_that("AddFleet adds rows of 0 to InterimAdvice given by fleet", {
  OM <- TwoFleetOM
  nSim(OM)  <- 2
  pYear(OM) <- 3
  Fleets  <- FleetNames(OM)
  Interim <- Years(OM, "P")[1:2]
  OM@MPStartYear <- Years(OM, "P")[3]

  OM@InterimAdvice <- expand.grid(Year = Interim, Type = "TAC", Fleet = Fleets, CV = 0.1, Max = 500,
                                  stringsAsFactors = FALSE)
  OM@InterimAdvice$Mean <- 100
  New <- AddFleet(OM, "New")
  IA  <- New@InterimAdvice
  expect_equal(IA$Mean[IA$Fleet == "New"], c(0, 0))
  expect_equal(IA[IA$Fleet != "New", ], OM@InterimAdvice, ignore_attr = TRUE)
  expect_s4_class(Project(Simulate(New, silent = TRUE), MPs = "refFCurr", silent = TRUE), "mse")
  expect_warning(AddFleet(OM, "New", Fleet = OM@Fleet[[1]][[1]]), "InterimAdvice")

  # a total covers the new fleet
  OM@InterimAdvice <- data.frame(Year = rep(Interim, 2), Type = "TAC", Mean = 100, Fleet = rep(c(Fleets[1], NA), each = 2))
  New <- AddFleet(OM, "New")
  expect_equal(New@InterimAdvice, OM@InterimAdvice)
  expect_s4_class(Project(Simulate(New, silent = TRUE), MPs = "refFCurr", silent = TRUE), "mse")

  OM@InterimAdvice <- data.frame(Year = Interim, Type = "TAC", Mean = 100)
  expect_equal(AddFleet(OM, "New")@InterimAdvice, OM@InterimAdvice)
})

test_that("AddFleet copies seasonal InterimAdvice rows", {
  Yrs <- 2030 + c(0, 0.5)
  IA <- rbind(data.frame(Year = Yrs, Type = "TAC", Fleet = "A", Mean = 1:2, Complex = "S"),
              data.frame(Year = 2030, Type = "TAC", Fleet = "B", Mean = 3, Complex = "S"),
              data.frame(Year = 2030, Type = "Effort", Fleet = c("A", "B"), Mean = 1, Complex = "S"))
  New <- .AddFleetInterim(IA, "New")
  expect_equal(New$Year[New$Fleet == "New" & New$Type == "TAC"], Yrs)
  expect_equal(New$Year[New$Fleet == "New" & New$Type == "Effort"], 2030)
})
