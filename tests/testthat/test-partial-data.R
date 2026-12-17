skip_on_cran()

OM <- MultiStockOM
nSim(OM)  <- 2
pYear(OM) <- 2
Names <- StockNames(OM)
Real  <- Simulate(OM, silent = TRUE)@Data[[1]]

.CheckPartial <- function(OM, HasData) {
  Pop <- Populate(OM, silent = TRUE)
  expect_equal(names(Pop@Complexes), Names)
  expect_equal(names(Pop@Data), Names)
  Hist <- Simulate(Pop, silent = TRUE)
  for (nm in Names) {
    Value <- Hist@Data[[1]][[nm]]@Landings@Value
    expect_gt(sum(Value, na.rm = TRUE), 0)
    if (nm %in% HasData)
      expect_equal(unname(Value[, 1]), unname(Real[[nm]]@Landings@Value[, 1]))
  }
  MSE <- Project(Hist, MPs = c("refFCurr", "IndexRate"), silent = TRUE)
  expect_s4_class(MSE, "mse")
  expect_length(MSE@Log$error, 0)
}

test_that("data can be given for some stock complexes", {
  Cases <- list(
    FirstNamed  = list(Data = Real[1], Has = Names[1]),
    SecondNamed = list(Data = Real[2], Has = Names[2]),
    NullFirst   = list(Data = stats::setNames(list(NULL, Real[[2]]), Names), Has = Names[2]),
    NullSecond  = list(Data = list(Real[[1]], NULL), Has = Names[1]),
    Reversed    = list(Data = Real[2:1], Has = Names)
  )
  for (x in Cases) {
    New <- OM
    New@Data <- x$Data
    .CheckPartial(New, x$Has)
  }
  New <- OM
  New@Data <- list(NULL, NULL)
  expect_null(Populate(New, silent = TRUE)@Data)
})

test_that("data for other names give an error", {
  New <- OM
  New@Complexes <- stats::setNames(as.list(1:2), Names)
  New@Data <- list(Other = Real[[1]])
  expect_error(Populate(New, silent = TRUE), "names of the stock complexes")
  New@Data <- stats::setNames(Real, c(Names[1], "Other"))
  expect_error(Populate(New, silent = TRUE), "names of the stock complexes")
})

test_that("an index can be added to any complex", {
  Value <- stats::setNames(rep(1, 5), utils::tail(Years(OM, "H"), 5))
  New <- AddIndex(OM, Value = Value, Name = "Survey1", Selectivity = "Biomass", Complex = 2, CV = 0.2)
  expect_equal(names(New@Data), Names)
  Hist <- Simulate(New, silent = TRUE)
  expect_true("Survey1" %in% Hist@Data[[1]][[2]]@CPUE@Name || "Survey1" %in% Hist@Data[[1]][[2]]@Survey@Name)
})
