# The example data objects are complete, and work with the functions that use data

.ExData <- list(DataRich = DataRichExData, TwoFleet = TwoFleetExData, DataLimited = DataLimitedExData)
.DataSlots <- c("Landings", "CPUE", "Survey", "LandingsAtAge", "LandingsAtSize")

test_that("the example data are valid and have the current class structure", {
  for (Data in .ExData) {
    expect_true(validObject(Data, complete = TRUE))
    expect_identical(as.numeric(Years(Data)), as.numeric(1986:2025))
    expect_false(anyNA(Data@Landings@Value))
  }
  expect_identical(FleetNames(TwoFleetExData), c("Longline", "Trawl"))
})

test_that("every index observation has a CV", {
  for (Data in .ExData) {
    for (i in c("CPUE", "Survey")) {
      Index <- slot(Data, i)
      expect_identical(is.na(Index@Value), is.na(Index@CV))
    }
  }
})

test_that("the MPs calculate advice from the example data", {
  skip_on_cran()
  for (Data in .ExData) {
    for (MP in list(IndexRate, IndexTarget, SurplusProduction)) {
      TAC <- sum(unlist(MP(Data)@TAC))
      Recent <- mean(rowSums(utils::tail(Data@Landings@Value, 5)))
      expect_gt(TAC, 0.5 * Recent)
      expect_lt(TAC, 2 * Recent)
    }
  }
})

test_that("the fishery data are the same after writing and reading a csv file", {
  Values <- \(x) if (is.null(x@Value)) NULL else unname(x@Value)
  for (Data in .ExData) {
    File <- withr::local_tempfile(fileext = ".csv")
    WriteDataCSV(Data, File, silent = TRUE)
    Read <- ReadDataCSV(File, silent = TRUE)
    for (i in .DataSlots) {
      expect_equal(Values(slot(Read, i)), Values(slot(Data, i)))
      expect_identical(slot(Read, i)@Name, slot(Data, i)@Name)
    }
  }
})

test_that("the example data can be plotted", {
  skip_on_cran()
  for (Data in .ExData) expect_no_error(ggplot2::ggplot_build(PlotData(Data)))
})
