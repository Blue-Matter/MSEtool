YearSlots <- c('nYear', 'pYear', 'nSim', 'CurrentYear', 'Years')

test_that("Stock() and the example stocks have empty year and simulation slots", {
  Stocks <- c(
    list(Stock(), AlbacoreExStock, ButterfishExStock, GrouperFemaleExStock,
         GrouperMaleExStock, SeasonalSpatialExStock),
    unlist(lapply(list(SingleStockOM, TwoFleetOM, MultiStockOM, ComplexOM, HermOM, SeasonalSpatialOM),
                  \(OM) unclass(OM@Stock)))
  )
  for (stock in Stocks)
    for (sl in YearSlots)
      expect_null(methods::slot(stock, sl))
})

test_that("Years() of an unpopulated stock or fleet is empty", {
  expect_identical(Years(Stock()), numeric(0))
  expect_identical(Years(Stock(), 'H'), numeric(0))
  expect_identical(Years(Fleet()), numeric(0))
})

test_that("Years() of a populated stock gives its years", {
  stock <- PopulateStock(AlbacoreExStock, nYear = 10, pYear = 5, CurrentYear = 2020,
                         nSim = 2, silent = TRUE)
  expect_equal(Years(stock), 2011:2025)
  expect_equal(Years(stock, 'H'), 2011:2020)
})

test_that("a stock can be replaced in a populated OM whose years differ from the current year", {
  skip_on_cran()
  OM <- SingleStockOM
  nSim(OM) <- 2
  nYear(OM) <- 15
  pYear(OM) <- 5
  CurrentYear(OM) <- 2010
  OM <- PopulateOM(OM, silent = TRUE)

  OM@Stock[[1]] <- AlbacoreExStock
  OM <- PopulateOM(OM, silent = TRUE)
  expect_equal(Years(OM@Stock[[1]]), 1996:2015)
  expect_equal(OM@Stock[[1]]@nSim, 2)

  Hist <- Simulate(OM, silent = TRUE)
  expect_s4_class(Hist, 'hist')
  expect_true(all(is.finite(Hist@SBiomass)))
})

test_that("plots of an unpopulated stock work", {
  skip_on_cran()
  expect_s3_class(PlotSRR(AlbacoreExStock), 'ggplot')
  expect_no_error(PlotLength(AlbacoreExStock))
  expect_no_error(suppressMessages(PlotSelectivity(AsympExFleet, Stock = AlbacoreExStock)))
  expect_no_error(PlotStock(AlbacoreExStock, silent = TRUE))
})
