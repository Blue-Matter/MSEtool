test_that("PlotStock() omits the depletion plot when no depletion is specified", {
  skip_on_cran()
  stock <- AlbacoreExStock
  expect_true('Depletion' %in% names(PlotStock(stock)))

  Depletion(stock) <- Depletion(Initial = 0.5)
  expect_true('Depletion' %in% names(PlotStock(stock)))

  Depletion(stock) <- Depletion()
  plots <- PlotStock(stock)
  expect_false('Depletion' %in% names(plots))
  expect_true(all(c('Length', 'Weight', 'Maturity', 'NaturalMortality', 'SRR') %in% names(plots)))

  OM <- SingleStockOM
  nSim(OM) <- 2
  OM@Stock[[1]]@Depletion <- Depletion()
  expect_false('Depletion' %in% names(PlotStock(PopulateOM(OM, silent = TRUE))))
})
