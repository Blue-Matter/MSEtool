skip_on_cran()

.NoDepletion <- function(OM, Stocks = seq_along(OM@Stock)) {
  for (st in Stocks) OM@Stock[[st]]@Depletion <- Depletion()
  OM
}

# draws the plot without opening a device in the working directory
.Draws <- function(p) {
  f <- withr::local_tempfile(fileext = ".png")
  suppressMessages(ggplot2::ggsave(f, p, width = 6, height = 4))
  file.exists(f)
}

OM <- MultiStockOM
nSim(OM)  <- 2
pYear(OM) <- 2

test_that("PlotDepletion shows the trajectory when there are no depletion targets", {
  NoTargets <- .NoDepletion(OM)
  Hist <- Simulate(NoTargets, silent = TRUE)
  p <- PlotDepletion(Hist)
  expect_s3_class(p, "ggplot")
  expect_false(inherits(p, "patchwork"))
  expect_true(.Draws(p))

  B_B0 <- B_B0(Hist) |> dplyr::filter(Period == "Historical")
  expect_equal(sort(p$data$Value), sort(B_B0$Value))
  expect_setequal(as.character(p$data$Stock), StockNames(OM))

  p <- PlotDepletion(Hist, Stocks = 2)
  expect_equal(unique(as.character(p$data$Stock)), StockNames(OM)[2])

  MSE <- Project(Hist, MPs = "refFCurr", silent = TRUE)
  expect_true(.Draws(PlotDepletion(MSE)))

  # nothing to show before simulating
  expect_error(PlotDepletion(NoTargets), "No populated")
  expect_error(PlotDepletion(NoTargets@Stock[[1]]), "No populated")
})

test_that("PlotDepletion works when only some stocks have a depletion target", {
  Some <- .NoDepletion(OM, 1)
  p <- PlotDepletion(Some)
  expect_equal(unique(as.character(p$data$Stock)), StockNames(OM)[2])
  expect_false(inherits(p$facet, "FacetNull"))

  p <- suppressWarnings(PlotDepletion(Simulate(Some, silent = TRUE)))
  expect_s3_class(p, "patchwork")
  expect_true(.Draws(p))
  expect_setequal(as.character(p[[2]]$data$Stock), StockNames(OM))
})

test_that("PlotDepletion draws one line for each stock and simulation", {
  p <- PlotDepletion(Simulate(.NoDepletion(OM), silent = TRUE), byStock = FALSE)
  expect_length(unique(ggplot2::layer_data(p, 1)$group), 4)
})
