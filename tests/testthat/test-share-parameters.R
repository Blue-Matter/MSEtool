# .ValidateSPFrom() (R/populate-om.R) runs inside PopulateOM() right after
# .UpdateSPFrom(). Fixtures built by extending the packaged MultiStockOM
# (2 stocks) with a duplicated third stock/fleet/obs/imp entry where a 2+-hop
# chain needs to be exercised.

.make_multistock_om <- function(nStock = 2) {
  data(MultiStockOM, envir = environment())
  om <- MultiStockOM
  om@nSim <- 2

  if (nStock == 2) return(om)

  stC <- om@Stock[[1]]
  Name(stC) <- "Stock C"
  om@Stock <- list(om@Stock[[1]], om@Stock[[2]], stC)
  om@Fleet <- c(om@Fleet, stats::setNames(list(om@Fleet[[1]]), "Stock C"))
  om@Obs   <- c(om@Obs,   stats::setNames(list(om@Obs[[1]]), "Stock C"))
  om@Imp   <- c(om@Imp,   stats::setNames(list(om@Imp[[1]]), "Stock C"))
  om
}

test_that("one-hop SPFrom validates and PopulateOM() succeeds", {
  om <- .make_multistock_om()
  sn <- StockNames(om)

  om@Stock[[2]]@SRR@SPFrom <- sn[1]
  om@Stock[[2]]@SRR@ShareSPFrom <- FALSE
  out <- PopulateOM(om, silent = TRUE)
  expect_s4_class(out, "om")
})

test_that("self-reference SPFrom is a no-op", {
  om <- .make_multistock_om()
  sn <- StockNames(om)

  # explicit self-reference
  om1 <- om
  om1@Stock[[2]]@SRR@SPFrom <- sn[2]
  expect_no_error(PopulateOM(om1, silent = TRUE))

  # SPFrom unset entirely
  om2 <- om
  om2@Stock[[2]]@SRR@SPFrom <- NULL
  expect_no_error(PopulateOM(om2, silent = TRUE))
})

test_that("a 2-stock cycle aborts PopulateOM()", {
  om <- .make_multistock_om()
  sn <- StockNames(om)

  om@Stock[[1]]@SRR@SPFrom <- sn[2]
  om@Stock[[2]]@SRR@SPFrom <- sn[1]

  expect_error(PopulateOM(om, silent = TRUE))
})

test_that("a 2+-hop chain aborts PopulateOM()", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[2]]@SRR@SPFrom <- sn[3]  # B -> C
  om@Stock[[3]]@SRR@SPFrom <- sn[1]  # C -> A (B -> C -> A is a 2-hop chain)

  expect_error(PopulateOM(om, silent = TRUE))
})

test_that("weighted multi-source SPFrom validates and PopulateOM() succeeds", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- c(0.6, 0.4) |> stats::setNames(sn[1:2])
  out <- PopulateOM(om, silent = TRUE)
  expect_s4_class(out, "om")
})

test_that("weighted SPFrom produces the expected weighted SProduction", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- c(0.6, 0.4) |> stats::setNames(sn[1:2])

  Eq <- CalcUnfished_Equilibrium(om, silent = TRUE)
  expected <- 0.6 * Eq@SProduction[, 1, ] + 0.4 * Eq@SProduction[, 2, ]
  expect_equal(Eq@SProduction[, 3, ], expected)
})

test_that("weighted SPFrom with a non-terminal source aborts PopulateOM()", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- sn[1]                                  # C -> A (terminal, fine alone)
  om@Stock[[2]]@SRR@SPFrom <- c(0.5, 0.5) |> stats::setNames(sn[c(1, 3)])  # B -> {A, C}; C is not terminal

  expect_error(PopulateOM(om, silent = TRUE))
})

test_that("weighted SPFrom weights not summing to 1 logs a warning but succeeds", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- c(0.6, 0.6) |> stats::setNames(sn[1:2])
  out <- expect_no_error(PopulateOM(om, silent = TRUE))
  expect_true(length(out@Log$warning) > 0)
})

test_that("a negative weight in SPFrom aborts PopulateOM()", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- c(1.5, -0.5) |> stats::setNames(sn[1:2])
  expect_error(PopulateOM(om, silent = TRUE))
})

test_that("a duplicate source stock in SPFrom aborts PopulateOM()", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- c(0.5, 0.5) |> stats::setNames(sn[c(1, 1)])
  expect_error(PopulateOM(om, silent = TRUE))
})

test_that("an unnamed multi-element SPFrom aborts PopulateOM()", {
  om <- .make_multistock_om(nStock = 3)
  sn <- StockNames(om)

  om@Stock[[3]]@SRR@SPFrom <- c(1, 2)
  expect_error(PopulateOM(om, silent = TRUE))
})

test_that("a shared spawning population (stocks recruiting from the same blend) validates", {
  om <- .make_multistock_om()
  sn <- StockNames(om)
  Blend <- stats::setNames(c(1, 1), sn)
  om@Stock[[1]]@SRR@SPFrom <- Blend
  om@Stock[[2]]@SRR@SPFrom <- Blend
  om@Stock[[2]]@SRR@ShareSPFrom <- FALSE
  out <- expect_no_error(PopulateOM(om, silent = TRUE))
  expect_false(any(grepl("weights sum", purrr::map_chr(out@Log$warning, .LogEntryMessage))))
})

test_that("a blended source with a different blend aborts PopulateOM()", {
  om <- .make_multistock_om()
  sn <- StockNames(om)
  om@Stock[[1]]@SRR@SPFrom <- stats::setNames(c(0.5, 0.5), sn)
  om@Stock[[2]]@SRR@SPFrom <- stats::setNames(c(0.3, 0.7), sn)
  expect_error(PopulateOM(om, silent = TRUE), "one-hop")
})
