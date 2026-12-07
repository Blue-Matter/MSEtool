test_that("CompareSS() simulates an om with optional calculations switched off", {
  skip_on_cran()
  SSDir <- file.path("../../..", "WCNPOSWO-2023", "Final Base-case") |>
    testthat::test_path()
  skip_if_not(file.exists(file.path(SSDir, "Report.sso")))
  skip_if_not_installed("r4ss", "1.52.1")

  OM <- suppressMessages(ImportSS(SSDir, nSim = 2, pYear = 2,
                                  CatchUnits = "Biomass", silent = TRUE))
  FromOM   <- CompareSS(SSDir, OM, thresh = Inf, silent = TRUE)
  FromHist <- CompareSS(SSDir, Simulate(OM, silent = TRUE), thresh = Inf, silent = TRUE)
  for (nm in c('Recruits', 'Number', 'Biomass', 'Landings', 'Discards'))
    expect_equal(FromOM[[nm]]$df, FromHist[[nm]]$df, label = nm)
})

test_that("CompareImport() reproduces CompareSS() for an SS3 OM", {
  skip_on_cran()
  SSDir <- file.path("../../..", "WCNPOSWO-2023", "Final Base-case") |>
    testthat::test_path()
  skip_if_not(file.exists(file.path(SSDir, "Report.sso")))
  skip_if_not_installed("r4ss", "1.52.1")

  OM <- suppressMessages(ImportSS(SSDir, nSim = 2, pYear = 2, silent = TRUE))
  expect_equal(OM@Misc$Assessment$Framework, 'SS3')
  Hist <- CompareImport(OM, silent = TRUE, thresh = Inf)
  expect_s4_class(Hist, 'hist')
  SS <- CompareSS(SSDir, Hist, thresh = Inf, silent = TRUE)
  Cmp <- Hist@Misc$Compare
  MaxSS <- function(nm) max(SS[[nm]]$MARE$MARE, na.rm = TRUE)
  MaxCI <- function(nm) max(vapply(Cmp, function(x) x$Summary[[nm]], numeric(1)), na.rm = TRUE)
  for (nm in c('Recruits', 'Biomass', 'Landings'))
    expect_equal(MaxCI(nm), MaxSS(nm), tolerance = 1e-6, label = nm)
  expect_true(all(vapply(Cmp, function(x) is.finite(x$Summary[['Number']]), logical(1))))

  Gen <- .CompareGenSteps(Hist)
  expect_gt(length(Gen), 0)
  for (x in list(Cmp[[1]]$Recruits$MARE, SS$Recruits$MARE)) {
    expect_true(all(is.na(x$MARE[round(x$Year, 6) %in% round(Gen, 6)])))
    expect_true(any(!is.na(x$MARE)))
  }
  expect_true(all(is.na(Cmp[[1]]$Landings$MARE$MARE[Cmp[[1]]$Landings$MARE$Year >= min(Gen) - 1e-6])))
  expect_true(all(is.na(SS$Biomass$MARE$MARE[SS$Biomass$MARE$Year >= min(Gen) - 1e-6])))
  expect_true(isTRUE(attr(Hist@OM@Misc$Assessment$Reported[[1]]$Landings, 'AllStocks')))

  NoRef <- suppressMessages(ImportSS(SSDir, nSim = 2, pYear = 2, silent = TRUE, KeepAssessment = FALSE))
  expect_null(NoRef@Misc$Assessment)
})

test_that("discards within the rounding of SS3 reported values have no error", {
  expect_equal(.SSPrintTolerance(c(0, 521.002, 9.08744)), c(0, 5e-4, 5e-6))
  expect_equal(.CompareAbsError(c(0.00184, 1e-9, 0.003), c(0.001, 0, 0.001), NA, NA,
                                c(0.001, 0.001, 0.001)), c(0, 0, 2))

  skip_on_cran()
  SSDir <- file.path("../../..", "SS3-CaseStudies", "NSWO_minsize_rel88") |>
    testthat::test_path()
  skip_if_not(file.exists(file.path(SSDir, "Report.sso")))
  skip_if_not_installed("r4ss", "1.52.1")

  OM <- suppressMessages(ImportSS(SSDir, nSim = 1, pYear = 2, silent = TRUE))
  expect_false(is.null(attr(OM@Misc$Assessment$Reported[[1]]$Discards, 'Tolerance')))
  Hist <- CompareImport(OM, silent = TRUE, thresh = Inf)
  expect_lt(Hist@Misc$Compare[[1]]$Summary[['Discards']], 1)
  SS <- CompareSS(SSDir, Hist, thresh = Inf, silent = TRUE)
  expect_lt(max(SS$Discards$MARE$MARE, na.rm = TRUE), 1)
})
