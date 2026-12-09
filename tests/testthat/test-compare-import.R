test_that("CompareImport() compares an SS3 OM with the SS3 output", {
  skip_on_cran()
  SSDir <- file.path("../../..", "WCNPOSWO-2023", "Final Base-case") |>
    testthat::test_path()
  skip_if_not(file.exists(file.path(SSDir, "Report.sso")))
  skip_if_not_installed("r4ss", "1.52.1")

  OM <- suppressMessages(ImportSS(SSDir, nSim = 2, pYear = 2, silent = TRUE))
  expect_equal(OM@Misc$Assessment$Framework, 'SS3')
  Hist <- CompareImport(OM, silent = TRUE, thresh = Inf)
  expect_s4_class(Hist, 'hist')
  Cmp <- Hist@Misc$Compare
  for (x in Cmp)
    for (nm in c('Number', 'Recruits', 'Biomass'))
      expect_lt(x$Summary[[nm]], 1, label = paste(x$Stock, nm))
  expect_lt(Cmp[[1]]$Summary[['Landings']], 1)

  Gen <- .CompareGenSteps(Hist)
  expect_gt(length(Gen), 0)
  x <- Cmp[[1]]$Recruits$MARE
  expect_true(all(is.na(x$MARE[round(x$Year, 6) %in% round(Gen, 6)])))
  expect_true(any(!is.na(x$MARE)))
  for (nm in c('Landings', 'Biomass')) {
    x <- Cmp[[1]][[nm]]$MARE
    expect_true(all(is.na(x$MARE[x$Year >= min(Gen) - 1e-6])), label = nm)
  }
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
})

test_that("CompareImport() compares each simulation with its SS3 run", {
  skip_on_cran()
  Runs <- c("01_6.20", "09_7.00", "17_7.80")
  SSDir <- file.path("../../..", "WCNPOSWO-2023", "Final Base-case", "R0_prof", Runs) |>
    testthat::test_path()
  skip_if_not(all(file.exists(file.path(SSDir, "Report.sso"))))
  skip_if_not_installed("r4ss", "1.52.1")

  OM <- suppressMessages(ImportSS(SSDir, pYear = 2, silent = TRUE))
  expect_equal(nSim(OM), 3)
  expect_equal(unname(dim(OM@Misc$Assessment$Number[[1]])[1]), 3)
  Hist <- Simulate(OM, silent = TRUE)
  for (s in 1:3) {
    Cmp <- CompareImport(Hist, sim = s, silent = TRUE, thresh = Inf)@Misc$Compare
    for (nm in c("Number", "Recruits", "Landings"))
      expect_lt(Cmp[[1]]$Summary[[nm]], 2, label = paste(s, nm))
  }
})
