test_that("convergence warnings carry their name and sims and are muffled in searches", {
  Raise <- \() .ConvergenceWarning("Solver {.val A} did not converge.", name = 'Solver', sim = c(2L, 3L))
  W <- tryCatch(Raise(), warning = identity)
  expect_s3_class(W, 'MSEtool_convergence')
  expect_identical(W$log_sim, c(2L, 3L))

  Caught <- .CollectWarnings({
    Raise()
    warning('other')
    1
  })
  expect_identical(Caught$Warnings, 'other')
  expect_length(Caught$Entries, 1)
  expect_identical(Caught$Entries[[1]]$name, 'Solver')
  expect_identical(Caught$Entries[[1]]$sim, c(2L, 3L))

  expect_no_warning(.MuffleConvergence(Raise()))
  expect_warning(.MuffleConvergence(warning('other')), 'other')
})

.HermLogOM <- function() {
  data(HermOM, envir = environment())
  om <- HermOM
  om@nSim <- 2
  om
}

.LogNames <- function(Hist) purrr::map_chr(Hist@Log$warning, \(e) .LogEntryName(e))

test_that("Simulate logs unconverged SPFrom-linked equilibrium recruitment by sim", {
  skip_on_cran()
  Solve <- .SolveLinkedRelRecruits
  local_mocked_bindings(.SolveLinkedRelRecruits = \(...) Solve(..., maxIter = 1))
  Hist <- expect_no_warning(Simulate(.HermLogOM(), silent = TRUE))
  Entries <- Hist@Log$warning[.LogNames(Hist) == 'Equilibrium']
  expect_gt(length(Entries), 0)
  expect_match(Entries[[1]]$message, 'did not converge')
  expect_setequal(unique(unlist(purrr::map(Entries, 'sim'))), 1:2)
})

test_that("Simulate logs an unconverged Herm per-recruit plus group by sim", {
  skip_on_cran()
  Block <- .CalcNPRHermBlock
  local_mocked_bindings(.CalcNPRHermBlock = \(...) Block(..., maxCycle = 1))
  Hist <- expect_no_warning(Simulate(.HermLogOM(), silent = TRUE))
  Entries <- Hist@Log$warning[.LogNames(Hist) == 'HermPerRecruit']
  expect_gt(length(Entries), 0)
  expect_setequal(unique(unlist(purrr::map(Entries, 'sim'))), 1:2)
})

test_that("a converged HermOM simulation logs no solver warnings", {
  skip_on_cran()
  Hist <- Simulate(.HermLogOM(), silent = TRUE)
  expect_false(any(c('Equilibrium', 'HermPerRecruit') %in% .LogNames(Hist)))
})
