.BAMOutput <- function() {
  Ages <- 1:3
  Years <- as.character(2000:2002)
  N <- matrix(c(100, 50, 20), 3, 3, byrow = TRUE, dimnames = list(Years, Ages))
  list(info = list(units.length = 'mm', units.weight = 'kg', units.rec = 'number fish'),
       parms = list(styr = 2000, endyr = 2002, Linf = 500, K = 0.2, t0 = 0, spawn.time = 0, R.virgin.bc = 100),
       a.series = data.frame(age = Ages, weight = c(1, 2, 3), length.cv = 0.1, M = 0.2, mat.female = c(0, 1, 1)),
       N.age = N, B.age = sweep(N, 2, c(1, 2, 3), "*"),
       t.series = data.frame(year = 2000:2002), eq.series = data.frame(SSB.eq = 1))
}

test_that("an importer error names the importer and the assessment and keeps the cause", {
  e <- tryCatch(.WithImportError('ImportX', Source = 'Stock A', stop('subscript out of bounds')), error = identity)
  expect_s3_class(e, 'MSEtool_import_error')
  expect_match(conditionMessage(e), 'ImportX')
  expect_match(conditionMessage(e), 'Stock A')
  expect_match(conditionMessage(e), 'report it')
  expect_match(conditionMessage(e$parent), 'subscript out of bounds')

  e <- tryCatch(.WithImportError('ImportX', cli::cli_abort('Units are not supported.')), error = identity)
  expect_match(conditionMessage(e), 'the assessment')
  expect_no_match(conditionMessage(e), 'report it')

  # nested importers report once
  e <- tryCatch(.WithImportError('ImportOuter', .WithImportError('ImportInner', stop('bad'))), error = identity)
  expect_match(conditionMessage(e), 'ImportInner')
  expect_no_match(conditionMessage(e), 'ImportOuter')

  expect_equal(.WithImportError('ImportX', 1 + 1), 2)
})

test_that("unsupported BAM output is reported all at once", {
  expect_silent(.CheckBAMOutput(.BAMOutput()))

  BAM <- .BAMOutput()
  BAM$info$units.weight <- '1000s mt'
  BAM$info$units.rec <- 'billion fish'
  BAM$a.series$length.cv <- NULL
  BAM$B.age[3, ] <- BAM$B.age[3, ] * 1.5
  BAM$SSB.age.pred <- BAM$N.age * rep(c(1, 2, 3), each = 3)
  BAM$N.age.spawn <- BAM$N.age
  BAM$SSB.age.pred[1, ] <- 0.5 * BAM$SSB.age.pred[1, ]
  e <- tryCatch(.CheckBAMOutput(BAM), error = identity)
  Msg <- cli::ansi_strip(conditionMessage(e))
  expect_match(Msg, 'units.weight')
  expect_match(Msg, 'units.rec')
  expect_match(Msg, 'length.cv')
  expect_match(Msg, 'Weight-at-age')
  expect_match(Msg, 'Reproductive output')
})

test_that("ImportBAM stops with an informative error for unsupported output", {
  skip_if_not_installed('bamExtras')
  BAM <- .BAMOutput()
  BAM$info$species <- 'Test fish'
  BAM$info$units.weight <- '1000s mt'
  class(BAM) <- 'BAMdata'
  e <- tryCatch(ImportBAM(BAM, nSim = 2, silent = TRUE), error = identity)
  expect_s3_class(e, 'MSEtool_import_error')
  expect_match(cli::ansi_strip(conditionMessage(e)), 'Test fish')
  expect_match(cli::ansi_strip(conditionMessage(e$parent)), 'units.weight')
})
