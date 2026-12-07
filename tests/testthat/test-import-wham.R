.WHAMFits <- new.env()

# WHAM fits to the WHAM package example data, fitted once per session
.FitWHAM <- function(Name, ...) {
  if (is.null(.WHAMFits[[Name]])) {
    asap <- wham::read_asap3_dat(system.file('extdata', 'ex1_SNEMAYT.dat', package = 'wham'))
    sel <- list(model = rep('logistic', 3), initial_pars = rep(list(c(3, 1)), 3))
    utils::capture.output(suppressWarnings(suppressMessages({
      inp <- wham::prepare_wham_input(asap, selectivity = sel, ...)
      fit <- wham::fit_wham(inp, do.osa = FALSE, do.retro = FALSE, do.sdrep = FALSE,
                            do.check = FALSE, MakeADFun.silent = TRUE)
    })))
    .WHAMFits[[Name]] <- fit
  }
  .WHAMFits[[Name]]
}

.WHAMMaxError <- function(Hist) max(Hist@Misc$Compare[[1]]$Summary, na.rm = TRUE)

.FitWHAMBH <- function() .FitWHAM('BH', recruit_model = 3, NAA_re = list(sigma = 'rec', cor = 'iid'))

test_that('ImportWHAM reproduces a Beverton-Holt WHAM model with recruitment random effects', {
  skip_on_cran()
  skip_if_not_installed('wham')
  fit <- .FitWHAMBH()
  d <- fit$input$data
  OM <- ImportWHAM(fit, nSim = 2, pYear = 3, silent = TRUE)
  expect_s4_class(OM, 'om')
  expect_identical(OM@Misc$Assessment$Framework, 'WHAM')
  expect_identical(OM@Misc$Assessment$ProcError, 'none')

  SRR <- OM@Stock[[1]]@SRR
  expect_identical(SRR@Model, 'BevertonHolt')
  expect_equal(SRR@SpawnLag, 1)
  expect_equal(unique(as.numeric(SRR@Misc$AlphaBeta$alpha)), exp(fit$rep$log_SR_a[1, 1]))
  expect_equal(unique(as.numeric(SRR@Misc$AlphaBeta$beta)), exp(fit$rep$log_SR_b[1, 1]))
  expect_equal(unique(as.numeric(SRR@SD)), exp(fit$parList$log_NAA_sigma[1, 1, 1]))

  Hist <- CompareImport(OM, silent = TRUE)
  expect_lt(.WHAMMaxError(Hist), 0.01)

  Data <- OM@Data[[1]]
  Used <- d$use_agg_catch[, 1] == 1
  expect_equal(as.numeric(Data@Landings@Value[Used, 1]), as.numeric(d$agg_catch[Used, 1]))
  expect_equal(as.numeric(Data@Landings@CV[Used, 1]), sqrt(exp(d$agg_catch_sigma[Used, 1]^2) - 1))
  expect_identical(Data@Survey@Name, fit$input$index_names)
  expect_true(all(is.na(Data@Survey@Value[d$use_indices == 0])))
  expect_equal(unname(Data@Survey@Timing), apply(d$fracyr_indices, 2, stats::median))
  CAA <- Data@LandingsAtAge@Value
  UsedPAA <- d$use_catch_paa[, 1] == 1
  expect_equal(as.numeric(apply(CAA[UsedPAA, 1, , drop = FALSE], 1, sum)), as.numeric(d$catch_Neff[UsedPAA, 1]))
  expect_true(all(is.na(CAA[!UsedPAA, 1, ])))
  Sel <- OM@Obs[[1]][[fit$input$index_names[1]]]@Survey@Selectivity
  expect_equal(max(Sel), 1)

  MSE <- Project(Hist, MPs = c('NoFishing', 'CurrentCatch'), silent = TRUE)
  expect_true(all(is.finite(SBiomass(MSE)$Value)))
})

test_that('ImportWHAM imports a Ricker WHAM model with autocorrelated recruitment', {
  skip_on_cran()
  skip_if_not_installed('wham')
  fit <- .FitWHAM('Ricker', recruit_model = 4, NAA_re = list(sigma = 'rec', cor = 'ar1_y'))
  OM <- ImportWHAM(fit, nSim = 2, pYear = 3, silent = TRUE)
  SRR <- OM@Stock[[1]]@SRR
  expect_identical(SRR@Model, 'Ricker')
  Rho <- -1 + 2 / (1 + exp(-fit$parList$trans_NAA_rho[1, 1, 3]))
  expect_equal(unique(as.numeric(SRR@AC)), Rho)
  expect_equal(unique(as.numeric(SRR@SD)), exp(fit$parList$log_NAA_sigma[1, 1, 1]) / sqrt(1 - Rho^2))
  expect_lt(.WHAMMaxError(CompareImport(OM, silent = TRUE)), 0.01)
})

test_that('ImportWHAM imports a mean-recruitment WHAM model with random effects on all ages', {
  skip_on_cran()
  skip_if_not_installed('wham')
  fit <- .FitWHAM('Rec1', recruit_model = 2, NAA_re = list(sigma = 'rec+1', cor = 'ar1_y'))
  OM <- ImportWHAM(fit, nSim = 2, pYear = 3, silent = TRUE)
  expect_identical(OM@Misc$Assessment$ProcError, 'N')
  expect_identical(OM@Stock[[1]]@SRR@Model, 'HockeyStick')

  PE <- OM@Stock[[1]]@ProcessError
  Rho <- -1 + 2 / (1 + exp(-fit$parList$trans_NAA_rho[1, 1, ]))
  Sigma <- exp(as.numeric(fit$parList$log_NAA_sigma[1, 1, ]))
  expect_equal(as.numeric(PE@SD[1, -1]), Sigma[-1] / sqrt((1 - Rho[2]^2) * (1 - Rho[1]^2)))
  expect_equal(unique(as.numeric(PE@AC[1, -1])), Rho[2])
  expect_equal(dim(PE@NDevProj)[3], 3)

  Hist <- CompareImport(OM, silent = TRUE)
  expect_lt(.WHAMMaxError(Hist), 0.01)

  MSE <- Project(Hist, MPs = 'CurrentCatch', silent = TRUE)
  expect_true(all(is.finite(SBiomass(MSE)$Value)))
  OM <- suppressMessages(ImportWHAM(fit, ProcError = 'MF', nSim = 2, pYear = 3, silent = TRUE))
  expect_null(OM@Stock[[1]]@ProcessError@NDevHist)
  expect_null(OM@Stock[[1]]@ProcessError@SD)
})

test_that('ImportWHAM drops WHAM projection years', {
  skip_on_cran()
  skip_if_not_installed('wham')
  fit <- .FitWHAMBH()
  utils::capture.output(suppressWarnings(suppressMessages(
    Proj <- wham::project_wham(fit, proj.opts = list(n.yrs = 3), do.sdrep = FALSE, MakeADFun.silent = TRUE)
  )))
  expect_gt(dim(Proj$rep$NAA)[3], length(fit$years))
  OM <- ImportWHAM(Proj, nSim = 2, pYear = 3, silent = TRUE)
  expect_equal(as.numeric(Years(OM, 'H')), as.numeric(fit$years))
  expect_lt(.WHAMMaxError(CompareImport(OM, silent = TRUE)), 0.01)
})

test_that('Import() detects WHAM fits and files', {
  skip_on_cran()
  skip_if_not_installed('wham')
  fit <- .FitWHAMBH()
  expect_identical(.DetectFramework(fit), 'WHAM')
  File <- tempfile(fileext = '.rds')
  saveRDS(fit, File)
  on.exit(unlink(File))
  expect_identical(.DetectFramework(File), 'WHAM')
  OM <- Import(File, nSim = 2, pYear = 3, silent = TRUE, FleetNames = 'Trawl')
  expect_identical(FleetNames(OM), 'Trawl')
  expect_identical(OM@Misc$Assessment$Source, File)
})

test_that('ImportWHAM rejects unsupported WHAM models', {
  skip_on_cran()
  skip_if_not_installed('wham')
  fit <- .FitWHAMBH()
  Multi <- fit
  Multi$input$data$n_regions <- 2
  expect_error(ImportWHAM(Multi, silent = TRUE), 'more than one stock, region, or season')
  Old <- fit
  Old$rep$NAA <- Old$rep$NAA[1, 1, , ]
  expect_error(ImportWHAM(Old, silent = TRUE), 'before 2.0')
  expect_error(ImportWHAM(list(a = 1), silent = TRUE), 'not a fitted WHAM model')
})
