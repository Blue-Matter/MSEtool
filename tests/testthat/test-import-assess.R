.JJMFile <- .WriteSynthJJM()
.FRASAMFile <- .WriteSynthFRASAM()

.MaxError <- function(Hist) {
  Sum <- Hist@Misc$Compare[[1]]$Summary
  max(Sum, na.rm = TRUE)
}

test_that('ImportJJM reproduces the JJM assessment', {
  skip_on_cran()
  OM <- ImportJJM(.JJMFile, nSim = 2, pYear = 2, silent = TRUE)
  expect_s4_class(OM, 'om')
  Assess <- OM@Misc$Assessment
  expect_s3_class(Assess, 'AssessOutput')
  expect_identical(Assess$Framework, 'JJM')
  expect_false(is.null(Assess$Reported[[1]]$SBiomass))
  expect_null(Assess$Data)

  Hist <- CompareImport(OM, silent = TRUE)
  expect_s4_class(Hist, 'hist')
  expect_true(all(c('Number', 'SBiomass', 'Recruits', 'Landings', 'F') %in% names(Hist@Misc$Compare[[1]])))
  expect_lt(.MaxError(Hist), 0.01)
})

test_that('ImportFRASAM reproduces the frasam assessment', {
  skip_on_cran()
  Fits <- readRDS(.FRASAMFile)
  for (sc in c('BH', 'Mesnil')) {
    OM <- ImportFRASAM(Fits, Scenario = sc, nSim = 2, pYear = 2, silent = TRUE)
    expect_identical(OM@Misc$Assessment$ProcError, 'N')
    expect_null(OM@Misc$Assessment$Original)
    PE <- OM@Stock[[1]]@ProcessError
    expect_false(is.null(PE@NDevHist))
    expect_false(is.null(PE@NDevProj))
    Hist <- CompareImport(OM, silent = TRUE)
    expect_lt(.MaxError(Hist), 0.01)

    OM <- ImportFRASAM(Fits, Scenario = sc, ProcError = 'MF', nSim = 2, pYear = 2, silent = TRUE)
    expect_false(is.null(OM@Misc$Assessment$Original))
    expect_null(OM@Stock[[1]]@ProcessError@NDevHist)
    expect_lt(.MaxError(CompareImport(OM, silent = TRUE)), 0.01)
  }
})

test_that('frasam Mesnil SRR is imported with gamma', {
  skip_on_cran()
  Fit <- readRDS(.FRASAMFile)[['Mesnil']]
  OM <- ImportFRASAM(Fit, nSim = 2, pYear = 2, silent = TRUE)
  expect_gt(OM@Stock[[1]]@SRR@Pars$gamma[1], 0)

  a <- exp(Fit$par_list$rec_loga[[1]])
  b <- exp(Fit$par_list$rec_logb[[1]])
  g <- Fit$input$gamma
  S <- colSums(as.matrix(Fit$ssb)) / Fit$input$scale
  Pred <- Fit$input$scale_number * a / 2 * (S + sqrt(b^2 + g^2 / 4) - sqrt((S - b)^2 + g^2 / 4))
  RecPred <- OM@Misc$Assessment$Derived[[1]]$RecPred[1, ]
  expect_equal(as.numeric(RecPred[-1]), as.numeric(Pred[-1]), tolerance = 1e-8)
})

test_that('Import detects the assessment framework', {
  skip_on_cran()
  expect_identical(.DetectFramework(.JJMFile), 'JJM')
  expect_identical(.DetectFramework(ReadJJM(.JJMFile)), 'JJM')
  expect_identical(.DetectFramework(.FRASAMFile), 'frasam')
  expect_identical(.DetectFramework(readRDS(.FRASAMFile)[[1]]), 'frasam')
  expect_error(.DetectFramework(tempdir()), 'Could not identify')

  OM <- Import(.FRASAMFile, Scenario = 'BH', nSim = 2, pYear = 2, silent = TRUE)
  expect_identical(OM@Misc$Assessment$Framework, 'frasam')
})

test_that('ImportAssess matrix interface and KeepAssessment', {
  skip_on_cran()
  Fit <- readRDS(.FRASAMFile)[['BH']]
  dnms <- list(Age = rownames(Fit$naa), Year = colnames(Fit$naa))
  AgeYear <- function(m) {
    m <- as.matrix(m)
    dimnames(m) <- dnms
    m
  }
  Args <- list(NAA = AgeYear(Fit$naa), FAA = AgeYear(Fit$faa), MAA = AgeYear(Fit$input$dat$M),
               WAA = AgeYear(Fit$input$dat$waa) / 1000, MatAA = AgeYear(Fit$input$dat$maa),
               CAA = AgeYear(Fit$caa), SRR = .FRASAMSRR(Fit, 1000), ProcError = 'MF',
               nSim = 2, pYear = 2, silent = TRUE)

  OM <- do.call(ImportAssess, Args)
  expect_identical(OM@Misc$Assessment$Framework, 'Assessment')
  expect_lt(.MaxError(CompareImport(OM, silent = TRUE)), 0.01)

  OM <- do.call(ImportAssess, c(Args, KeepAssessment = FALSE))
  expect_null(OM@Misc$Assessment)
  expect_error(CompareImport(OM, silent = TRUE), 'No assessment stored')
})

test_that('stored assessment is checked against the OM and dropped from the mse', {
  skip_on_cran()
  OM <- ImportJJM(.JJMFile, nSim = 2, pYear = 2, silent = TRUE)

  Bad <- OM
  Bad@Misc$Assessment$Fleets <- 'Other'
  expect_error(CompareImport(Bad, silent = TRUE), 'does not match')

  MSE <- Project(Simulate(OM, silent = TRUE), MPs = 'refFCurr', silent = TRUE)
  expect_null(MSE@OM@Misc$Assessment)
})

test_that('ImportBAM stores the assessment for CompareImport', {
  skip_on_cran()
  skip_if_not_installed('bamExtras')
  OM <- ImportBAM('RedSnapper', nSim = 2, pYear = 2, silent = TRUE)
  expect_identical(OM@Misc$Assessment$Framework, 'BAM')
  Sum <- CompareImport(OM, silent = TRUE)@Misc$Compare[[1]]$Summary
  expect_true(all(Sum[c('Number', 'Recruits', 'Biomass', 'Landings', 'Discards', 'F')] < 0.01))
})

# assessment inputs of the synthetic JJM report, as stored by ImportJJM()
.JJMInputs <- function() {
  x <- ImportJJM(.JJMFile, nSim = 2, pYear = 2, silent = TRUE)@Misc$Assessment
  x$Derived <- NULL
  x
}

.OMSlots <- function(OM) {
  st <- OM@Stock[[1]]
  fl <- OM@Fleet[[1]][[1]]
  list(M = st@NaturalMortality@MeanAtAge, Fec = st@Fecundity@MeanAtAge,
       RecDevHist = st@SRR@RecDevHist, RecDevInit = st@SRR@RecDevInit,
       F = ArrayMultiply(fl@Effort@Effort, fl@Catchability@Efficiency)[, colnames(fl@Effort@Effort), drop = FALSE],
       Sel = fl@Selectivity@MeanAtAge)
}

test_that('ImportAssess accepts a plain list and component objects in place of arrays', {
  skip_on_cran()
  x <- .JJMInputs()
  OM <- ImportAssess(x, nSim = 2, pYear = 2, silent = TRUE)

  OMList <- ImportAssess(unclass(x), nSim = 2, pYear = 2, silent = TRUE)
  expect_equal(.OMSlots(OMList), .OMSlots(OM))

  y <- x
  y$NaturalMortality[[1]] <- NaturalMortality(MeanAtAge = x$NaturalMortality[[1]])
  y$Maturity[[1]] <- Maturity(MeanAtAge = x$Maturity[[1]])
  OMObj <- ImportAssess(y, nSim = 2, pYear = 2, silent = TRUE)
  expect_equal(.OMSlots(OMObj), .OMSlots(OM))
  expect_lt(.MaxError(CompareImport(OMObj, silent = TRUE)), 0.01)
})

test_that('Import passes an assessment-structure list with a data object to ImportAssess', {
  skip_on_cran()
  x <- .JJMInputs()
  expect_identical(.DetectFramework(x), 'Assess')
  expect_identical(.DetectFramework(unclass(x)), 'Assess')

  OM <- ImportAssess(x, nSim = 2, pYear = 2, silent = TRUE)
  D <- Simulate(OM, silent = TRUE)@Data[[1]][[1]]
  expect_s4_class(D, 'data')

  x$Data <- D
  OMData <- Import(unclass(x), nSim = 2, pYear = 2, silent = TRUE)
  expect_identical(OMData@Data[[1]], D)
  expect_equal(.OMSlots(OMData), .OMSlots(OM))
  expect_lt(.MaxError(CompareImport(OMData, silent = TRUE)), 0.01)
  expect_s4_class(Simulate(OMData, silent = TRUE), 'hist')
})

test_that('ImportAssess uses supplied recruitment deviations and Efficiency as given', {
  skip_on_cran()
  x <- .JJMInputs()
  OM <- ImportAssess(x, nSim = 2, pYear = 2, silent = TRUE, populate = FALSE)
  SRR <- OM@Stock[[1]]@SRR

  y <- x
  y$SRR[[1]]$RecDevHist <- SRR@RecDevHist * 1.1
  y$SRR[[1]]$RecDevInit <- SRR@RecDevInit
  y$SRR[[1]]$InitialAtAge <- array(1, dim(SRR@RecDevInit), dimnames(SRR@RecDevInit))
  OMDev <- ImportAssess(y, nSim = 2, pYear = 2, silent = TRUE, populate = FALSE)
  expect_equal(OMDev@Stock[[1]]@SRR@RecDevHist, SRR@RecDevHist * 1.1)
  expect_null(OMDev@Stock[[1]]@Depletion@Misc$InitialAtAge)

  Fl <- .AssessFleetElement(x$Fleet[[1]]$F, 1, x$Fleets)
  Apical <- apply(Fl, c(1, 3), max)
  y <- x
  y$Fleet[[1]]$Efficiency <- array(max(Apical), c(1, length(x$Fleets)),
                                   dimnames = list(Sim = 1, Fleet = x$Fleets))
  OMEff <- ImportAssess(y, nSim = 2, pYear = 2, silent = TRUE, populate = FALSE)
  fl <- OMEff@Fleet[[1]][[1]]
  expect_equal(as.numeric(fl@Catchability@Efficiency), max(Apical))
  expect_equal(.OMSlots(OMEff)$F, .OMSlots(OM)$F, ignore_attr = TRUE)
})

test_that('ImportAssess builds simulation-specific OMs from arrays with a Sim dimension', {
  skip_on_cran()
  x <- .JJMInputs()
  Sims <- function(a, scale) {
    if (is.null(a)) return(NULL)
    out <- abind::abind(a, a * scale, along = 1)
    names(dimnames(out)) <- names(dimnames(a))
    dimnames(out)$Sim <- 1:2
    out
  }
  y <- x
  y$Number[[1]] <- Sims(x$Number[[1]], 1.2)
  y$Reported[[1]] <- lapply(x$Reported[[1]], \(a) if (is.array(a) && dim(a)[1] == 1) Sims(a, 1.2) else a)
  OM <- ImportAssess(y, nSim = 5, pYear = 2, silent = TRUE)
  expect_identical(nSim(OM), 2L)
  RDI <- OM@Stock[[1]]@SRR@RecDevInit
  expect_identical(dim(RDI)[1], 2L)
  expect_false(isTRUE(all.equal(RDI[1, ], RDI[2, ])))
  for (s in 1:2)
    expect_lt(.MaxError(CompareImport(OM, sim = s, silent = TRUE)), 1)
})

test_that('ImportAssess requires supplied deviations when numbers are not in the OM age classes', {
  skip_on_cran()
  x <- .JJMInputs()
  y <- x
  y$Ages[[1]] <- Ages(MaxAge = max(y$Ages[[1]]@Classes) + 1, MinAge = min(y$Ages[[1]]@Classes))
  expect_error(ImportAssess(y, nSim = 2, pYear = 2, silent = TRUE), 'cannot be calculated')
})

test_that('ImportAssess checks the names and years of the data', {
  skip_on_cran()
  x <- .JJMInputs()
  Yr <- x$Years
  L <- matrix(1, length(Yr), length(x$Fleets), dimnames = list(Year = Yr, Fleet = x$Fleets))
  I <- matrix(1, length(Yr), 1, dimnames = list(Year = Yr, Index = 'A'))
  Comp <- array(1, c(length(Yr), 1, 2), dimnames = list(Year = Yr, Fleet = 'A', Age = 1:2))
  D <- Data(Name = 'Stock', Years = Yr)
  Imp <- \(Data, populate = FALSE) ImportAssess(x, Data = Data, nSim = 2, pYear = 2, populate = populate, silent = TRUE)
  Rows <- \(m, Names) {
    rownames(m) <- Names
    m
  }

  expect_error(Imp(list(Landing = L)), 'Unknown element.*Landing')
  expect_error(Imp(list(Survey = list(Value = I, Val = I))), 'Unknown element.*Val')
  expect_error(Imp(list(LandingsCV = L)), 'requires')
  expect_error(Imp(5), 'named list')
  expect_error(Imp(list(Foo = D)), 'must be stock names')
  expect_error(Imp(list(D, D)), '2 <data> objects')
  expect_error(Imp(list(list(Stock = D), list(Stock = D))), 'several simulations')
  expect_error(Imp(methods::new('Data')), 'Convert')

  expect_error(Imp(list(Landings = Rows(L, NULL))), 'must be years')
  expect_error(Imp(list(Landings = Rows(L, Yr + 1))), 'not historical years.*2021')
  expect_error(Imp(list(Survey = list(Value = I, CV = Rows(I, Yr - 1)))), 'not historical years')
  expect_error(Imp(list(Landings = L, LandingsAtAge = Comp)), 'LandingsAtAge.*must be from')
  expect_error(Imp(list(Survey = list(Value = I, Obs = list(B = IndicesObs())))), 'Obs.*must be from')
  Late <- D
  Late@Years <- Yr + 100
  expect_error(Imp(Late, populate = TRUE), 'no historical years')

  OM <- Imp(list(Landings = L[1:5, , drop = FALSE], Survey = list(Value = I), SurveyAtAge = Comp))
  expect_equal(which(!is.na(OM@Data$Stock@Landings@Value[, 1])), 1:5, ignore_attr = TRUE)
  expect_equal(OM@Data$Stock@SurveyAtAge@Value, Comp, ignore_attr = TRUE)
  expect_identical(Imp(list(Stock = D))@Data$Stock, D)
})

test_that('ImportAssess stops for an assessment with more than one area', {
  x <- .JJMInputs()
  Dist <- array(c(0.3, 0.7), c(1, 2), dimnames = list(Sim = 1, Area = 1:2))
  Msg <- 'more than one area'

  y <- x
  y$Areas <- c('1', '2')
  expect_error(ImportAssess(y, silent = TRUE), Msg)

  y <- x
  y$Spatial <- list(Stock = list(UnfishedDist = Dist, ProbStaying = 0.9))
  expect_error(ImportAssess(y, silent = TRUE), Msg)
  y$Spatial <- list(Stock = Spatial(UnfishedDist = Dist, ProbStaying = 0.9))
  expect_error(ImportAssess(y, silent = TRUE), Msg)

  y <- x
  N <- y$Number[[1]]
  y$Number[[1]] <- abind::abind(N * 0.3, N * 0.7, along = 4)
  names(dimnames(y$Number[[1]])) <- c(names(dimnames(N)), 'Area')
  dimnames(y$Number[[1]])$Area <- 1:2
  expect_error(ImportAssess(y, silent = TRUE), Msg)
})

test_that('ImportAssess accepts an assessment that names its single area', {
  skip_on_cran()
  x <- .JJMInputs()
  OM <- ImportAssess(x, nSim = 2, pYear = 2, silent = TRUE)
  x$Areas <- 1L
  x$Spatial <- list(Stock = Spatial())
  N <- x$Number[[1]]
  x$Number[[1]] <- AddDimension(N, 'Area', 1)
  expect_equal(.OMSlots(ImportAssess(x, nSim = 2, pYear = 2, silent = TRUE)), .OMSlots(OM))
})

test_that('CompareImport compares F over all areas', {
  skip_on_cran()
  OM <- ImportAssess(.JJMInputs(), nSim = 2, pYear = 2, populate = FALSE, silent = TRUE)
  OM@Stock[[1]]@Spatial <- Spatial(UnfishedDist = 0.3, ProbStaying = 0.9, RelativeSize = 'EqualDensity')
  Hist <- CompareImport(OM, silent = TRUE)
  expect_equal(nArea(Hist), 2)
  expect_lt(Hist@Misc$Compare[[1]]$Summary[['F']], 1)
})

test_that('ImportAssess keeps each stock F with effort common to the stocks', {
  skip_on_cran()
  x <- .JJMInputs()
  Two <- function(el) list(Female = el[[1]], Male = el[[1]])
  y <- x
  y$Stocks <- c('Female', 'Male')
  for (nm in c('Ages', 'NaturalMortality', 'Weight', 'Maturity', 'Fecundity', 'SRR', 'Fleet', 'Number', 'Reported'))
    y[[nm]] <- Two(x[[nm]])
  y$Derived <- y$Original <- NULL
  y$Data <- NULL
  Years <- dimnames(x$Fleet[[1]]$F)$Year
  Scale <- seq(0.5, 1, length.out = length(Years))
  y$Fleet$Male$F <- sweep(x$Fleet[[1]]$F, 3, Scale, '*')

  OM <- ImportAssess(y, nSim = 2, pYear = 2, silent = TRUE, KeepAssessment = FALSE, populate = FALSE)
  ApicalF <- function(st, fl) apply(.AssessFleetElement(y$Fleet[[st]]$F, fl, y$Fleets), c(1, 3), max)
  for (fl in seq_along(y$Fleets)) {
    fF <- OM@Fleet$Female[[fl]]
    fM <- OM@Fleet$Male[[fl]]
    expect_equal(fF@Effort@Effort, fM@Effort@Effort)
    for (st in c('Female', 'Male')) {
      f <- OM@Fleet[[st]][[fl]]
      expect_equal(as.numeric(f@Effort@Effort * f@Catchability@Efficiency), as.numeric(ApicalF(st, fl)),
                   tolerance = 1e-10)
    }
  }
  Pop <- suppressMessages(PopulateOM(OM, silent = TRUE))
  expect_equal(Pop@Fleet$Female[[1]]@Effort@Effort, Pop@Fleet$Male[[1]]@Effort@Effort)
})

test_that('process error with a growing cohort keeps M >= 0 and the cohort returns to the assessment numbers', {
  nA <- 4
  nY <- 5
  M <- matrix(0.2, nA, nY)
  FAA <- array(0.1, c(nA, nY, 1))
  N <- matrix(0, nA, nY)
  N[, 1] <- 1000 * exp(-0.3 * (seq_len(nA) - 1))
  N[1, ] <- 1000
  for (y in 2:nY) N[2:nA, y] <- N[1:(nA - 1), y - 1] * exp(-0.3)
  N[2, 3] <- N[2, 3] * 1.5
  for (Plus in c(FALSE, TRUE)) {
    Assess <- list(NAA = N, FAA = FAA, MAA = M, PlusGroup = Plus)
    Out <- suppressMessages(.AssessApplyProcError(Assess, 'M'))
    expect_true(all(Out$MAA >= 0))
    expect_lt(Out$NAAOM[2, 3], N[2, 3])
    expect_equal(Out$NAAOM[3, 4], N[3, 4])
    expect_equal(Out$NAAOM[-2, 3], N[-2, 3])
  }
})
