# Conditioning composition observation error on real LandingsAtAge/LandingsAtSize
# data (R/condition-obs-comp.R), then projecting with the conditioned Shift/ESS.

skip_on_cran()

# Sim-1 catch as [Year x Bin] counts; NAYears and zero-catch years left all-NA
.RealComp <- function(catch, bin, Classes, HistYears, FleetName, NAYears, n = 200) {
  dn   <- names(dimnames(catch))
  obs  <- apply(abind::asub(catch, 1, match('Sim', dn), drop = FALSE),
                match(c('Year', bin), dn), sum)
  comp <- array(round(obs / rowSums(obs) * n), dim = c(length(HistYears), 1, length(Classes)),
                dimnames = list(Year = HistYears, Fleet = FleetName, Class = Classes))
  comp[as.character(NAYears), , ] <- NA
  comp[!is.finite(apply(comp, 1, sum)) | apply(comp, 1, sum) == 0, , ] <- NA
  comp
}

.BuildConditionedComp <- function() {
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 3

  H0 <- Simulate(OM, silent = TRUE, control = SimControl(CalcCatchAtSize = TRUE))
  HistYears <- Years(OM, 'Historical')
  FleetName <- FleetNames(OM)
  NAYears   <- HistYears[c(1, 10, length(HistYears))]

  Ages <- as.numeric(dimnames(H0@LandingsAtAge[[1]])$Age)
  Lens <- as.numeric(dimnames(H0@LandingsAtSize[[1]][[1]])$Class)

  caa <- .RealComp(H0@LandingsAtAge[[1]][, , , 1, , drop = FALSE], 'Age', Ages,
                   HistYears, FleetName, NAYears)
  cal <- .RealComp(H0@LandingsAtSize[[1]][[1]], 'Class', Lens,
                   HistYears, FleetName, NAYears)

  Data(OM) <- Data(Name = 'Real', Years = HistYears,
                   LandingsAtAge  = CompData(Name = FleetName, Value = caa, Classes = Ages,
                                             Units = 'years'),
                   LandingsAtSize = CompData(Name = FleetName, Value = cal,
                                             Classes = setNames(list(Lens), FleetName),
                                             Units = 'cm'))

  Hist <- Simulate(OM, silent = TRUE)
  list(Hist = Hist, OM = OM, NAYears = NAYears, HistYears = HistYears,
       ProjYears = Years(OM, 'Projection'), nSim = nSim(OM))
}

built <- .BuildConditionedComp()

test_that("conditioned comp ESS, SampleSize and Shift span every year for all sims", {
  AllYears <- c(built$HistYears, built$ProjYears)
  for (type in c('LandingsAtAge', 'LandingsAtSize')) {
    co <- slot(Obs(built$Hist@OM)[[1]][[1]], type)

    expect_equal(unname(dim(co@ESS)), c(built$nSim, length(AllYears)))
    expect_true(all(is.finite(co@ESS)), label = paste(type, "ESS finite"))
    expect_true(all(co@ESS > 0), label = paste(type, "ESS positive"))
    ss  <- .SubsetYear(co@SampleSize, AllYears)[1, ]
    obs <- ss > 0
    expect_true(all(co@ESS[, obs] <= rep(ss[obs], each = built$nSim) + 1e-8))

    expect_equal(names(dimnames(co@Shift))[1:2], c('Sim', 'Year'))
    expect_equal(unname(dim(co@Shift)[1:2]), c(built$nSim, length(AllYears)))
    expect_true(all(is.finite(co@Shift[, as.character(built$ProjYears), ])))

    expect_true(all(co@SampleSize[, as.character(built$NAYears)] == 0))
    expect_true(all(co@SampleSize[, as.character(built$ProjYears)] > 0))
  }
})

test_that("a conditioned OM with zero SampleSize years simulates again", {
  Hist2 <- Simulate(built$Hist@OM, silent = TRUE)
  for (type in c('LandingsAtAge', 'LandingsAtSize')) {
    expect_equal(slot(Hist2@Data[[1]][[1]], type)@Value, slot(built$Hist@Data[[1]][[1]], type)@Value)
    expect_identical(slot(Obs(Hist2@OM)[[1]][[1]], type)@Shift,
                     slot(Obs(built$Hist@OM)[[1]][[1]], type)@Shift)
  }
  expect_s4_class(Project(Hist2, 'CurrentCatch', silent = TRUE), 'mse')
})

test_that("Project() generates comp data from conditioned LandingsAtAge/LandingsAtSize obs", {
  MSE <- Project(built$Hist, 'CurrentCatch', silent = TRUE)
  expect_s4_class(MSE, 'mse')

  PPD <- Data(MSE)[[1]]
  expect_length(PPD, built$nSim)
  for (type in c('LandingsAtAge', 'LandingsAtSize')) {
    ProjYr <- intersect(as.character(built$ProjYears),
                        dimnames(slot(PPD[[1]][[1]], type)@Value)$Year)
    expect_true(length(ProjYr) > 0)
    SampleSize <- slot(Obs(built$Hist@OM)[[1]][[1]], type)@SampleSize
    for (x in seq_len(built$nSim)) {
      ss  <- SampleSize[min(x, nrow(SampleSize)), ProjYr]
      val <- slot(PPD[[x]][[1]], type)@Value[ProjYr, 1, , drop = FALSE]
      expect_true(all(is.finite(val)), label = paste(type, "sim", x, "projected comps finite"))
      expect_equal(unname(apply(val, 1, sum)), unname(round(ss)))
    }
  }
})

test_that("a user-supplied comp Shift is kept for projection years when conditioning", {
  OM <- built$OM
  o  <- OM@Obs
  o[[1]][[1]]@LandingsAtAge@Shift <- 0.1
  o[[1]][[1]]@LandingsAtAge@Misc$UserSupplied <- NULL
  OM@Obs <- o

  Hist <- expect_no_error(Simulate(OM, silent = TRUE))
  sh   <- Obs(Hist@OM)[[1]][[1]]@LandingsAtAge@Shift
  expect_true(all(sh[, as.character(built$ProjYears), ] == 0.1))
  expect_s4_class(Project(Hist, 'CurrentCatch', silent = TRUE), 'mse')
})

# ---- statistical properties of the conditioned Shift and ESS ----

# [nYear x nBin] proportions drawn with expected p * exp(Shift) and effective sample size ESS
.DrawComps <- function(p, Shift, ESS, n) {
  w <- p * exp(Shift)
  w <- w / sum(w)
  t(vapply(seq_along(ESS), \(t) .CompDraw(n[t], .CompConcentration(n[t], ESS[t]), w) / n[t],
           numeric(length(p))))
}

.CompP     <- local({ p <- dnorm(1:12, 5, 2.5); p / sum(p) })
.CompShift <- seq(-0.5, 0.5, length.out = 12)
.CompCore  <- .CompP > 0.03
.Centre    <- function(x) x - mean(x[.CompCore])

test_that(".CompShiftESS recovers a systematic Shift and the ratio of ESS to sample size", {
  set.seed(1)
  nY <- 30
  n  <- rep(200, nY)
  Fits <- replicate(100, simplify = FALSE,
                    .CompShiftESS(.DrawComps(.CompP, .CompShift, rep(50, nY), n),
                                  matrix(.CompP, 12, nY), n, seq_len(nY)))
  Shift <- rowMeans(vapply(Fits, \(f) .Centre(f$Shift), numeric(12)))
  expect_lt(max(abs(Shift - .Centre(.CompShift))[.CompCore]), 0.05)
  expect_lt(abs(mean(vapply(Fits, \(f) f$Ratio, numeric(1))) - 50 / 200), 0.03)
})

test_that(".CompShiftESS weights years by their effective sample size", {
  set.seed(2)
  nY <- 30
  n  <- rep(200, nY)
  Err <- replicate(50, {
    o   <- .DrawComps(.CompP, .CompShift, c(rep(3, 20), rep(200, 10)), n)
    Fit <- .CompShiftESS(o, matrix(.CompP, 12, nY), n, seq_len(nY))
    Equal <- log(colSums(o)) - log(.CompP * nY)
    c(Weighted = sqrt(mean((.Centre(Fit$Shift) - .Centre(.CompShift))[.CompCore]^2)),
      Equal    = sqrt(mean((.Centre(Equal) - .Centre(.CompShift))[.CompCore]^2)))
  })
  expect_lt(mean(Err["Weighted", ]), 0.5 * mean(Err["Equal", ]))
})

test_that(".CompShiftESS uses only the years in the window", {
  set.seed(3)
  n  <- rep(200, 30)
  o  <- rbind(.DrawComps(.CompP, -.CompShift, rep(20, 20), n[1:20]),
              .DrawComps(.CompP, .CompShift, rep(100, 10), n[21:30]))
  Fit <- .CompShiftESS(o, matrix(.CompP, 12, 30), n, 21:30)
  expect_lt(max(abs(.Centre(Fit$Shift) - .Centre(.CompShift))[.CompCore]), 0.25)
  expect_gt(Fit$Ratio, 0.4)
  expect_lt(Fit$Ratio, 0.65)
})

test_that(".SampleComp() draws have the variance of a multinomial sample of Theta * ESS fish", {
  set.seed(4)
  x <- replicate(4000, .SampleComp(.CompP, 200, 100, 0.5, 0)) / 200
  Core <- .CompP > 0.05
  expect_equal(rowMeans(x)[Core], .CompP[Core], tolerance = 0.02)
  expect_equal(apply(x, 1, var)[Core], (.CompP * (1 - .CompP) / 50)[Core], tolerance = 0.1)
})

test_that("compositions sampled from the OM condition to a near-zero Shift and their sampling ESS", {
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 2
  OM@Obs[[1]][[1]]@LandingsAtAge <- new('compobs')
  set.seed(1)
  H0 <- Simulate(OM, silent = TRUE)
  HY <- Years(OM, 'Historical')
  FleetName <- FleetNames(OM)
  caa  <- apply(H0@LandingsAtAge[[1]][1, , , 1, , drop = FALSE], c(3, 2), sum)
  Ages <- as.numeric(colnames(caa))
  set.seed(5)
  cnt <- t(apply(caa, 1, \(p) if (sum(p) > 0) rmultinom(1, 200, p / sum(p)) else rep(NA, length(p))))
  Data(OM) <- Data(Name = 'Real', Years = HY,
                   LandingsAtAge = CompData(Name = FleetName, Classes = Ages, Units = 'years',
                                            Value = array(cnt, c(length(HY), 1, length(Ages)),
                                                          list(Year = HY, Fleet = FleetName, Age = Ages))))
  co <- Obs(Simulate(OM, silent = TRUE)@OM)[[1]][[1]]@LandingsAtAge
  PY <- as.character(Years(OM, 'Projection'))

  Const     <- co@Misc$ShiftAR$Constant[1, ]
  Last      <- caa[nrow(caa), ] / sum(caa[nrow(caa), ])
  Core      <- Last > 0.02
  LastResid <- log(cnt[nrow(cnt), ] / 200) - log(Last)
  expect_lt(sd(Const[Core]), 0.6 * sd(LastResid[Core]))
  expect_lt(co@Misc$ShiftAR$AC[1], 0.6)
  expect_gt(co@ESS[1, PY[1]], 150)
  expect_true(all(co@ESS[, PY] <= co@SampleSize[, PY] + 1e-8))
})

test_that("the conditioning window counts calendar years in a seasonal OM", {
  set.seed(6)
  Steps <- 2000 + seq(0, 20 * 12 - 1) / 12
  nT  <- length(Steps)
  n   <- 1000
  Late <- Steps >= max(floor(Steps))
  Counts <- t(vapply(seq_len(nT), \(t)
    as.numeric(rmultinom(1, n, prop.table(.CompP * exp(if (Late[t]) .CompShift else -.CompShift)))),
    numeric(12)))
  Pred <- array(rep(.CompP, nT), c(1, 12, nT))
  Bins <- as.character(1:12)
  Fit <- .ConditionCompUnit(new('compobs'), Counts, Pred, Steps, 2020, c(Steps, 2020),
                            Bins, 'Age', nSim = 1, RecentYears = 10, ShiftMode = 'constant')
  # 9 of the 10 calendar years in the window have the negative Shift
  expect_lt(cor(Fit@Shift[1, '2020', ], .CompShift), -0.9)
})

# ---- time-varying Shift ----

# counts of n fish per year from a population selected with a logistic curve whose L50 drifts as an
# AR(1) process; the prediction keeps the mean L50 [nSim x Bin x Year]
.DriftComps <- function(nY, rho = 0.8, sd = 0.5, n = 500, nSim = 1, seed = 1) {
  set.seed(seed)
  Bins <- 1:12
  Pop  <- dnorm(Bins, 6, 3)
  Prop <- function(L50) prop.table(Pop / (1 + exp(-(Bins - L50) / 0.8)))
  Drift  <- as.numeric(stats::arima.sim(list(ar = rho), nY, sd = sd))
  Counts <- t(vapply(Drift, \(x) as.numeric(stats::rmultinom(1, n, Prop(4 + x))), numeric(12)))
  list(Counts = Counts, Pred = array(rep(Prop(4), each = nSim), c(nSim, 12, nY)), Drift = Drift)
}

.FitDrift <- function(dc, ShiftMode = 'AR1', CompObs = new('compobs'), Key = 'test', nProj = 20) {
  nY <- nrow(dc$Counts)
  HY <- 1980 + seq_len(nY)
  PY <- max(HY) + seq_len(nProj)
  .ConditionCompUnit(CompObs, dc$Counts, dc$Pred, HY, PY, c(HY, PY), as.character(1:12), 'Age',
                     nSim = dim(dc$Pred)[1], ShiftMode = ShiftMode, Key = Key)
}

test_that("a drifting selectivity is conditioned as an AR(1) time-varying Shift", {
  dc  <- .DriftComps(60)
  Fit <- .FitDrift(dc)
  AR  <- Fit@Misc$ShiftAR
  HY  <- as.character(1980 + 1:60)
  PY  <- as.character(2040 + 1:20)
  expect_gt(stats::cor(AR$Scores[1, HY], dc$Drift), 0.9)
  expect_gt(AR$AC[1], 0.5)
  expect_lt(AR$AC[1], 0.95)

  # each year is the constant part plus its score times the loading
  Built <- outer(AR$Scores[1, c(HY, PY)], AR$Loading[1, ]) + rep(AR$Constant[1, ], each = 80)
  expect_equal(unname(Fit@Shift[1, c(HY, PY), ]), unname(Built), tolerance = 1e-10)
  expect_true(all(range(AR$Scores[1, PY]) >= min(AR$Scores[1, HY]) - 1e-10 &
                    range(AR$Scores[1, PY]) <= max(AR$Scores[1, HY]) + 1e-10))

  Const <- .FitDrift(dc, 'constant')
  expect_gt(mean(Fit@ESS[1, HY]), 1.2 * mean(Const@ESS[1, HY]))
  expect_gt(Fit@ESS[1, PY[1]], Const@ESS[1, PY[1]])
})

test_that("projected Shift scores continue the AR(1) process from the last historical score", {
  dc <- .DriftComps(60)
  Scores <- vapply(1:400, \(k) .FitDrift(dc, Key = k, nProj = 3)@Misc$ShiftAR$Scores[1, ], numeric(63))
  AR <- .FitDrift(dc, nProj = 3)@Misc$ShiftAR
  Last <- Scores[60, 1]
  expect_true(all(Scores[1:60, ] == Scores[1:60, 1]))
  expect_lt(abs(mean(Scores[61, ]) - AR$AC[1] * Last), 4 * AR$SD[1] / sqrt(400))
  expect_equal(stats::sd(Scores[61, ]), AR$SD[1] * sqrt(1 - AR$AC[1]^2), tolerance = 0.15)
})

test_that("a constant Shift is kept with CompShift = 'constant' or fewer than 10 years", {
  dc    <- .DriftComps(60)
  Const <- .FitDrift(dc, 'constant')
  expect_null(Const@Misc$ShiftAR)
  expect_true(all(apply(Const@Shift[1, , ], 2, \(x) length(unique(x)) == 1)))

  expect_equal(SimControl()$CompShift, 'AR1')
  expect_error(SimControl(CompShift = 'linear'), 'should be one of')

  Short <- .FitDrift(.DriftComps(9))
  expect_null(Short@Misc$ShiftAR)
  expect_true(all(apply(Short@Shift[1, , ], 2, \(x) length(unique(x)) == 1)))
})

test_that("a user Shift replaces the time-varying Shift in projection years", {
  co <- new('compobs')
  co@Shift <- 0.1
  co@Misc$UserSupplied <- 'Shift'
  Fit <- .FitDrift(.DriftComps(60), CompObs = co)
  PY  <- as.character(2040 + 1:20)
  expect_true(all(Fit@Shift[1, PY, ] == 0.1))
  expect_true(all(is.na(Fit@Misc$ShiftAR$Scores[1, PY])))
  expect_false(all(Fit@Shift[1, '1981', ] == Fit@Shift[1, '2000', ]))
})

test_that("time-varying Shift draws are keyed: reproducible and the same for any number of simulations", {
  One <- .FitDrift(.DriftComps(60))
  expect_identical(One@Shift, .FitDrift(.DriftComps(60))@Shift)
  Two <- .FitDrift(.DriftComps(60, nSim = 2))
  expect_equal(Two@Shift[1, , ], One@Shift[1, , ])
  expect_false(identical(.FitDrift(.DriftComps(60), Key = 'other')@Shift, One@Shift))
})

test_that("the time-varying Shift terms of a joint sample are split to each element's bins", {
  AR <- list(Constant = matrix(1:6, 1), Loading = matrix(7:12, 1), Center = matrix(13:18, 1),
             Weight = matrix(1, 1, 6),
             Scores = matrix(1:3, 1), AC = 0.5, SD = matrix(1, 1))
  Split <- .SplitShiftAR(AR, c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(Split$Loading, matrix(9:11, 1))
  expect_equal(Split$Constant, matrix(3:5, 1))
  expect_equal(Split$Scores, AR$Scores)
  expect_null(.SplitShiftAR(NULL, TRUE))
})

test_that("a conditioned ESS is not multiplied by Theta; a user ESS keeps it in projection years", {
  set.seed(7)
  Hist <- 2000:2019
  Proj <- 2020:2024
  Bins <- as.character(1:12)
  Counts <- t(vapply(Hist, \(t) as.numeric(rmultinom(1, 500, .CompP)), numeric(12)))
  Pred <- array(rep(.CompP, length(Hist)), c(2, 12, length(Hist)))
  Condition <- \(co) .ConditionCompUnit(PopulateCompObs(co, 2, Hist, Proj, Bins = 1:12),
                                        Counts, Pred, Hist, Proj, c(Hist, Proj), Bins, 'Age',
                                        nSim = 2, Label = "Test")

  expect_warning(Fit <- Condition(CompObs(Theta = 0.5)), "Theta")
  expect_true(all(Fit@Theta == 1))
  expect_equal(dim(Fit@Theta), c(2, length(c(Hist, Proj))))
  expect_true(all(Fit@Misc$UserTheta == 0.5))

  expect_warning(Fit <- Condition(CompObs(ESS = 40, Theta = 0.5)), "Theta")
  expect_true(all(Fit@Theta[, as.character(Hist)] == 1))
  expect_true(all(Fit@Theta[, as.character(Proj)] == 0.5))
  expect_true(all(Fit@ESS[, as.character(Proj)] == 40))

  expect_no_warning(Fit <- Condition(CompObs(ESS = 40)))
  expect_true(all(Fit@Theta == 1))
  expect_null(Fit@Misc$UserTheta)
})

# ---- compositions must be counts ----

.CompArray <- function(Totals, nBin = 4) {
  v <- outer(Totals, rep(1 / nBin, nBin))
  array(v, c(length(Totals), 1, nBin),
        list(Year = 2000 + seq_along(Totals), Fleet = 'F1', Class = seq_len(nBin)))
}

test_that("compositions supplied as proportions abort; mixed years warn; counts pass", {
  expect_error(.CheckCompCounts(.CompArray(c(1, 1, NA, 1)), "x"), "not proportions")
  expect_error(.CheckCompCounts(.CompArray(c(1, 1, -4)), "x"), "negative")
  expect_warning(.CheckCompCounts(.CompArray(c(200, 1, 150)), "x"), "2002")
  expect_no_condition(.CheckCompCounts(.CompArray(c(200.5, NA, 0, 37.25)), "x"))
})

test_that("Simulate() stops before conditioning when compositions are proportions", {
  OM <- built$OM
  caa <- OM@Data@LandingsAtAge@Value
  OM@Data@LandingsAtAge@Value <- sweep(caa, 1:2, apply(caa, 1:2, sum), '/')
  expect_error(Simulate(OM, silent = TRUE), "not proportions")
})
