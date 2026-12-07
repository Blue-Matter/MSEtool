# Projection data follow the observation model conditioned on real data: synthetic real
# catch, effort and compositions are generated from sim 1 with known observation error,
# conditioned on, and projected. Projected data keep the historical scale and spread.

skip_on_cran()

.Gen <- list(Landings = list(Bias = 0.7, CV = 0.3),
             Effort   = list(Bias = 2,   CV = 0.2),
             Comp     = list(ESS = 60, n = 200))

# mean of per-sim values within 4 standard errors of `target`
.ExpectMeanNear <- function(x, target, label) {
  se <- sd(x) / sqrt(length(x))
  expect_true(abs(mean(x) - target) < 4 * se,
              label = sprintf("%s: mean %.4f, expected %.4f (4 SE = %.4f)",
                              label, mean(x), target, 4 * se))
}

.CachedFixture <- function(build) {
  cache <- NULL
  function() {
    if (is.null(cache)) cache <<- build()
    cache
  }
}

.LoadOM <- function(name, nSim, pYear) {
  e <- new.env()
  data(list = name, envir = e)
  om <- UpdateObject(e[[name]])
  om@nSim  <- nSim
  om@pYear <- pYear
  for (fl in seq_along(om@Obs[[1]])) {
    om@Obs[[1]][[fl]]@Landings      <- new('catchobs')
    om@Obs[[1]][[fl]]@Effort        <- new('effortobs')
    om@Obs[[1]][[fl]]@LandingsAtAge <- new('compobs')
  }
  om
}

.LogNormErr <- function(n, CV) {
  s <- sdconv(1, CV)
  exp(rnorm(n, -s^2 / 2, s))
}

# [Year x Age] counts of `n` fish drawn with expected `True * exp(Shift)` and effective sample size `ESS`
.SampleCounts <- function(True, Shift, ESS, n) {
  t(apply(True, 1, \(q) {
    if (!sum(q) > 0) return(rep(NA_real_, length(q)))
    w <- q * exp(Shift)
    .CompDraw(n, .CompConcentration(n, ESS), w / sum(w))
  }))
}

.CompGenShift <- function(nAge) seq(-0.5, 0.5, length.out = nAge)

# rows of `b` matching years `a`; seasonal year labels are rounded differently between objects
.MatchYear <- function(a, b) match(round(as.numeric(a), 3), round(as.numeric(b), 3))

.CompAges <- function(om) {
  Stocks <- if (is.list(om@Stock)) om@Stock else list(om@Stock)
  sort(unique(unlist(lapply(Stocks, \(st) st@Ages@Classes))))
}

# true catch-at-age of the first fleet [Year x Age], summed over areas and stocks on the age grid `Ages`
.TrueCAA <- function(List, Ages, s, Years, MP = NULL) {
  Out <- matrix(0, length(Years), length(Ages), dimnames = list(Year = Years, Age = Ages))
  for (arr in List) {
    dn  <- dimnames(arr)
    yr  <- .MatchYear(Years, dn$Year)
    sim <- min(s, dim(arr)[1])
    x <- if (is.null(MP)) arr[sim, , yr, 1, , drop = FALSE] else arr[sim, , yr, 1, , MP, drop = FALSE]
    x <- matrix(apply(x, c(3, 2), sum), length(Years))
    col <- vapply(as.numeric(dn$Age), \(a) which.min(abs(Ages - a)), integer(1))
    Out[, col] <- Out[, col] + x
  }
  Out
}

# synthetic real data of the first fleet from sim 1 of `om`
.RealData <- function(om, Comp = TRUE) {
  set.seed(1)
  H0 <- Simulate(om, silent = TRUE)
  HY <- Years(om, 'Historical')
  RN <- as.character(HY)
  fl <- FleetNames(om)[1]
  nY <- length(HY)
  TrueL <- apply(H0@Landings[1, , , 1, drop = FALSE], 'Year', sum)
  TrueE <- H0@Effort[1, , 1]
  set.seed(11)
  eL <- .LogNormErr(nY, .Gen$Landings$CV)
  eE <- .LogNormErr(nY, .Gen$Effort$CV)
  mm <- \(v) matrix(v, ncol = 1, dimnames = list(Year = RN, Fleet = fl))
  args <- list(Name = 'Real', Years = HY,
               Landings = CatchData(Name = fl, Units = 'Biomass', Value = mm(TrueL * .Gen$Landings$Bias * eL)),
               Effort   = EffortData(Name = fl, Value = mm(TrueE * .Gen$Effort$Bias * eE)))
  if (Comp) {
    Ages <- .CompAges(H0@OM)
    caa  <- .TrueCAA(H0@LandingsAtAge, Ages, 1, HY)
    cnt  <- .SampleCounts(caa, .CompGenShift(length(Ages)), .Gen$Comp$ESS, .Gen$Comp$n)
    args$LandingsAtAge <- CompData(Name = fl, Classes = Ages, Units = 'years',
                                   Value = array(cnt, c(nY, 1, length(Ages)),
                                                 list(Year = RN, Fleet = fl, Age = Ages)))
  }
  list(Data = do.call(Data, args), eL = eL[TrueL > 0], eE = eE[TrueE > 0], Fleet = fl, HY = HY)
}

.RunContinuity <- function(om, Comp = TRUE) {
  rd <- .RealData(om, Comp)
  om@Data <- list(rd$Data)
  set.seed(1)
  hist <- Simulate(om, silent = TRUE)
  set.seed(2)
  mse <- Project(hist, MPs = 'CurrentEffort', parallel = FALSE, silent = TRUE)
  list(hist = hist, mse = mse, rd = rd)
}

# [Sim, Year, Period, Obs, True] of the first fleet's landings or effort
.CatchSeries <- function(fx, type = c('Landings', 'Effort')) {
  type <- match.arg(type)
  hist <- fx$hist
  mse  <- fx$mse
  HY <- as.character(Years(hist, 'H'))
  PY <- as.character(Years(hist, 'P'))
  PPD <- Data(mse)[[1]]
  do.call(rbind, lapply(seq_along(PPD), \(s) {
    v   <- slot(PPD[[s]][[1]], type)@Value[, 1]
    yrs <- intersect(names(v)[is.finite(v)], c(HY, PY))
    True <- if (type == 'Landings') {
      c(apply(hist@Landings[s, , HY, 1, drop = FALSE], 'Year', sum),
        apply(mse@Landings[s, , PY, 1, 1, drop = FALSE], 'Year', sum))
    } else {
      c(hist@Effort[min(s, dim(hist@Effort)[1]), HY, 1],
        mse@Effort[min(s, dim(mse@Effort)[1]), PY, 1, 1])
    }
    data.frame(Sim = s, Year = yrs, Period = ifelse(yrs %in% HY, 'Historical', 'Projection'),
               Obs = unname(v[yrs]), True = unname(True[yrs]))
  }))
}

# scale and spread of projected landings/effort match the conditioned history
.ExpectCatchContinuity <- function(fx, type, ProjCV = NULL) {
  d   <- .CatchSeries(fx, type)
  d   <- d[d$Obs > 0 & d$True > 0, ]
  o   <- slot(Obs(fx$hist@OM)[[1]][[1]], type)
  nS  <- nSim(fx$hist)
  Bias <- .SimValues(o@Bias, nS)
  d$Resid <- log(d$Obs / d$True)
  Hist <- split(d$Resid[d$Period == 'Historical'], d$Sim[d$Period == 'Historical'])
  Proj <- split(d$Resid[d$Period == 'Projection'], d$Sim[d$Period == 'Projection'])
  SD   <- if (is.null(ProjCV)) vapply(Hist, sd, numeric(1)) else rep(sdconv(1, ProjCV), nS)
  expect_length(Proj, nS)
  expect_equal(vapply(seq_len(nS), \(s) mean(exp(Hist[[s]])) / Bias[s], numeric(1)), rep(1, nS),
               tolerance = 1e-6, label = paste(type, "historical scale"))
  .ExpectMeanNear(vapply(seq_len(nS), \(s) mean(exp(Proj[[s]])) / Bias[s], numeric(1)), 1,
                  paste(type, "projected scale / Bias"))
  .ExpectMeanNear(vapply(seq_len(nS), \(s) var(Proj[[s]]) / SD[s]^2, numeric(1)), 1,
                  paste(type, "projected / historical Var(log error)"))
  nP <- length(Proj[[1]])
  .ExpectMeanNear(vapply(Proj, \(r) acf(r, plot = FALSE)$acf[2], numeric(1)), -1 / nP,
                  paste(type, "projected lag-1 AC"))
  invisible(d)
}

# [Sim] projected compositions of the first fleet against the expected w = q * exp(Shift)
.CompProjection <- function(fx) {
  hist <- fx$hist
  mse  <- fx$mse
  PY   <- Years(hist, 'P')
  co   <- Obs(hist@OM)[[1]][[1]]@LandingsAtAge
  Ages <- .CompAges(hist@OM)
  PPD  <- Data(mse)[[1]]
  lapply(seq_along(PPD), \(s) {
    v   <- PPD[[s]][[1]]@LandingsAtAge@Value
    yi  <- .MatchYear(PY, dimnames(v)$Year)
    yrs <- PY[!is.na(yi)]
    Obs <- matrix(v[yi[!is.na(yi)], 1, ], length(yrs))
    q   <- .TrueCAA(mse@LandingsAtAge, Ages, s, yrs, MP = 1)
    ok  <- apply(Obs, 1, \(x) all(is.finite(x)) && sum(x) > 0) & rowSums(q) > 0
    Obs <- Obs[ok, , drop = FALSE]
    q   <- q[ok, , drop = FALSE]
    Sh  <- matrix(co@Shift[s, .MatchYear(yrs[ok], dimnames(co@Shift)$Year), ], nrow(q))
    w   <- q * exp(Sh)
    w   <- w / rowSums(w)
    n   <- rowSums(Obs)
    list(o = Obs / n, w = w, n = n, q = q, Shift = Sh,
         Target = min(co@ESS[s, .MatchYear(yrs[ok][1], colnames(co@ESS))] /
                        co@SampleSize[min(s, nrow(co@SampleSize)),
                                      .MatchYear(yrs[ok][1], colnames(co@SampleSize))], 1))
  })
}

# log ratio of summed observed to summed true proportions [Bin], and the realised
# ESS / sample size around the true proportions tilted by each year's conditioned Shift [Year x Bin]
.CompStats <- function(o, q, n, YearShift) {
  q <- q / rowSums(q)
  Shift <- log(colSums(o) / colSums(q))
  w <- q * exp(YearShift)
  w <- w / rowSums(w)
  list(Shift = Shift, Ratio = sum(rowSums(w * (1 - w)) / n) / sum((o - w)^2))
}

# [Sim] the same statistics of the last `nYear` calendar years with data and of the projection years
.CompPeriodStats <- function(fx, nYear = 10) {
  hist <- fx$hist
  Ages <- .CompAges(hist@OM)
  Real <- matrix(fx$rd$Data@LandingsAtAge@Value[, 1, ], length(fx$rd$HY))
  Tot  <- rowSums(Real)
  Rows <- which(is.finite(Tot) & Tot > 0)
  Cal  <- floor(fx$rd$HY[Rows] + 1e-6)
  Rows <- Rows[Cal %in% utils::tail(unique(Cal), nYear)]
  cp <- .CompProjection(fx)
  co <- Obs(hist@OM)[[1]][[1]]@LandingsAtAge
  lapply(seq_along(cp), \(s) {
    qH <- .TrueCAA(hist@LandingsAtAge, Ages, s, fx$rd$HY[Rows])
    ok <- rowSums(qH) > 0
    oH <- Real[Rows[ok], , drop = FALSE]
    nH <- rowSums(oH)
    ShH <- co@Shift[s, .MatchYear(fx$rd$HY[Rows[ok]], dimnames(co@Shift)$Year), ]
    list(Hist = .CompStats(oH / nH, qH[ok, , drop = FALSE], nH, matrix(ShH, sum(ok))),
         Proj = .CompStats(cp[[s]]$o, cp[[s]]$q, cp[[s]]$n, cp[[s]]$Shift))
  })
}

# conditioning recovers the generating Shift within its sampling error over the conditioning
# window, and the ESS / sample size ratio of the realised sample
.ExpectCompRecovery <- function(fx, nYear = 10) {
  co   <- Obs(fx$hist@OM)[[1]][[1]]@LandingsAtAge
  PY1  <- Years(fx$hist, 'P')[1]
  Gen  <- .CompGenShift(dim(co@Shift)[3])
  q    <- .TrueCAA(fx$hist@LandingsAtAge, .CompAges(fx$hist@OM), 1, fx$rd$HY)
  Real <- matrix(fx$rd$Data@LandingsAtAge@Value[, 1, ], length(fx$rd$HY))
  Rows <- which(is.finite(rowSums(Real)) & rowSums(Real) > 0 & rowSums(q) > 0)
  Cal  <- floor(fx$rd$HY[Rows] + 1e-6)
  Rows <- Rows[Cal %in% utils::tail(unique(Cal), nYear)]
  w <- q[Rows, , drop = FALSE] * exp(matrix(Gen, length(Rows), length(Gen), byrow = TRUE))
  w <- w / rowSums(w)
  o <- Real[Rows, , drop = FALSE] / rowSums(Real[Rows, , drop = FALSE])

  wbar <- colMeans(w)
  Core <- wbar > 0.03
  SE   <- sqrt((1 - wbar) / (wbar * .Gen$Comp$ESS * length(Rows)))
  Est  <- co@Misc$ShiftAR$Constant[1, ] %||% co@Shift[1, .MatchYear(PY1, dimnames(co@Shift)$Year), ]
  Err  <- (Est - Gen - stats::weighted.mean((Est - Gen)[Core], wbar[Core]))[Core]
  expect_true(all(abs(Err) < 4 * SE[Core]),
              label = sprintf("recovered Shift within 4 SE (max |error| / SE = %.2f)",
                              max(abs(Err) / SE[Core])))

  Realised <- sum(rowSums(w * (1 - w)) / .Gen$Comp$n) / sum((o - w)^2)
  Ratio <- co@ESS[1, .MatchYear(PY1, colnames(co@ESS))] /
    co@SampleSize[1, .MatchYear(PY1, colnames(co@SampleSize))]
  expect_true(Ratio / Realised > 1 / 1.6 && Ratio / Realised < 1.6,
              label = sprintf("conditioned / realised ESS ratio %.3f / %.3f", Ratio, Realised))
}

# projected compositions have the systematic Shift and realised ESS ratio of the recent history
.ExpectCompMatchesHistory <- function(fx) {
  ps <- .CompPeriodStats(fx)
  qbar <- colMeans(do.call(rbind, lapply(.CompProjection(fx), \(x) colMeans(x$w))))
  Core <- qbar > 0.03
  Diff <- colMeans(do.call(rbind, lapply(ps, \(x) x$Proj$Shift - x$Hist$Shift)))[Core]
  Diff <- Diff - mean(Diff)
  expect_lt(sqrt(mean(Diff^2)), 0.08, label = "RMS of projected - historical comp Shift")
  RatioRatio <- vapply(ps, \(x) x$Proj$Ratio / x$Hist$Ratio, numeric(1))
  Tol <- max(0.1, 4 * sd(RatioRatio) / sqrt(length(RatioRatio)))
  expect_lt(abs(mean(RatioRatio) - 1), Tol, label = "projected / historical comp ESS ratio")
}

# realised ESS / SampleSize of projected compositions matches the conditioned value, and
# their mean is the shifted prediction
.ExpectCompContinuity <- function(fx) {
  cp <- .CompProjection(fx)
  Realised <- vapply(cp, \(x) sum(rowSums(x$w * (1 - x$w)) / x$n) / sum((x$o - x$w)^2), numeric(1))
  Target   <- vapply(cp, \(x) x$Target, numeric(1))
  .ExpectMeanNear(Realised / Target, 1, "projected comp ESS ratio / conditioned")
  wbar <- colMeans(do.call(rbind, lapply(cp, \(x) colMeans(x$w))))
  for (b in which(wbar > 0.03)) {
    LogRatio <- vapply(cp, \(x) log(sum(x$o[, b]) / sum(x$w[, b])), numeric(1))
    .ExpectMeanNear(LogRatio, 0, paste("projected comp mean, bin", b))
  }
  invisible(cp)
}

# ---- annual single-stock OM ----

# a Theta below 1 must not reduce the conditioned ESS a second time
.SingleFixture <- .CachedFixture(\() {
  om <- .LoadOM('SingleStockOM', 50, 30)
  om@Obs[[1]][[1]]@LandingsAtAge <- CompObs(Theta = 0.5)
  .RunContinuity(om)
})

test_that("conditioning recovers the observation error of synthetic real catch and effort", {
  fx <- .SingleFixture()
  o  <- Obs(fx$hist@OM)[[1]][[1]]
  for (type in c('Landings', 'Effort')) {
    e <- if (type == 'Landings') fx$rd$eL else fx$rd$eE
    expect_equal(as.numeric(slot(o, type)@Bias[1]), .Gen[[type]]$Bias * mean(e), tolerance = 1e-6)
    expect_equal(sdconv(1, as.numeric(slot(o, type)@CV[1])), sd(log(e)), tolerance = 1e-6)
  }
})

test_that("projected catch and effort keep the conditioned scale and spread", {
  fx <- .SingleFixture()
  for (type in c('Landings', 'Effort'))
    .ExpectCatchContinuity(fx, type)
})

test_that("conditioning recovers the Shift and ESS of synthetic real compositions", {
  .ExpectCompRecovery(.SingleFixture())
})

test_that("a Theta not applied to the conditioned ESS is set to 1 and logged", {
  fx <- .SingleFixture()
  co <- Obs(fx$hist@OM)[[1]][[1]]@LandingsAtAge
  expect_true(all(co@Theta == 1))
  expect_true(all(co@Misc$UserTheta == 0.5))
  expect_true(any(grepl("Theta", unlist(fx$hist@Log$warning))))
})

test_that("projected compositions keep the conditioned Shift and effective sample size", {
  .ExpectCompContinuity(.SingleFixture())
})

test_that("projected compositions have the Shift and dispersion of the recent historical data", {
  .ExpectCompMatchesHistory(.SingleFixture())
})

# ---- user-supplied values override the conditioned spread only ----

.OverrideFixture <- .CachedFixture(\() {
  om  <- .LoadOM('SingleStockOM', 50, 30)
  rd <- .RealData(om)
  om@Data <- list(rd$Data)
  om@Obs[[1]][[1]]@Landings      <- CatchObs(CV = 0.1)
  om@Obs[[1]][[1]]@LandingsAtAge <- CompObs(ESS = 20)
  set.seed(1)
  hist <- Simulate(om, silent = TRUE)
  set.seed(2)
  list(hist = hist, mse = Project(hist, MPs = 'CurrentEffort', parallel = FALSE, silent = TRUE), rd = rd)
})

test_that("a user CV sets the projected spread of catch without changing its scale", {
  .ExpectCatchContinuity(.OverrideFixture(), 'Landings', ProjCV = 0.1)
})

test_that("a user ESS sets the projected spread of compositions without changing their mean", {
  fx <- .OverrideFixture()
  co <- Obs(fx$hist@OM)[[1]][[1]]@LandingsAtAge
  PY <- as.character(Years(fx$hist, 'P'))
  expect_true(all(co@ESS[, PY] == 20))
  .ExpectCompContinuity(fx)
})

# ---- multi-stock complex ----

.ComplexFixture <- .CachedFixture(\() .RunContinuity(.LoadOM('ComplexOM', 30, 30)))

test_that("projected catch and effort of a stock complex keep the conditioned scale and spread", {
  fx <- .ComplexFixture()
  for (type in c('Landings', 'Effort'))
    .ExpectCatchContinuity(fx, type)
})

test_that("compositions of a stock complex are conditioned and projected on the history's scale", {
  fx <- .ComplexFixture()
  .ExpectCompRecovery(fx)
  .ExpectCompContinuity(fx)
  .ExpectCompMatchesHistory(fx)
})

# ---- seasonal OM ----

.SeasonalFixture <- .CachedFixture(\() .RunContinuity(.LoadOM('SeasonalSpatialOM', 20, 5)))

test_that("projected catch and effort of a seasonal OM keep the conditioned scale and spread", {
  fx <- .SeasonalFixture()
  for (type in c('Landings', 'Effort'))
    .ExpectCatchContinuity(fx, type)
})

test_that("compositions of a seasonal OM are conditioned and projected on the history's scale", {
  fx <- .SeasonalFixture()
  .ExpectCompRecovery(fx)
  .ExpectCompContinuity(fx)
  .ExpectCompMatchesHistory(fx)
})
