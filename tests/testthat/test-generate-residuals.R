# GenResiduals: mean 1, log-scale SD and lag-1 AC for any truncation; truncation bounds the innovations

.Kurtosis <- function(x) {
  x <- as.vector(x)
  mean((x - mean(x))^4) / var(x)^2
}

.Lag1 <- function(L) mean(apply(L, 1, \(r) acf(r, plot = FALSE)$acf[2]))

test_that("generated residuals have mean 1 and the requested log SD and AC for any TruncSD", {
  nSim <- 2000
  nYear <- 40
  SD <- 0.3
  for (TruncSD in c(2, 3, Inf)) {
    for (AC in c(0, 0.6)) {
      set.seed(10)
      E <- GenResiduals(SD = rep(SD, nSim), AC = rep(AC, nSim), Years = seq_len(nYear),
                        TruncSD = TruncSD)
      L <- log(E)
      Label <- paste0("TruncSD ", TruncSD, ", AC ", AC)
      expect_equal(mean(E), 1, tolerance = 0.01, label = Label)
      expect_equal(sd(as.vector(L)), SD, tolerance = 0.02, label = Label)
      expect_equal(.Lag1(L), AC - (1 + 4 * AC) / nYear, tolerance = 0.03, label = Label)
    }
  }
})

test_that("TruncSD bounds the innovations and Inf gives normal tails", {
  nSim <- 2000
  nYear <- 40
  SD <- 0.3
  for (TruncSD in c(2, 3)) {
    set.seed(11)
    L <- log(GenResiduals(SD = rep(SD, nSim), AC = rep(0, nSim), Years = seq_len(nYear),
                          TruncSD = TruncSD))
    p <- .InnovationPars(SD, 0, TruncSD)
    expect_true(all(L >= p$lower - 1e-12 & L <= p$upper + 1e-12))
    expect_true(max(abs(L - p$mu)) > 0.95 * TruncSD * p$sigma)
  }

  set.seed(11)
  L <- log(GenResiduals(SD = rep(SD, nSim), AC = rep(0, nSim), Years = seq_len(nYear),
                        TruncSD = Inf))
  z <- (L - mean(L)) / sd(L)
  expect_equal(.Kurtosis(L), 3, tolerance = 0.05)
  expect_equal(mean(abs(z) > 3), 2 * pnorm(-3), tolerance = 0.3)
  expect_equal(.Kurtosis(log(GenResiduals(SD = rep(SD, nSim), AC = rep(0, nSim),
                                          Years = seq_len(nYear), TruncSD = 3))),
               2.83, tolerance = 0.03)
})

test_that("a zero SD gives residuals of 1", {
  E <- GenResiduals(SD = c(0, 0.3), AC = c(0, 0.5), Years = 1:5, TruncSD = Inf)
  expect_equal(as.numeric(E[1, ]), rep(1, 5))
  expect_true(all(E[2, ] != 1))
})

test_that("generated index errors use TruncSD, default 3", {
  expect_equal(IndicesObs()@TruncSD, 3)
  io <- methods::new("indicesobs")
  io@CV <- 0.3
  expect_equal(PopulateIndexObs(io, 2, 2001:2010, 2011:2015)@TruncSD, 3)

  nSim <- 500
  SD <- sdconv(1, 0.4)
  for (TruncSD in c(2, 3)) {
    set.seed(12)
    io <- PopulateIndexObs(IndicesObs(CV = 0.4, TruncSD = TruncSD), nSim, 1981:2020, 2021:2050)
    p <- .InnovationPars(SD, 0, TruncSD)
    expect_true(all(log(io@Error) >= p$lower - 1e-12 & log(io@Error) <= p$upper + 1e-12))
    expect_equal(mean(io@Error), 1, tolerance = 0.01)
  }

  set.seed(12)
  io <- PopulateIndexObs(IndicesObs(CV = 0.4, AC = 0.5, TruncSD = Inf), nSim, 1981:2020, 2021:2050)
  L <- log(io@Error)
  expect_equal(.Kurtosis(L), 3, tolerance = 0.06)
  expect_equal(sd(as.vector(L)), SD, tolerance = 0.03)
  expect_equal(mean(io@Error), 1, tolerance = 0.015)
})

test_that("TruncSD must be positive and may be Inf", {
  expect_error(IndicesObs(TruncSD = 0))
  expect_null(.InputProblems_indicesobs(IndicesObs(CV = 0.2, TruncSD = Inf)))
})
