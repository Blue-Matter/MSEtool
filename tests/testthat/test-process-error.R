.PEOM <- function(nSim = 3, PE = NULL) {
  om <- OM(nSim = nSim, nYear = 20, pYear = 5, Stock = AlbacoreExStock, Fleet = AsympExFleet)
  if (!is.null(PE))
    ProcessError(om) <- PE
  om
}

# total numbers-at-age in time step y + 1 predicted from y, with the deviations
.PEPredict <- function(Hist, NDev, s, y) {
  N <- Hist@Number[[1]]
  M <- Hist@OM@Stock[[1]]@NaturalMortality@MeanAtAge
  F <- Hist@FDeadArea[[1]]
  nA <- dim(N)[2]
  Z <- M[min(s, dim(M)[1]), , min(y, dim(M)[3])]
  Surv <- vapply(seq_len(dim(N)[4]), \(ar) N[s, , y, ar] * exp(-(Z + apply(F[s, , y, , ar, drop = FALSE], 2, sum))),
                 numeric(nA))
  Pred <- c(NA, rowSums(Surv)[-nA])
  Pred[nA] <- Pred[nA] + sum(Surv[nA, ])
  list(Pred = Pred * NDev[min(s, dim(NDev)[1]), , y + 1], N = rowSums(N[s, , y + 1, ]))
}

test_that('an empty ProcessError object adds no deviations', {
  skip_on_cran()
  om <- Populate(.PEOM(), silent = TRUE)
  PE <- om@Stock[[1]]@ProcessError
  expect_s4_class(PE, 'processerror')
  expect_null(PE@NDevHist)
  expect_null(PE@NDevProj)
  expect_null(.PrepNDev(om@Stock, max(Years(om, 'H'))))
})

test_that('numbers-at-age deviations are applied after survival and before movement', {
  skip_on_cran()
  Hist <- Simulate(.PEOM(PE = ProcessError(SD = 0.3, AC = 0.5)), silent = TRUE)
  PE <- ProcessError(Hist)[[1]]
  expect_identical(dimnames(PE@SD), list(Sim = '1', Age = as.character(Hist@OM@Stock[[1]]@Ages@Classes)))
  expect_true(all(PE@NDevHist[, 1, ] == 1))
  expect_gt(stats::sd(log(PE@NDevHist[, -1, -1])), 0.1)
  expect_gt(dim(Hist@Number[[1]])[4], 1)
  for (y in c(2, 10, 19)) {
    P <- .PEPredict(Hist, PE@NDevHist, 2, y)
    expect_equal(unname(P$N[-1]), unname(P$Pred[-1]), tolerance = 1e-12)
  }

  MSE <- Project(Hist, MPs = 'refFCurr', silent = TRUE)
  expect_true(all(is.finite(SBiomass(MSE)$Value)))
})

test_that('generated deviations are reproducible by simulation and continue supplied deviations', {
  skip_on_cran()
  Ages <- Ages(5)
  Pop <- function(PE, nSim) PopulateProcessError(PE, Ages = Ages, CurrentYear = 2010, Years = 2001:2015,
                                                 nSim = nSim, seed = 7)
  P2 <- Pop(ProcessError(SD = 0.2, AC = 0.4), 2)
  P4 <- Pop(ProcessError(SD = 0.2, AC = 0.4), 4)
  expect_equal(P2@NDevHist, P4@NDevHist[1:2, , , drop = FALSE], ignore_attr = TRUE)
  expect_equal(P2@NDevProj, P4@NDevProj[1:2, , , drop = FALSE], ignore_attr = TRUE)
  expect_true(all(P4@NDevProj[, 1, ] == 1))

  Hist <- P4@NDevHist[1, , , drop = FALSE]
  P <- Pop(ProcessError(NDevHist = Hist), 4)
  expect_equal(P@NDevHist, Hist, ignore_attr = TRUE)
  LogDev <- log(Hist[1, 3, -1])
  expect_equal(as.numeric(P@SD[1, 3]), stats::sd(LogDev))
  expect_equal(dim(P@NDevProj), c(4, 6, 5))

  P0 <- Pop(ProcessError(SD = 0, NDevHist = Hist), 4)
  expect_true(all(P0@NDevProj == 1))
  expect_null(Pop(ProcessError(SD = 0), 4)@NDevHist)
})

test_that('seasonal deviations are generated once per calendar year', {
  skip_on_cran()
  Years <- seq(2001, 2010.75, by = 0.25)
  P <- PopulateProcessError(ProcessError(SD = 0.3), Ages = Ages(5), CurrentYear = 2008,
                            Years = Years, nSim = 2, seed = 1)
  Later <- duplicated(floor(as.numeric(dimnames(P@NDevHist)$Year)))
  expect_true(all(P@NDevHist[, -1, Later] == 1))
  expect_true(all(P@NDevHist[, -1, !Later] != 1))
})

test_that('ProcessError accessors work on stocks, OMs and simulated objects', {
  skip_on_cran()
  om <- .PEOM()
  PE <- ProcessError(SD = 0.2)
  ProcessError(om) <- PE
  expect_identical(ProcessError(om)[[1]], PE)
  expect_identical(ProcessError(om@Stock[[1]]), PE)
  SD(PE) <- 0.3
  expect_equal(SD(PE), 0.3)
  NDevHist(PE) <- array(1, c(1, 21, 20))
  expect_equal(dim(NDevHist(PE)), c(1, 21, 20))
  expect_null(NDevProj(PE))
  expect_error(NDevHist(om), 'processerror')

  Hist <- Simulate(om, silent = TRUE)
  expect_s4_class(ProcessError(Hist)[[1]], 'processerror')
  expect_error(ProcessError(Hist) <- PE)
  expect_error(ProcessError(Stock = 1))
})

test_that('editing SD after population regenerates the deviations', {
  skip_on_cran()
  om <- Populate(.PEOM(PE = ProcessError(SD = 0.3)), silent = TRUE)
  PE <- ProcessError(om)[[1]]
  expect_false(is.null(PE@NDevProj))
  SD(PE) <- 0
  ProcessError(om) <- PE
  om <- Populate(om, silent = TRUE)
  expect_null(ProcessError(om)[[1]]@NDevHist)
})

test_that('dynamic unfished numbers include the deviations and sims subset', {
  skip_on_cran()
  H0 <- Simulate(.PEOM(), silent = TRUE)
  H1 <- Simulate(.PEOM(PE = ProcessError(SD = 0.3)), silent = TRUE)
  U0 <- H0@Unfished@Dynamic@Number[[1]]
  U1 <- H1@Unfished@Dynamic@Number[[1]]
  expect_false(isTRUE(all.equal(U0, U1)))

  Sub <- Subset(H1, Sims = 2:3)
  expect_equal(ProcessError(Sub)[[1]]@NDevHist, ProcessError(H1)[[1]]@NDevHist[2:3, , , drop = FALSE],
               ignore_attr = TRUE)
})

test_that('Backtest moves the realised deviations into the projection', {
  skip_on_cran()
  Hist <- Simulate(.PEOM(PE = ProcessError(SD = 0.3)), silent = TRUE)
  CY <- max(Years(Hist, 'H')) - 2
  BT <- Backtest(Hist, CY)
  PE0 <- ProcessError(Hist)[[1]]
  PE1 <- ProcessError(BT)[[1]]
  expect_equal(max(as.numeric(dimnames(PE1@NDevHist)$Year)), CY)
  Moved <- as.character(CY + 1:2)
  expect_equal(PE1@NDevProj[, , Moved], PE0@NDevHist[, , Moved])
})
