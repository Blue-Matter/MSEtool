# Multi-complex TAC solve when the complexes do not involve the same fleets:
# a complex that sets a TAC for some fleets only, and a fleet that does not
# catch one complex (CatchFrac 0). Each fleet stops at the complex that binds it.

.UnequalRun <- function(CatchFrac = NULL) {
  om <- MultiStockOM
  nSim(om)  <- 2
  pYear(om) <- 3
  om@maxF   <- 10
  if (!is.null(CatchFrac))
    om@CatchFrac <- stats::setNames(list(NULL, matrix(CatchFrac, 1, 2)), names(om@Stock))
  Hist <- Simulate(om, silent = TRUE)
  Cx   <- names(Hist@OM@Complexes)
  Fl   <- FleetNames(Hist)
  nH   <- dim(Hist@Effort)[2]
  TAC1 <- 0.5 * apply(Hist@Landings[, Hist@OM@Complexes[[1]], nH, , drop = FALSE], 4, sum) / nSim(Hist)

  Ref <- function(Data) if (identical(Data@Misc$StockName, Cx[1])) Advice(TAC = TAC1) else Advice()
  class(Ref) <- 'mp'
  R <- suppressMessages(Project(Hist, MPs = list(Ref = Ref), parallel = FALSE, silent = TRUE))
  D <- rbind(Landings(R, Extend = TRUE), Discards(R, Extend = TRUE))
  D <- D[D$Period == 'Projection' & D$Stock == Cx[2], ]
  D <- aggregate(Value ~ Sim + Year + Fleet, D, sum)
  C2Min <- tapply(D$Value, D$Fleet, min)[Fl]
  C2Max <- tapply(D$Value, D$Fleet, max)[Fl]

  # complex 2 chokes fleet 1; fleet 2 is not controlled by it, has room to spare, or gets a share of a scalar TAC
  Tight  <- 0.1 * C2Min[[1]]
  Part   <- function(Data) if (identical(Data@Misc$StockName, Cx[1])) Advice(TAC = TAC1) else Advice(TAC = c(Tight, NA))
  Spare  <- function(Data) if (identical(Data@Misc$StockName, Cx[1])) Advice(TAC = TAC1) else Advice(TAC = c(Tight, 10 * C2Max[[2]] + 1))
  Scalar <- function(Data) if (identical(Data@Misc$StockName, Cx[1])) Advice(TAC = TAC1) else Advice(TAC = Tight)
  class(Part) <- class(Spare) <- class(Scalar) <- 'mp'
  MSE <- suppressMessages(Project(Hist, MPs = list(Part = Part, Spare = Spare, Scalar = Scalar),
                                  parallel = FALSE, silent = TRUE))
  list(Hist = Hist, MSE = MSE, Cx = Cx, Fl = Fl)
}

for (CF in list(NULL, c(1, 0))) local({
  CF   <- CF
  Zero <- !is.null(CF)
  Lab  <- if (Zero) 'fleet 2 does not catch complex 2' else 'both fleets catch both complexes'

  test_that(paste0("choke with a fleet outside a complex's control (", Lab, ")"), {
    skip_on_cran()
    Run <- .UnequalRun(CF)
    MSE <- Run$MSE
    Cx  <- Run$Cx
    Fl  <- Run$Fl
    expect_length(MSE@Log$error, 0)
    expect_false(anyNA(MSE@Effort))

    Att <- TACAttainment(MSE)
    expect_true(all(Att$Catch <= Att$TAC * (1 + 1e-3) + 1e-8))
    expect_false(any(Att$MP == 'Part' & Att$Stock == Cx[2] & Att$Fleet == Fl[2]))

    for (mp in c('Part', 'Spare')) {
      A  <- Att[Att$MP == mp, ]
      F1 <- A[A$Fleet == Fl[1], ]
      F2 <- A[A$Fleet == Fl[2], ]
      expect_true(all(F1$Binding == Cx[2]), label = paste(mp, 'fleet 1 binding'))
      expect_true(all(F1$Attained[F1$Stock == Cx[2]] > 1 - 1e-3), label = paste(mp, 'fleet 1 choke TAC caught'))
      expect_true(all(F1$Limit[F1$Stock == Cx[1]] == 'Choke'), label = paste(mp, 'fleet 1 choked'))
      expect_true(all(F1$Attained[F1$Stock == Cx[1]] < 0.5), label = paste(mp, 'fleet 1 choked'))
      expect_true(all(F2$Binding == Cx[1]), label = paste(mp, 'fleet 2 binding'))
      expect_equal(F2$Attained[F2$Stock == Cx[1]], rep(1, sum(F2$Stock == Cx[1])), tolerance = 1e-3,
                   label = paste(mp, 'fleet 2 catches its TAC'))
    }
    S <- Att[Att$MP == 'Spare' & Att$Fleet == Fl[2] & Att$Stock == Cx[2], ]
    if (Zero) {
      expect_equal(nrow(S), 0)
    } else {
      expect_true(all(S$Limit == 'Choke'))
    }
  })

  if (Zero)
    test_that("a fleet with zero catchability for a complex catches none of it and is not shut down by its TAC", {
      skip_on_cran()
      Run  <- .UnequalRun(CF)
      Hist <- Run$Hist
      MSE  <- Run$MSE
      Cx   <- Run$Cx
      Fl   <- Run$Fl
      expect_true(all(Hist@OM@Fleet[[2]][[2]]@Catchability@Efficiency == 0))
      expect_equal(unname(Hist@OM@FleetAllocation[[2]][1, ]), c(1, 0))
      L <- Landings(MSE, Extend = TRUE)
      expect_true(all(L$Value[L$Stock == Cx[2] & L$Fleet == Fl[2]] == 0))
      A <- TACAttainment(MSE)
      A <- A[A$MP == 'Scalar', ]
      expect_false(any(A$Stock == Cx[2] & A$Fleet == Fl[2]))
      F2 <- A[A$Fleet == Fl[2] & A$Stock == Cx[1], ]
      expect_gt(nrow(F2), 0)
      expect_equal(F2$Attained, rep(1, nrow(F2)), tolerance = 1e-3)
    })
})
