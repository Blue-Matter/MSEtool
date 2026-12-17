# Reference points when some at-age schedules vary by simulation and others do not

skip_on_cran()

.MixedOM <- function(OM, Vary, Scale = c(0.8, 1, 1.2)) {
  OM@nSim  <- 3
  OM@pYear <- 2
  OM <- Populate(OM, silent = TRUE)
  for (st in seq_along(OM@Stock)) {
    for (sl in c('NaturalMortality', 'Fecundity', 'Weight', 'Maturity')) {
      x <- slot(OM@Stock[[st]], sl)
      x@Pars  <- list()
      x@Model <- NULL
      Mean <- .ArraySubsetSim(x@MeanAtAge, 1)
      if (sl %in% Vary) {
        Mean   <- ExtendSims(Mean, 3)
        Mean[] <- Mean * Scale
      }
      x@MeanAtAge <- Mean
      slot(OM@Stock[[st]], sl) <- x
    }
  }
  OM
}

.ExpectSameAsSingleSims <- function(OM) {
  Hist <- Simulate(OM, silent = TRUE)
  for (sim in 1:3) {
    One <- Simulate(Subset(OM, Sims = sim), silent = TRUE)
    for (nm in c('FMSY', 'SBMSY', 'BMSY', 'SPRMSY', 'MSYLandings', 'F01', 'FMax', 'FSPR', 'FCrash', 'SPR0')) {
      InMSY <- methods::.hasSlot(Hist@Reference@MSY, nm)
      All   <- slot(if (InMSY) Hist@Reference@MSY else Hist@Reference, nm)
      Alone <- slot(if (InMSY) One@Reference@MSY else One@Reference, nm)
      if (is.null(All)) next
      expect_equal(as.vector(.ArraySubsetSim(All, sim)), as.vector(Alone),
                   tolerance = 1e-5, info = paste(nm, sim))
    }
  }
  invisible(Hist)
}

test_that("Herm reference points work with any schedule varying by simulation", {
  for (Vary in c('NaturalMortality', 'Fecundity', 'Weight', 'Maturity')) {
    Scale <- if (Vary == 'Maturity') c(0.8, 0.9, 1) else c(0.8, 1, 1.2)
    .ExpectSameAsSingleSims(.MixedOM(HermOM, Vary, Scale))
  }
})

test_that("multi-stock reference points match those of each simulation", {
  .ExpectSameAsSingleSims(.MixedOM(MultiStockOM, 'NaturalMortality'))
})

test_that("a Herm OM with fecundity varying by simulation can be projected", {
  Hist <- Simulate(.MixedOM(HermOM, 'Fecundity'), silent = TRUE)
  MSE  <- Project(Hist, MPs = 'refFMSY', silent = TRUE)
  expect_true(all(is.finite(MSE@Biomass)))
})

test_that("a complex that is the same in every simulation keeps its reference points", {
  OM <- .MixedOM(MultiStockOM, 'None')
  Hist <- Simulate(OM, silent = TRUE)
  expect_false(anyNA(Hist@Reference@MSY@MSYDiscards))

  Hist@OM@StockTargeting <- .SubsetSim(Hist@OM@StockTargeting, 1)
  for (st in 1:2) {
    Hist@OM@Stock[[st]] <- .SubsetSim(Hist@OM@Stock[[st]], 1)
    for (fl in seq_along(Hist@OM@Fleet[[st]]))
      Hist@OM@Fleet[[st]][[fl]] <- .SubsetSim(Hist@OM@Fleet[[st]][[fl]], 1)
  }
  M   <- ExtendSims(Hist@OM@Stock[[2]]@NaturalMortality@MeanAtAge, 3)
  M[] <- M * c(0.8, 1, 1.2)
  Hist@OM@Stock[[2]]@NaturalMortality@MeanAtAge <- M
  Hist@Reference@SPR0 <- NULL
  Hist@Unfished <- .SubsetSim(Hist@Unfished, 1)

  for (Fun in list(CalcMSY, CalcMSYCpp)) {
    MSY <- Fun(Hist, silent = TRUE)
    for (nm in c('FMSY', 'SBMSY', 'MSYLandings')) {
      Values <- ExtendSims(slot(MSY, nm), 3)
      expect_equal(as.vector(Values[, 1, 1]), rep(Values[1, 1, 1], 3), info = nm)
      expect_length(unique(Values[, 2, 1]), 3)
      expect_false(anyNA(Values))
    }
  }
})
