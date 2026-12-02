skip_on_cran()

# HermOM with both sexes recruiting from female + male spawning production
# (a shared spawning population); male R0 is 30% of female R0
.shared_herm_om <- function(nYear = 150, R0Male = 1500, Efficiency = 0.05) {
  data(HermOM, envir = environment())
  om <- HermOM
  om@nSim  <- 2
  om@nYear <- nYear
  nm <- names(om@Stock)
  for (s in 1:2) {
    om@Stock[[s]]@SRR@SPFrom <- stats::setNames(c(1, 1), nm)
    om@Stock[[s]]@SRR@SD <- 0
    om@Stock[[s]]@Spatial <- new("spatial")
    om@Stock[[s]]@Depletion@Final <- numeric()
    for (f in seq_along(om@Fleet[[s]])) {
      om@Fleet[[s]][[f]]@Effort@Effort <- data.frame(Year = c(0, 1), Lower = c(1, 1),
                                                     Upper = c(1, 1), CV = c(0, 0))
      om@Fleet[[s]][[f]]@Catchability@Efficiency <- Efficiency
    }
  }
  om@Stock[[2]]@SRR@R0 <- R0Male
  om@Stock[[2]]@SRR@Pars <- list(h = 0.5)
  om@Stock[[2]]@SRR@Model <- om@Stock[[1]]@SRR@Model
  om
}

test_that("members of a shared spawning population share the first member's SRR and deviations", {
  om  <- PopulateOM(.shared_herm_om(nYear = 20), silent = TRUE)
  Src <- om@Stock[[1]]@SRR
  Dep <- om@Stock[[2]]@SRR
  for (sl in c("Pars", "SD", "AC", "RecDevInit", "RecDevHist", "RecDevProj"))
    expect_identical(slot(Dep, sl), slot(Src, sl), info = sl)
})

test_that("a shared spawning population recruits in R0 proportions and its equilibrium matches long-run dynamics", {
  hist <- suppressWarnings(Simulate(.shared_herm_om(), silent = TRUE,
                                    control = SimControl(MSYRefs = FALSE)))
  nY <- dim(hist@SBiomass)[3]
  R0 <- purrr::map_dbl(hist@OM@Stock, \(s) s@SRR@R0[1])
  RR <- purrr::map(1:2, \(st) apply(hist@Number[[st]][, 1, nY, , drop = FALSE], 1, sum) / R0[st])
  expect_equal(RR[[2]], RR[[1]], tolerance = 1e-6)

  LastYr <- max(floor(as.numeric(dimnames(hist@SBiomass)$Year)))
  Fg <- exp(seq(log(1e-3), log(1), length.out = 300))
  eq <- suppressWarnings(CalcEquilibrium(hist, apicalF = Fg, Years = LastYr))
  for (s in 1:2) {
    rr <- eq@RelRecruits[s, , 1, ]
    expect_equal(rr[2, ], rr[1, ], tolerance = 1e-8)
    ok <- rr[1, ] > 1e-6
    for (st in 1:2) {
      SBeq <- stats::splinefun(rr[1, ok], eq@SBiomass[s, st, 1, ok])(RR[[1]][s])
      expect_equal(SBeq, hist@SBiomass[s, st, nY], tolerance = 1e-3, info = paste(s, st))
    }
  }
})

test_that("members of a shared spawning population have the population SPR and reference points", {
  hist <- suppressWarnings(Simulate(.shared_herm_om(nYear = 20), silent = TRUE))
  yr <- max(floor(as.numeric(dimnames(hist@SBiomass)$Year)))
  pr <- CalcPerRecruit(hist, apicalF = c(1e-10, 0.1, 0.3), Years = yr)
  SPR <- .Aperm(pr@SPR, c("Sim", "Stock", "Year", "F"))
  expect_equal(SPR[, 2, , ], SPR[, 1, , ])
  expect_equal(as.numeric(SPR[, , , 1]), rep(1, length(SPR[, , , 1])), tolerance = 1e-6)

  # population SPR: both sexes' recruits, in R0 proportions, including production after sex change
  Cross <- pr@Misc$HermCross[[1]]
  R0 <- purrr::map_dbl(hist@OM@Stock, \(s) s@SRR@R0[1])
  Own <- \(arr, st) .Aperm(arr, c("Sim", "Stock", "Year", "F"))[1, st, 1, ]
  Num <- R0[1] * (Own(pr@SPRF, 1) + Own(Cross$SPRF, 2)) + R0[2] * Own(pr@SPRF, 2)
  expect_equal(unname(SPR[1, 1, 1, ]), unname(Num / Num[1]), tolerance = 1e-8)

  R <- hist@Reference
  expect_equal(R@MSY@SPRMSY[, 2, ], R@MSY@SPRMSY[, 1, ])
  for (sl in c("FCrash", "SPRcrash", "FMed")) {
    v <- slot(R, sl)
    v <- matrix(.Aperm(v, c("Stock", setdiff(names(dimnames(v)), "Stock"))), nrow = 2)
    expect_false(anyNA(v), info = sl)
    expect_equal(v[2, ], v[1, ], info = sl)
  }
})

test_that("the default HermOM (male recruiting from the female) keeps the female SPR", {
  data(HermOM, envir = environment())
  om <- HermOM
  om@nSim <- 1
  yr <- max(Years(om, "Hist"))
  pr <- suppressWarnings(CalcPerRecruit(om, apicalF = c(0.1, 0.3), Years = yr))
  SPR <- .Aperm(pr@SPR, c("Sim", "Stock", "Year", "F"))
  expect_equal(SPR[, 2, , ], SPR[, 1, , ])
})
