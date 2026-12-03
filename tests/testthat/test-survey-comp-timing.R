test_that("survey compositions for a single year are decayed to the survey timing", {
  data(SingleStockOM, envir = environment())
  om <- UpdateObject(SingleStockOM)
  om@nSim <- 2
  om@pYear <- 2
  h0 <- Simulate(om, silent = TRUE)
  HY <- Years(om, "Historical")
  Obs <- apply(h0@Biomass[1, , , drop = FALSE], 3, sum)[as.character(HY)]
  om <- AddIndex(om, Obs, Name = "Timing", Timing = 0.5, Selectivity = "Biomass")
  Hist <- Simulate(om, silent = TRUE)
  Yr <- max(HY)

  for (type in c("CAA", "CAL")) {
    One <- expect_no_warning(.TrueSurveyComp(Hist, type, 1, "Timing", Yr, 1:2))
    Two <- .TrueSurveyComp(Hist, type, 1, "Timing", c(Yr - 1, Yr), 1:2)
    expect_equal(One[, , 1], Two[, , 2], tolerance = 1e-10, label = type)
    expect_true(sum(One) > 0)
  }

  Number <- Hist@Number[[1]][1, , as.character(Yr), , drop = FALSE] |> abind::adrop(1)
  TS <- match(as.character(Yr), dimnames(Hist@Number[[1]])$Year)
  Decayed <- .DecayNumbersToTiming(list(Number), Hist, 1, 1, TS, 0.5, seq_len(nArea(Hist)))[[1]]
  Z <- .TotalMortalityAtAge(Hist, 1, 1, TS, seq_len(nArea(Hist)))
  expect_equal(as.vector(Decayed), as.vector(Number * exp(-0.5 * as.vector(Z))))
})
