# Single-area monthly OM with zero effort in every season of the 3rd year for
# all sims, and of the 6th year for sim 2 only, so the fallback is per (sim, year).
.SeasonalZeroEffortOM <- function() {
  stock <- SeasonalSpatialExStock
  stock@Spatial <- Spatial()
  om <- OM(nSim = 3, nYear = 10, pYear = 3, Seasons = 12, Stock = stock,
           Fleet = DomeExFleet, Obs = CommercialFleetObs, Imp = FullComplianceImp)
  om <- Populate(om, silent = TRUE)
  eff <- om@Fleet[[1]][[1]]@Effort@Effort
  yr  <- floor(as.numeric(dimnames(eff)$Year))
  eff[, yr == unique(yr)[3]] <- 0
  eff[2, yr == unique(yr)[6]] <- 0
  om@Fleet[[1]][[1]]@Effort@Effort <- eff
  om
}

test_that("CollapseSeasons() keeps at-age curves defined in years where every season has zero F", {
  skip_on_cran()
  om <- .SeasonalZeroEffortOM()
  src <- om@Fleet[[1]][[1]]
  HistYears <- unique(floor(as.numeric(dimnames(src@Effort@Effort)$Year)))
  zeroYear  <- as.character(HistYears[6])

  omc <- CollapseSeasons(om, silent = TRUE)
  fleet <- omc@Fleet[[1]][[1]]

  expect_true(all(apply(fleet@Selectivity@MeanAtAge, c('Sim', 'Year'), max) == 1))
  expect_true(all(apply(fleet@Retention@MeanAtAge, c('Sim', 'Year'), max) > 0))
  expect_true(all(fleet@WeightFleetSelected > 0))
  expect_true(all(fleet@WeightFleetRetained > 0))
  expect_equal(unname(fleet@Effort@Effort[, as.character(HistYears[3])]), c(0, 0, 0))
  expect_equal(unname(fleet@Effort@Effort[2, zeroYear]), 0)

  AgeMap <- .CollapseSeasonsAgeMap(om@Stock[[1]]@Ages, om@Seasons)
  qYear  <- floor(as.numeric(dimnames(src@Catchability@Efficiency)$Year)) == HistYears[6]
  q      <- src@Catchability@Efficiency[2, qYear]
  sel    <- src@Selectivity@MeanAtAge[2, , 1, 1]
  qSel   <- apply(AgeMap$PathIdx, 2, \(path) sum(q * sel[path]))
  expect_equal(unname(fleet@Selectivity@MeanAtAge[2, , zeroYear, 1]), qSel / max(qSel))

  set.seed(1)
  hist <- Simulate(omc, silent = TRUE)
  expect_true(all(apply(hist@OM@Fleet[[1]][[1]]@Selectivity@MeanAtAge, c('Sim', 'Year'), max) > 0))
  expect_no_error(
    Project(hist, MPs = "CurrentCatch", parallel = FALSE, silent = TRUE)
  )
})

test_that(".FillZeroYearWeights() fills only the (sim, year) blocks where weights sum to zero", {
  IndexMap <- list(Seasons = 2, SeasonalYears = c(2001, 2001.5, 2002, 2002.5),
                   AnnualYears = 2001:2002, YearBlock = c(1, 1, 2, 2))
  dn <- list(Sim = 1:2, Year = IndexMap$SeasonalYears)
  w    <- array(c(0, 3, 0, 0, 1, 0, 2, 0), c(2, 4), dn)
  fill <- array(5, c(2, 4), dn)

  expect_equal(.FillZeroYearWeights(w, IndexMap, fill),
               array(c(5, 3, 5, 0, 1, 5, 2, 5), c(2, 4), dn))
  expect_equal(.FillZeroYearWeights(w, IndexMap),
               array(c(1, 3, 1, 0, 1, 1, 2, 1), c(2, 4), dn))
})

test_that("CollapseSeasons() preserves the dead discards of the seasons", {
  skip_on_cran()
  om <- .SeasonalZeroEffortOM()
  SeasonalYears <- .CollapseSeasonsYearMap(om)$SeasonalYears
  Season  <- rep(1:12, length.out = length(SeasonalYears))
  PathIdx <- .CollapseSeasonsAgeMap(om@Stock[[1]]@Ages, om@Seasons)$PathIdx
  HistYears <- unique(floor(SeasonalYears))[1:10]

  # retention and discard mortality by season, for all ages
  SetFleet <- \(ret, disc) {
    fleet <- om@Fleet[[1]][[1]]
    fleet@Retention@MeanAtAge <- ExtendYears(fleet@Retention@MeanAtAge, Years = SeasonalYears)
    fleet@DiscardMortality@MeanAtAge <- ExtendYears(fleet@DiscardMortality@MeanAtAge, Years = SeasonalYears)
    for (ts in seq_along(SeasonalYears)) {
      fleet@Retention@MeanAtAge[, , ts, ] <- ret[Season[ts]]
      fleet@DiscardMortality@MeanAtAge[, , ts, ] <- disc[Season[ts]]
    }
    om@Fleet[[1]][[1]] <- fleet
    om
  }
  # at-age curve in effect in a year (time-invariant dimensions have length 1)
  AtAge <- \(x, sim, year) {
    yr <- findInterval(year + 1e-6, as.numeric(dimnames(x)$Year))
    x[min(sim, dim(x)[1]), , yr, 1]
  }
  # F of dead discards at age in each timestep of a year, [age, timestep]
  DeadDiscardF <- \(om, sim, year) {
    fleet <- om@Fleet[[1]][[1]]
    ts <- which(floor(as.numeric(dimnames(fleet@Effort@Effort)$Year)) == year)
    sapply(ts, \(t) {
      yr <- as.numeric(dimnames(fleet@Effort@Effort)$Year[t])
      fleet@Effort@Effort[sim, t] * fleet@Catchability@Efficiency[sim, t] *
        AtAge(fleet@Selectivity@MeanAtAge, sim, yr) *
        (1 - AtAge(fleet@Retention@MeanAtAge, sim, yr)) *
        AtAge(fleet@DiscardMortality@MeanAtAge, sim, yr)
    })
  }
  expect_dead_discards <- \(om, omc) {
    for (sim in 1:2) {
      seasonal <- DeadDiscardF(om, sim, HistYears[8])
      cohort   <- apply(PathIdx, 2, \(path) sum(seasonal[cbind(path, 1:12)]))
      expect_true(all(cohort > 0))
      expect_equal(unname(DeadDiscardF(omc, sim, HistYears[8])[, 1]), cohort)
    }
  }
  DiscMort <- \(omc) omc@Fleet[[1]][[1]]@DiscardMortality@MeanAtAge

  # discard mortality of 1 in every season
  om1 <- SetFleet(rep(0.5, 12), rep(1, 12))
  omc <- CollapseSeasons(om1, silent = TRUE)
  expect_equal(range(DiscMort(omc)), c(1, 1))
  expect_dead_discards(om1, omc)

  # seasons that differ in retention and discard mortality, with and without a value of 1
  for (disc in c(1, 0.8)) {
    omMix <- SetFleet(rep(c(0.8, 0), each = 6), rep(c(0.2, disc), each = 6))
    expect_dead_discards(omMix, CollapseSeasons(omMix, silent = TRUE))
  }

  # no discards: weighted by total F, so between the values of the seasons
  omRet <- SetFleet(rep(1, 12), rep(c(0.2, 0.4), each = 6))
  disc <- DiscMort(CollapseSeasons(omRet, silent = TRUE))
  expect_true(all(disc > 0.2 & disc < 0.4))

  # seasons with zero F do not affect the annual value
  omOff <- SetFleet(rep(0.5, 12), rep(c(0.2, 1), each = 6))
  isOff <- floor(SeasonalYears) == HistYears[8] & Season > 6
  omOff@Fleet[[1]][[1]]@Effort@Effort[, which(isOff)] <- 0
  disc <- DiscMort(CollapseSeasons(omOff, silent = TRUE))
  expect_equal(range(AtAge(disc, 1, HistYears[8])), c(0.2, 0.2))
})
