# ImportCondition(): the inputs are kept and the estimates are replaced.
# The object is a stand-in for the output of SAMtool::Condition(), made from a simulated om.

.Conditioned <- function(nFit = 2, nSim = nFit) {
  Env <- new.env()
  Class <- setClass('conditioned', slots = c(Output = 'list', Fits = 'list', OM = 'ANY'), where = Env)

  OM <- SingleStockOM
  Spatial(OM) <- lapply(Stock(OM), \(x) Spatial())
  OM@nSim <- nSim
  OM@pYear <- 3
  OM@Name <- 'My OM'
  Hist <- suppressMessages(Simulate(OM, silent = TRUE))
  st <- StockNames(Hist@OM)
  fl <- FleetNames(Hist@OM)
  Year <- Years(Hist@OM, 'Historical')
  Pop <- Hist@OM@Stock[[1]]

  Sims <- seq_len(nFit)
  AtAge <- \(x) ExtendYears(ExtendSims(x, nSim), Year)[Sims, , seq_along(Year), drop = FALSE]
  N <- apply(Hist@Number[[1]], 1:3, sum)[Sims, , seq_along(Year), drop = FALSE]
  names(dimnames(N)) <- c('Sim', 'Age', 'Year')
  Sel <- AtAge(Pop@Maturity@MeanAtAge)
  Sel <- sweep(Sel, 1, apply(Sel, 1, max), '/')
  FMort <- 0.2 * Sel
  FMort <- array(FMort, c(dim(FMort), 1), c(dimnames(N), list(Fleet = fl)))

  # numbers-at-age that follow from the recruitment and the fishing mortality
  M <- AtAge(Pop@NaturalMortality@MeanAtAge)
  Rec <- N[, 1, , drop = FALSE]
  nAge <- dim(N)[2]
  Z <- M + 0.2 * Sel
  for (y in seq_along(Year)[-1]) {
    Alive <- N[, , y - 1] * exp(-Z[, , y - 1])
    dim(Alive) <- c(nFit, nAge)
    N[, -1, y] <- Alive[, -nAge]
    if (Pop@Ages@PlusGroup) N[, nAge, y] <- N[, nAge, y] + Alive[, nAge]
    N[, 1, y] <- Rec[, 1, y]
  }
  Take <- \(x) stats::setNames(list(x), st)
  Output <- list(
    Name = OM@Name, Framework = 'Condition', Years = Year, Stocks = st, Fleets = fl, Seasons = 1, Areas = '1',
    Units = list(Weight = 'kg', Fecundity = 'kg', Number = 1, Length = 'cm'),
    Ages = Take(Pop@Ages), NaturalMortality = Take(M), Weight = Take(AtAge(Pop@Weight@MeanAtAge)),
    Maturity = Take(AtAge(Pop@Maturity@MeanAtAge)), Fecundity = Take(AtAge(Pop@Fecundity@MeanAtAge)),
    SRR = Take(list(Model = Pop@SRR@Model, Pars = lapply(Pop@SRR@Pars, \(x) rep(x, length.out = nSim)[Sims]),
                    R0 = rep(1500, nFit), SD = rep(0.4, nFit), AC = rep(0, nFit), RecDevYears = Year)),
    Fleet = Take(list(F = FMort, Efficiency = matrix(0.2, nFit, 1, dimnames = list(Sim = Sims, Fleet = fl)), Selectivity = array(Sel, dim(FMort), dimnames(FMort)))),
    Number = Take(N),
    Misc = list(Estimated = Take(list(M = FALSE, h = FALSE, Shape = FALSE)))
  )
  list(x = Class(Output = Output, Fits = list(), OM = OM), Number = N, OM = PopulateOM(OM, silent = TRUE))
}

test_that('Import() replaces the estimates and keeps the other inputs', {
  skip_on_cran()
  Cond <- .Conditioned()
  expect_identical(.DetectFramework(Cond$x), 'Condition')
  OM <- Import(Cond$x, silent = TRUE)
  expect_s4_class(OM, 'om')
  expect_identical(c(OM@nSim, OM@pYear), c(2, 3))
  expect_identical(OM@Name, 'My OM')
  expect_equal(as.numeric(R0(OM@Stock[[1]]@SRR)[, 1]), c(1500, 1500))
  expect_lt(max(CompareImport(OM, silent = TRUE)@Misc$Compare[[1]]$Summary, na.rm = TRUE), 0.01)
  expect_null(OM@Stock[[1]]@Depletion@Final)
  for (i in c('Name', 'CommonName', 'Species', 'Ages', 'Length', 'Weight', 'NaturalMortality', 'Maturity', 'Fecundity', 'Spatial'))
    expect_equal(slot(OM@Stock[[1]], i), slot(Cond$OM@Stock[[1]], i), info = i, ignore_attr = TRUE)

  Hist <- suppressMessages(Simulate(OM, silent = TRUE))
  N <- apply(Hist@Number[[1]], 1:3, sum)[, , seq_len(dim(Cond$Number)[3])]
  for (s in 1:2)
    expect_equal(as.numeric(N[s, , ]), as.numeric(Cond$Number[s, , ]), tolerance = 1e-6)
  expect_equal(max(OM@Fleet[[1]][[1]]@Selectivity@MeanAtAge), 1)
})

test_that('the number of simulations cannot be larger than the number of fits', {
  skip_on_cran()
  Cond <- .Conditioned(nFit = 3)
  expect_error(Import(Cond$x, nSim = 4, silent = TRUE), class = 'MSEtool_import_error')
  OM <- Import(Cond$x, nSim = 2, silent = TRUE)
  expect_equal(nSim(OM), 2)
  expect_equal(dim(OM@Misc$Assessment$Number[[1]])[1], 2)
  expect_error(ImportCondition(list()), 'must be the object returned by')
})

test_that('biology that differs from the fit stops', {
  skip_on_cran()
  Cond <- .Conditioned()
  Cond$x@Output$Weight[[1]] <- 2 * Cond$x@Output$Weight[[1]]
  expect_error(Import(Cond$x, silent = TRUE), 'Weight-at-age')
})

test_that('a maximum effort is reported, as the units of effort are those of the fit', {
  skip_on_cran()
  Cond <- .Conditioned()
  Fleet <- Cond$x@OM@Fleet
  if (isS4(Fleet)) Maximum(Cond$x@OM@Fleet@Effort) <- 2 else Maximum(Cond$x@OM@Fleet[[1]][[1]]@Effort) <- 2
  expect_warning(OM <- Import(Cond$x, silent = TRUE), 'Maximum')
  expect_equal(max(OM@Fleet[[1]][[1]]@Effort@Maximum), 2)
  Effort <- OM@Fleet[[1]][[1]]@Effort@Effort
  expect_equal(as.numeric(Effort[1, length(Cond$x@Output$Years)]), 1)
})

test_that('the effective sample size of the fit is added to the observation model if it has none', {
  skip_on_cran()
  Cond <- .Conditioned()
  st <- Cond$x@Output$Stocks
  fl <- Cond$x@Output$Fleets
  Cond$x@Output$Misc$Complex <- stats::setNames(list(1), st)
  Cond$x@Output$Misc$ESS <- stats::setNames(list(list(LandingsAtSize = stats::setNames(60, fl), LandingsAtAge = stats::setNames(60, fl))), st)
  Before <- Cond$OM@Obs[[1]][[1]]
  expect_true(.UserSupplied(Before@LandingsAtAge, 'ESS'))
  After <- Import(Cond$x, silent = TRUE)@Obs[[1]][[1]]
  expect_true(all(After@LandingsAtSize@ESS == 60))
  expect_equal(After@LandingsAtAge@ESS, Before@LandingsAtAge@ESS)
})
