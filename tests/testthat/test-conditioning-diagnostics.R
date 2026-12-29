# ConditioningTable(), PlotConditioning() and ConditioningReport() (R/conditioning-*.R, R/plot-conditioning.R)

skip_on_cran()

.BuildConditioningFixture <- function(UserBias = NULL) {
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 3
  OM@pYear <- 25
  FleetName <- FleetNames(OM)
  OM@Obs[[1]][[1]]@Landings@Bias <- UserBias

  set.seed(101)
  H0 <- Simulate(OM, control = SimControl(GenerateData = TRUE), silent = TRUE)
  HistYears <- Years(OM, 'Historical')
  HY <- as.character(HistYears)
  nY <- length(HY)
  mm <- function(v) matrix(v, ncol = 1, dimnames = list(Year = HistYears, Fleet = FleetName))

  set.seed(7)
  L  <- apply(H0@Landings, c('Sim', 'Year'), sum)[1, HY] * 0.5 * exp(rnorm(nY, -0.02, 0.2))
  E  <- H0@Effort[1, HY, 1] * 0.5 * exp(rnorm(nY, -0.02, 0.2))
  B  <- apply(H0@Biomass, c('Sim', 'Year'), sum)[1, HY]
  Ix <- B / mean(B) * exp(as.numeric(stats::arima.sim(list(ar = 0.5), nY, sd = 0.2)))
  Ix[seq_len(10)] <- NA

  Data(OM) <- Data(Name = 'Real', Years = HistYears,
                   Landings = CatchData(Name = FleetName, Units = 'Biomass', Value = mm(L)),
                   Effort   = EffortData(Name = FleetName, Value = mm(E)),
                   CPUE     = IndicesData(Name = FleetName, Value = mm(Ix)),
                   LandingsAtAge = H0@Data[[1]][[1]]@LandingsAtAge)
  Hist <- Simulate(OM, silent = TRUE)
  MSE  <- Project(Hist, 'CurrentEffort', silent = TRUE)
  list(Hist = Hist, MSE = MSE, Fleet = FleetName)
}

fx <- .BuildConditioningFixture()

.Num <- function(x) as.numeric(sub(' .*', '', x))

.Stat <- function(Tab, Type, Statistic, col = 'Value')
  Tab[Tab$Type == Type & Tab$Statistic == Statistic, col]

test_that("ConditioningTable reports the conditioned values of every series", {
  Tab <- ConditioningTable(fx$Hist)
  expect_setequal(unique(Tab$Type), c('Landings', 'Effort', 'CPUE', 'LandingsAtAge'))
  expect_false(any(c('Hist', 'Proj') %in% names(Tab)))

  o <- fx$Hist@OM@Obs[[1]][[1]]
  expect_equal(.Num(.Stat(Tab, 'Landings', 'Bias')), stats::median(o@Landings@Bias), tolerance = 1e-3)
  expect_equal(.Num(.Stat(Tab, 'CPUE', 'CV')), stats::median(o@CPUE@CV), tolerance = 0.01)
  expect_equal(.Stat(Tab, 'Landings', 'Bias', 'Source'), 'conditioned')
  expect_equal(.Stat(Tab, 'Landings', 'CV', 'Source'), 'user')
  expect_equal(.Stat(Tab, 'Effort', 'CV', 'Source'), 'conditioned')
  expect_equal(.Stat(Tab, 'Landings', 'AC', 'Source'), 'fixed')
  expect_equal(.Stat(Tab, 'CPUE', 'Beta', 'Source'), 'fixed')
  expect_match(.Stat(Tab, 'CPUE', 'q', 'Years'), '\\(10\\)')

  Sub <- ConditioningTable(fx$Hist, type = 'CPUE')
  expect_equal(unique(Sub$Type), 'CPUE')
  expect_error(ConditioningTable(fx$Hist, type = 'Catch'), 'not a data type')
})

test_that("historical realised statistics reproduce the conditioned values", {
  Tab <- ConditioningTable(fx$MSE)
  for (ty in c('Landings', 'Effort'))
    expect_equal(.Stat(Tab, ty, 'Bias', 'Hist'), .Stat(Tab, ty, 'Bias', 'Value'))
  expect_equal(.Num(.Stat(Tab, 'Effort', 'CV', 'Hist')), .Num(.Stat(Tab, 'Effort', 'CV', 'Value')), tolerance = 0.15)
  for (st in c('q', 'CV', 'AC'))
    expect_equal(.Stat(Tab, 'CPUE', st, 'Hist'), .Stat(Tab, 'CPUE', st, 'Value'))
})

test_that("projection residuals against the true OM values are the generated errors", {
  s <- .CondSeries(fx$MSE@OM)
  PO <- .CondProjObjects(fx$MSE)
  for (ty in c('Landings', 'Effort', 'CPUE')) {
    df <- .CondTSProj(fx$MSE, s[s$Type == ty, ], PO)
    expect_true(nrow(df) > 0)
    Err <- slot(fx$MSE@OM@Obs[[1]][[1]], ty)@Error
    Expected <- log(Err[cbind(df$Sim, match(as.character(df$Year), colnames(Err)))])
    expect_equal(df$Residual, Expected, tolerance = 1e-6, label = ty)
  }
})

test_that("projected data keep the conditioned scale and error", {
  Tab <- ConditioningTable(fx$MSE)
  expect_equal(.Num(.Stat(Tab, 'Landings', 'Bias', 'Proj')), .Num(.Stat(Tab, 'Landings', 'Bias')), tolerance = 0.15)
  expect_equal(.Num(.Stat(Tab, 'CPUE', 'q', 'Proj')), .Num(.Stat(Tab, 'CPUE', 'q')), tolerance = 0.2)
  expect_equal(.Num(.Stat(Tab, 'CPUE', 'CV', 'Proj')), .Num(.Stat(Tab, 'CPUE', 'CV')), tolerance = 0.4)
})

test_that("a user Bias is reported and shows as a change of scale", {
  User <- suppressWarnings(.BuildConditioningFixture(UserBias = 1))
  Tab  <- ConditioningTable(User$MSE, type = 'Landings')
  o    <- User$MSE@OM@Obs[[1]][[1]]@Landings
  expect_equal(.Stat(Tab, 'Landings', 'Bias', 'Source'), 'user')
  expect_equal(.Stat(Tab, 'Landings', 'Bias', 'Hist'), .SummarizeParam(o@Misc$ConditionedBias))
  expect_equal(.Num(.Stat(Tab, 'Landings', 'Bias', 'Proj')), .Num(.Stat(Tab, 'Landings', 'Bias')), tolerance = 0.1)
  expect_gt(.Num(.Stat(Tab, 'Landings', 'Bias', 'Proj')) / .Num(.Stat(Tab, 'Landings', 'Bias', 'Hist')), 1.5)
})

test_that("composition predictions recovered from Shift give the conditioned ESS", {
  s <- .CondSeries(fx$Hist@OM, type = 'LandingsAtAge')
  H <- .CondCompHist(fx$Hist, s)
  ESS <- .ArraySubsetYear(H$O@ESS, H$Years)
  expect_equal(unname(H$NHat), unname(ESS[seq_len(nrow(H$NHat)), , drop = FALSE]), tolerance = 1e-6)
  expect_equal(unname(rowSums(H$Pred[1, , ])), rep(1, length(H$Years)), tolerance = 1e-8)
  expect_equal(unname(rowSums(H$Exp[1, , ])), rep(1, length(H$Years)), tolerance = 1e-8)

  Pr <- .CondCompProj(fx$MSE, s, .CondProjObjects(fx$MSE))
  expect_true(all(Pr$NHat$NHat > 0))
  expect_true(all(Pr$NHat$SampleSize > 0))
})

test_that("a time-varying composition Shift is reported with its AC", {
  s  <- .CondSeries(fx$MSE@OM, type = 'LandingsAtAge')
  AR <- .CondShiftAR(fx$MSE@OM, s)
  expect_false(is.null(AR))
  Tab <- ConditioningTable(fx$MSE, type = 'LandingsAtAge')
  expect_equal(Tab$Statistic, c('SampleSize', 'ESS', 'Shift AC', 'Shift AC noise 95%'))
  expect_equal(.Stat(Tab, 'LandingsAtAge', 'Shift AC'), .SummarizeParam(AR$AC))
  expect_false(is.na(.Stat(Tab, 'LandingsAtAge', 'Shift AC', 'Hist')))
  expect_false(is.na(.Stat(Tab, 'LandingsAtAge', 'Shift AC', 'Proj')))
  Noise <- .Num(.Stat(Tab, 'LandingsAtAge', 'Shift AC noise 95%'))
  expect_gt(Noise, 0)
  expect_lt(Noise, 1)

  # scores of the generated data on the loading recover the generating scores
  Pr <- .CondCompProj(fx$MSE, s, .CondProjObjects(fx$MSE))
  P1 <- Pr$NHat[Pr$NHat$Sim == 1, ]
  expect_gt(stats::cor(P1$Score, AR$Scores[1, as.character(P1$Year)]), 0.5)

  expect_length(PlotConditioning(fx$Hist, type = 'LandingsAtAge')$patches$plots, 1)
  expect_length(PlotConditioning(fx$MSE, type = 'LandingsAtAge')$patches$plots, 2)
  Cap <- .CondCaptions(s, TRUE, 'CurrentEffort', 1)
  expect_match(Cap, '(c) Mean projected composition', fixed = TRUE)
})

test_that("PlotConditioning builds figures for hist and mse objects", {
  p <- PlotConditioning(fx$Hist, type = 'CPUE')
  expect_s3_class(p, 'patchwork')
  expect_length(p$patches$plots, 3)

  pl <- PlotConditioning(fx$MSE)
  expect_type(pl, 'list')
  expect_length(pl, 4)
  expect_length(pl[[1]]$patches$plots, 5)
  pdf(NULL)
  on.exit(grDevices::dev.off())
  for (x in pl) expect_no_warning(print(x))
  expect_error(PlotConditioning(fx$MSE, MP = 'Nope'), 'not a management procedure')
})

test_that("ConditioningReport writes an HTML report", {
  skip_if_not(rmarkdown::pandoc_available())
  f <- tempfile(fileext = '.html')
  on.exit(unlink(f))
  out <- ConditioningReport(fx$MSE, f, open = FALSE)
  expect_true(file.exists(f))
  Html <- paste(readLines(f, warn = FALSE), collapse = '')
  expect_match(Html, 'LandingsAtAge')
  expect_equal(lengths(regmatches(Html, gregexpr('<img[^>]*src="data:image/png;base64', Html))),
               nrow(.CondSeries(fx$MSE@OM)))
  expect_equal(.CondFigHeights(data.frame(Type = c('Landings', 'LandingsAtAge')), FALSE), c(7.6, 4.3))
})

test_that("effective sample sizes keep one row per simulation with a single year", {
  Obs <- matrix(c(0.2, 0.5, 0.3), 1)
  Exp <- array(c(0.25, 0.3, 0.45, 0.4, 0.3, 0.3), c(2, 1, 3))
  NHat <- .CondCompNHatSims(Obs, Exp, 100)
  expect_equal(dim(NHat), c(2, 1))
  expect_equal(NHat[2, 1], .CondNHat(Obs, matrix(Exp[2, , ], 1), 100))
})

test_that("composition bins carry the classes of the data and report captions match the figures", {
  s <- .CondSeries(fx$Hist@OM, type = 'LandingsAtAge')
  H <- .CondCompHist(fx$Hist, s)
  D <- .CondData(fx$Hist@OM, s)
  expect_equal(H$BinInfo$Class, format(.CompClasses(D, s$Fleet)[seq_len(nrow(H$BinInfo))], trim = TRUE))
  expect_null(.CondStockFacet(H$BinInfo))
  expect_s3_class(.CondStockFacet(data.frame(Element = c('Female', 'Male'), Class = c('1', '1'))), 'FacetWrap')

  Series <- .CondSeries(fx$MSE@OM)
  Cap <- .CondCaptions(Series, TRUE, 'CurrentEffort', 1)
  expect_length(Cap, nrow(Series))
  expect_false(any(grepl(';', Cap)))
  expect_match(Cap[Series$Type == 'Landings'], 'independent between years')
})
