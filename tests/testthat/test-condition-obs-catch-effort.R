# Conditioning catch/effort observation Bias on real data (R/condition-obs-catch.R,
# R/condition-obs-effort.R) and its use when generating projection data.

skip_on_cran()

.BuildConditionedCatchEffort <- function(scale = 0.5) {
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 3
  OM@Obs[[1]][[1]]@Landings@Bias <- NULL
  OM@Obs[[1]][[1]]@Landings@CV   <- NULL

  set.seed(101)
  H0 <- Simulate(OM, silent = TRUE)
  HistYears <- Years(OM, 'Historical')
  FleetName <- FleetNames(OM)
  HY <- as.character(HistYears)

  L <- apply(H0@Landings, c('Sim', 'Year'), sum)[1, HY] * scale
  E <- H0@Effort[1, HY, 1] * scale
  mm <- function(v) matrix(v, ncol = 1, dimnames = list(Year = HistYears, Fleet = FleetName))

  Data(OM) <- Data(Name = 'Real', Years = HistYears,
                   Landings = CatchData(Name = FleetName, Units = 'Biomass', Value = mm(L)),
                   Effort   = EffortData(Name = FleetName, Value = mm(E)))

  Hist <- Simulate(OM, silent = TRUE)
  list(Hist = Hist, HY = HY, L = L, E = E, ProjYears = as.character(Years(OM, 'Projection')))
}

built <- .BuildConditionedCatchEffort()

.MeanRatio <- function(num, den) {
  r <- num / den
  r[!is.finite(r) | r < 0.001] <- NA
  rowMeans(r, na.rm = TRUE)
}

test_that("conditioned catch and effort Bias is observed / simulated", {
  Hist <- built$Hist
  nSim <- 3
  o <- Obs(Hist@OM)[[1]][[1]]

  SimL <- apply(Hist@Landings, c('Sim', 'Year'), sum)[, built$HY]
  ExpL <- .MeanRatio(matrix(built$L, nSim, length(built$HY), byrow = TRUE), SimL)
  expect_equal(as.numeric(o@Landings@Bias), unname(ExpL), tolerance = 1e-6)
  expect_equal(as.numeric(o@Landings@Bias)[1], 0.5, tolerance = 1e-6)

  SimE <- Hist@Effort[, built$HY, 1]
  ExpE <- .MeanRatio(matrix(built$E, nSim, length(built$HY), byrow = TRUE), SimE)
  expect_equal(as.numeric(o@Effort@Bias), unname(ExpE), tolerance = 1e-6)
  expect_equal(as.numeric(o@Effort@Bias)[1], 0.5, tolerance = 1e-6)
})

test_that("projected catch and effort data are scaled by the conditioned Bias", {
  MSE <- Project(built$Hist, 'CurrentCatch', silent = TRUE)
  PPD <- Data(MSE)[[1]]
  o <- Obs(built$Hist@OM)[[1]][[1]]

  TrueL <- apply(MSE@Landings, c('Sim', 'Year', 'MP'), sum)
  for (x in seq_along(PPD)) {
    vl <- PPD[[x]][[1]]@Landings@Value
    ve <- PPD[[x]][[1]]@Effort@Value
    py <- head(intersect(built$ProjYears, rownames(vl)), -1)
    expect_true(length(py) > 0)

    ErrL <- o@Landings@Error[x, py]
    ErrE <- o@Effort@Error[x, py]
    expect_equal(unname(vl[py, 1]),
                 unname(TrueL[x, py, 1] * o@Landings@Bias[x] * ErrL), tolerance = 1e-6)
    expect_equal(unname(ve[py, 1]),
                 unname(MSE@Effort[x, py, 1, 1] * o@Effort@Bias[x] * ErrE), tolerance = 1e-6)
  }
})

.CatchEffortBase <- function() {
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 3
  OM@Obs[[1]][[1]]@Landings@Bias <- NULL
  set.seed(101)
  H0 <- Simulate(OM, silent = TRUE)
  HistYears <- Years(OM, 'Historical')
  HY <- as.character(HistYears)
  list(OM = OM, HistYears = HistYears, FleetName = FleetNames(OM),
       L = apply(H0@Landings, c('Sim', 'Year'), sum)[1, HY] * 0.5,
       E = H0@Effort[1, HY, 1] * 0.5)
}

base <- .CatchEffortBase()

.WithData <- function(RowYears, DataYears = base$HistYears, ObsYears = NULL) {
  OM <- base$OM
  RY <- as.character(RowYears)
  mm <- function(v) matrix(v[RY], ncol = 1, dimnames = list(Year = RowYears, Fleet = base$FleetName))
  if (!is.null(ObsYears)) {
    OM@Obs[[1]][[1]]@Landings@Years <- ObsYears
    OM@Obs[[1]][[1]]@Effort@Years   <- ObsYears
  }
  args <- list(Name = 'Real',
               Landings = CatchData(Name = base$FleetName, Units = 'Biomass', Value = mm(base$L)),
               Effort   = EffortData(Name = base$FleetName, Value = mm(base$E)))
  args$Years <- DataYears
  Data(OM) <- do.call(Data, args)
  OM
}

test_that("Data without Years, or with rows outside Data@Years, is rejected", {
  expect_error(Simulate(.WithData(base$HistYears, DataYears = NULL), silent = TRUE),
               "Years.*not set")
  expect_error(Simulate(.WithData(base$HistYears, DataYears = tail(base$HistYears, 10)), silent = TRUE),
               "not in")
})

test_that("years without data rows are not imputed when conditioning catch and effort", {
  HistYears <- base$HistYears
  for (RowYears in list(head(HistYears, 10), tail(HistYears, 10))) {
    Hist <- Simulate(.WithData(RowYears), silent = TRUE)
    o <- Obs(Hist@OM)[[1]][[1]]
    for (sl in c('Landings', 'Effort')) {
      co  <- slot(o, sl)
      obs <- if (sl == 'Landings') base$L else base$E
      CondYears <- RowYears[obs[as.character(RowYears)] > 0]
      expect_equal(as.numeric(co@Years), as.numeric(CondYears))
      expect_equal(as.numeric(co@Bias)[1], 0.5, tolerance = 1e-6)
      expect_equal(colnames(co@Error), as.character(c(HistYears, Years(Hist, 'Projection'))))
      NoData <- as.character(setdiff(HistYears, RowYears))
      expect_true(all(is.na(co@Error[, NoData])))
    }
  }
})

test_that("Obs@Years restricts Bias to those years and Error spans all historical years", {
  HistYears <- base$HistYears
  ObsYears  <- tail(HistYears, 10)
  Hist <- Simulate(.WithData(HistYears, ObsYears = ObsYears), silent = TRUE)
  o  <- Obs(Hist@OM)[[1]][[1]]
  OY <- as.character(ObsYears)

  SimL <- apply(Hist@Landings, c('Sim', 'Year'), sum)[, OY]
  expect_equal(as.numeric(o@Landings@Bias),
               unname(.MeanRatio(matrix(base$L[OY], 3, 10, byrow = TRUE), SimL)), tolerance = 1e-6)
  SimE <- Hist@Effort[, OY, 1]
  expect_equal(as.numeric(o@Effort@Bias),
               unname(.MeanRatio(matrix(base$E[OY], 3, 10, byrow = TRUE), SimE)), tolerance = 1e-6)

  for (co in list(o@Landings, o@Effort)) {
    expect_equal(as.numeric(co@Years), as.numeric(ObsYears))
    expect_true(all(as.character(HistYears) %in% colnames(co@Error)))
  }
})

test_that("OM data rows are matched to projection years by calendar year", {
  DY <- 2017:2029
  d  <- Data(Years = DY, Landings = CatchData(Name = "F1", Value = matrix(seq_along(DY), ncol = 1,
                                              dimnames = list(Year = DY, Fleet = "F1"))))
  expect_equal(.OMDataRow(d, "Landings", 2027), 11L)
  expect_true(is.na(.OMDataRow(d, "Landings", 2016)))
  expect_true(is.na(.OMDataRow(d, "Landings", 2027, "CV")))
  expect_true(is.na(.OMDataRow(NULL, "Landings", 2027)))
})

test_that("real catch and effort supplied for projection years are used when Data@Years starts late", {
  HistYears <- base$HistYears
  PY <- head(Years(base$OM, 'Projection'), 3)
  DY <- c(tail(HistYears, 10), PY)
  OM <- base$OM
  L  <- c(base$L[as.character(tail(HistYears, 10))], 111, 222, 333)
  E  <- c(base$E[as.character(tail(HistYears, 10))], 0.11, 0.22, 0.33)
  mm <- function(v) matrix(v, ncol = 1, dimnames = list(Year = DY, Fleet = base$FleetName))
  Data(OM) <- Data(Name = 'Real', Years = DY,
                   Landings = CatchData(Name = base$FleetName, Units = 'Biomass', Value = mm(L)),
                   Effort   = EffortData(Name = base$FleetName, Value = mm(E)))
  MSE <- Project(Simulate(OM, silent = TRUE), 'CurrentCatch', silent = TRUE)
  for (d in Data(MSE)[[1]]) {
    expect_equal(unname(d[[1]]@Landings@Value[as.character(PY), 1]), c(111, 222, 333))
    expect_equal(unname(d[[1]]@Effort@Value[as.character(PY), 1]), c(0.11, 0.22, 0.33))
  }
})

.BiasWarnings <- function(Hist) {
  Msg <- vapply(Hist@Log$warning, \(e) e$message, character(1))
  Msg[grepl("user-supplied Bias", Msg, fixed = TRUE)]
}

test_that("a user Bias that differs from the conditioned Bias is kept with a warning", {
  OM <- .WithData(base$HistYears)
  OM@Obs[[1]][[1]]@Landings@Bias <- rep(1, 3)
  Hist <- Simulate(OM, silent = TRUE)
  co <- Obs(Hist@OM)[[1]][[1]]@Landings
  expect_equal(.SimValues(co@Bias, 3), rep(1, 3))
  expect_equal(as.numeric(co@Misc$ConditionedBias)[1], 0.5, tolerance = 1e-6)
  Warn <- .BiasWarnings(Hist)
  expect_length(Warn, 1)
  expect_match(Warn, "Landings of fleet")

  OM@Obs[[1]][[1]]@Landings@Bias <- as.numeric(co@Misc$ConditionedBias) * 1.05
  expect_length(.BiasWarnings(Simulate(OM, silent = TRUE)), 0)
})

# ---- conditioned CV ----

# observed series and [nSim x nYear] simulated values whose errors are exp(LogError) * Scale
.SyntheticCatch <- function(LogError, Scale = 1, Missing = integer(0)) {
  nYear <- ncol(LogError)
  Years <- 2000 + seq_len(nYear) - 1
  Obs   <- 100 * exp(sin(seq_len(nYear)))
  Sim   <- matrix(Obs, nrow(LogError), nYear, byrow = TRUE) / (Scale * exp(LogError))
  Obs[Missing] <- NA
  dimnames(Sim) <- list(Sim = seq_len(nrow(LogError)), Year = Years)
  list(Obs = Obs, Sim = Sim, HistYears = Years, ProjYears = max(Years) + 1:40)
}

.Condition <- function(x, object = new('catchobs')) {
  suppressWarnings(.ConditionBiasError(object, x$Obs, x$Sim, x$HistYears, x$ProjYears, nrow(x$Sim)))
}

test_that("conditioned catch CV is from the SD of the log historical errors", {
  set.seed(1)
  e <- matrix(rnorm(5 * 25, 0, 0.4), 5, 25)
  x <- .SyntheticCatch(e, Scale = 0.5, Missing = c(3, 10))
  Keep <- setdiff(seq_len(25), c(3, 10))
  Expected <- sqrt(exp(apply(e[, Keep], 1, sd)^2) - 1)
  expect_equal(as.numeric(.Condition(x)@CV), Expected, tolerance = 1e-10)

  User <- new('catchobs', Bias = array(rep(2, 5), 5, list(Sim = 1:5)))
  User@Misc$UserSupplied <- "Bias"
  expect_equal(as.numeric(.Condition(x, User)@CV), Expected, tolerance = 1e-10)
})

test_that("conditioned catch errors have the generating log SD and projection errors match it", {
  set.seed(2)
  sigma <- sdconv(1, 0.6)
  e   <- matrix(rnorm(200 * 40, -sigma^2 / 2, sigma), 200, 40)
  x   <- .SyntheticCatch(e)
  Obj <- .Condition(x)
  SD  <- sdconv(1, as.numeric(Obj@CV))
  se  <- sd(SD) / sqrt(length(SD))
  expect_lt(abs(mean(SD) - sigma), 4 * se)

  Proj <- log(Obj@Error[, as.character(x$ProjYears)])
  ProjSD <- apply(Proj, 1, sd)
  expect_lt(abs(mean(ProjSD / SD) - 1), 4 * sd(ProjSD / SD) / sqrt(length(SD)))
  MeanExp <- rowMeans(exp(Proj))
  expect_lt(abs(mean(MeanExp) - 1), 4 * sd(MeanExp) / sqrt(length(MeanExp)))
})

test_that("Simulate() conditions catch and effort CV on the log errors against the OM", {
  o  <- Obs(built$Hist@OM)[[1]][[1]]
  HY <- built$HY
  SimL <- apply(built$Hist@Landings, c('Sim', 'Year'), sum)[, HY]
  SimE <- built$Hist@Effort[, HY, 1]
  .Expected <- function(obs, sim, bias) {
    LogE <- log(matrix(obs, nrow(sim), ncol(sim), byrow = TRUE) / (sim * bias))
    LogE[!is.finite(LogE)] <- NA
    unname(sqrt(exp(apply(LogE, 1, sd, na.rm = TRUE)^2) - 1))
  }
  expect_equal(as.numeric(o@Landings@CV), .Expected(built$L, SimL, as.numeric(o@Landings@Bias)),
               tolerance = 1e-8)
  expect_equal(as.numeric(o@Effort@CV), .Expected(built$E, SimE, as.numeric(o@Effort@Bias)),
               tolerance = 1e-8)
})

test_that("years with negligible observed or simulated values are not conditioned on", {
  set.seed(3)
  e <- matrix(rnorm(4 * 30, 0, 0.1), 4, 30)
  x <- .SyntheticCatch(e)
  Clean <- .Condition(x)
  x$Obs[1] <- 0.001
  x$Sim[, 2] <- 1e-5
  Obj <- .Condition(x)
  expect_equal(as.numeric(Obj@Years), x$HistYears[-(1:2)])
  expect_equal(as.numeric(Obj@Bias), as.numeric(.Condition(within(x, Obs[1:2] <- NA))@Bias))
  expect_equal(as.numeric(Obj@Bias), rep(1, 4), tolerance = 0.05)
  expect_lt(max(abs(as.numeric(Obj@CV) / as.numeric(Clean@CV) - 1)), 0.2)
  expect_equal(dim(Obj@Error), c(4, 30 + 40))
  expect_true(all(is.finite(Obj@Error[, 1:2])))
})

test_that("a series with one conditioned year takes its CV from the reported data CV", {
  e <- matrix(0, 3, 6)
  x <- .SyntheticCatch(e)
  x$Obs[-4] <- 0.001
  DataCV <- c(NA, NA, NA, 0.25, NA, 0.4)
  Obj <- .ConditionBiasError(new('catchobs'), x$Obs, x$Sim, x$HistYears, x$ProjYears, 3, DataCV = DataCV)
  expect_equal(as.numeric(Obj@Years), x$HistYears[4])
  expect_equal(as.numeric(Obj@CV), rep(0.25, 3))
  expect_equal(Obj@Misc$CVSource, 'data CV')
  ProjSD <- apply(log(Obj@Error[, as.character(x$ProjYears)]), 1, sd)
  expect_equal(ProjSD, rep(sdconv(1, 0.25), 3), tolerance = 0.3, ignore_attr = TRUE)

  Series <- .ConditionBiasError(new('catchobs'), x$Obs, x$Sim, x$HistYears, x$ProjYears, 3,
                                DataCV = c(0.3, NA, NA, NA, NA, 0.5))
  expect_equal(as.numeric(Series@CV), rep(0.4, 3))

  expect_no_warning(None <- .ConditionBiasError(new('catchobs'), x$Obs, x$Sim, x$HistYears, x$ProjYears, 3))
  expect_equal(as.numeric(None@CV), rep(0, 3))
  expect_equal(None@Misc$CVSource, 'none')
})

test_that("Simulate() logs the CV of a one-year catch series as an assumption", {
  data(SingleStockOM, envir = environment())
  OM <- SingleStockOM
  nSim(OM) <- 2
  OM@Obs[[1]][[1]]@Landings@CV <- NULL
  HistYears <- Years(OM, 'Historical')
  FleetName <- FleetNames(OM)
  L <- rep(0.001, length(HistYears))
  L[length(L)] <- 1000
  Data(OM) <- Data(Name = 'Real', Years = HistYears,
                   Landings = CatchData(Name = FleetName, Units = 'Biomass',
                                        Value = matrix(L, ncol = 1, dimnames = list(Year = HistYears, Fleet = FleetName))))
  expect_no_warning(Hist <- Simulate(OM, silent = TRUE))
  o <- Hist@OM@Obs[[1]][[1]]@Landings
  expect_equal(as.numeric(o@Years), max(HistYears))
  expect_equal(o@Misc$CVSource, 'none')
  Msgs <- vapply(Hist@Log$assumption, .LogEntryMessage, character(1))
  expect_true(any(grepl('Landings of fleet .*no CV reported', Msgs)))
  expect_false(any(grepl('one year of real data', vapply(Hist@Log$warning, .LogEntryMessage, character(1)))))
})
