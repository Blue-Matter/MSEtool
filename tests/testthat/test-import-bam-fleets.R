# `F` [Year, Age] from three selectivity series
.MockBAMFleets <- function() {
  Years <- 2001:2006
  Curve <- \(a50) matrix(1 / (1 + exp(-(1:8 - a50))), 6, 8, byrow = TRUE, dimnames = list(Years, 1:8))
  set.seed(1)
  Sel <- list(sel.m.cHL = Curve(3), sel.m.rHB = Curve(5), sel.m.rHB.D = Curve(1), sel.m.sCT = Curve(6))
  ApicalF <- list(F.cHL = runif(6), F.rGN = runif(6), F.rGN.D = runif(6))
  TotalF  <- ApicalF$F.cHL * Sel$sel.m.cHL + ApicalF$F.rGN * Sel$sel.m.rHB + ApicalF$F.rGN.D * Sel$sel.m.rHB.D
  list(Years = Years, Sel = Sel, ApicalF = ApicalF, TotalF = TotalF)
}

test_that("selectivity is found from the total fishing mortality", {
  x    <- .MockBAMFleets()
  Rest <- x$ApicalF$F.cHL * x$Sel$sel.m.cHL
  Found <- .InferBAMSelectivity(c("F.rGN", "F.rGN.D"), x$ApicalF, x$Sel, Rest, x$TotalF)
  expect_equal(Found, c(F.rGN = "sel.m.rHB", F.rGN.D = "sel.m.rHB.D"))

  # identical series: the closest name
  x$Sel$sel.m.rGNs <- x$Sel$sel.m.rHB
  Found <- .InferBAMSelectivity(c("F.rGN", "F.rGN.D"), x$ApicalF, x$Sel, Rest, x$TotalF)
  expect_equal(Found[["F.rGN"]], "sel.m.rGNs")

  expect_null(.InferBAMSelectivity("F.rGN", x$ApicalF, x$Sel, Rest, x$TotalF * 2))
})

test_that("a total mortality that is not the sum of the fleets gives a warning", {
  x     <- .MockBAMFleets()
  Parts <- list(F.cHL = x$ApicalF$F.cHL * x$Sel$sel.m.cHL, F.rGN = x$ApicalF$F.rGN * x$Sel$sel.m.rHB)
  expect_no_warning(.CheckBAMTotalF(Parts, Parts[[1]] + Parts[[2]]))
  expect_no_warning(.CheckBAMTotalF(Parts, NULL))
  expect_warning(.CheckBAMTotalF(Parts, Parts[[2]]), "without.*F.cHL")
  expect_warning(.CheckBAMTotalF(Parts, Parts[[2]] * 3), "DiscSelFleets")
})

test_that("the landings fleet of a discard fleet is guessed from its name", {
  Landings <- c("cHLs", "cHLn", "rHBs", "rGNs", "rGNn")
  expect_equal(.GuessBAMLandingsFleet("rHDs", Landings), "rHBs")
  expect_equal(.GuessBAMLandingsFleet("rGDs", Landings), "rGNs")
  expect_equal(.GuessBAMLandingsFleet("rGDn", Landings), "rGNn")
  expect_equal(.GuessBAMLandingsFleet("cGN", c("cHL", "cPT", "rHB")), c("cHL", "cPT"))
  expect_length(.GuessBAMLandingsFleet("SB", Landings), 0)
})

test_that("discard mortality rates are guessed from their labels", {
  expect_equal(.GuessBAMDiscardRates(c("rHB", "rGN", "cGN"), c("lines", "HBlines", "GRlines")),
               c(rHB = "HBlines", rGN = "GRlines"))
  expect_length(.GuessBAMDiscardRates(c("rHB", "rGN"), c("a", "b")), 0)
})

test_that("discard mortality is set by fleet and time block", {
  BAMdata <- list(parms = list(D.mort.cHL = 0.4, D.mort.rHDs = 0.5))
  class(BAMdata) <- "BAMdata"
  Series <- c(cHL = "F.cHL.D", rHB = "F.rHDs.D", cPT = NA)
  DM <- \(...) .GetBAMDiscardMortality(BAMdata, BAMdata, 2001:2006, 1:2, Series, character(), ...)[1, , ]
  # a rate named by the discard fleet
  expect_equal(unname(DM()[1, ]), c(0.4, 0.5, 0))
  # years before the first block; rows in any order
  Out <- DM(data.frame(Fleet = "cHL", Value = c(0.2, 0.6), Year = c(2004, 2002)))
  expect_equal(unname(Out[, "cHL"]), c(0.6, 0.6, 0.6, 0.6, 0.2, 0.2))
  expect_equal(unname(Out[, "rHB"]), rep(0.5, 6))

  expect_error(DM(data.frame(Fleet = "X", Value = 0.2, Year = 2000)), "not in the OM")
  expect_error(DM(data.frame(Fleet = "cHL", Value = 0, Year = 2000)), "greater than 0")

  # blocks with no years
  BAMdata$parms <- list(D.mort.cHL1 = 0.4, D.mort.cHL2 = 0.3, D.mort.rHDs = 0.5)
  expect_warning(Out <- DM(), "first value is used")
  expect_equal(unname(Out[, "cHL"]), rep(0.4, 6))

  # no rates: all discards die
  BAMdata$parms <- list()
  expect_warning(Out <- DM(), "No discard mortality rate")
  expect_equal(unname(Out[1, ]), c(1, 1, 0))
})

.ImportQuiet <- function(Stock, ...) {
  Warnings <- character()
  OM <- withCallingHandlers(
    suppressMessages(ImportBAM(Stock, nSim = 1, pYear = 1, silent = TRUE, ...)),
    warning = \(w) {
      Warnings <<- c(Warnings, gsub("\\s+", " ", conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  list(OM = OM, Warnings = Warnings)
}

.MaxMARE <- function(OM) {
  m <- CompareImport(OM, silent = TRUE, thresh = Inf)@Misc$Compare[[1]]$Summary[c("Recruits", "Number", "Biomass")]
  max(m, na.rm = TRUE)
}

test_that("BAM stocks import with no stock-specific arguments", {
  skip_on_cran()
  skip_if_not_installed("bamExtras")

  x <- .ImportQuiet("GrayTriggerfish")
  expect_true(all(c("rHDs", "rGDs", "rGDn") %in% FleetNames(x$OM)))
  expect_match(x$Warnings, 'rHBs = "F.rHDs.D", rGNs = "F.rGDs.D", rGNn = "F.rGDn.D"', fixed = TRUE)
  expect_lt(.MaxMARE(x$OM), 0.01)
  expect_equal(unique(as.numeric(x$OM@Fleet[[1]]$rHDs@DiscardMortality@MeanAtAge)), 0.589)

  # with the suggested links
  x <- .ImportQuiet("GrayTriggerfish", DiscFleets = c(rHBs = "F.rHDs.D", rGNs = "F.rGDs.D", rGNn = "F.rGDn.D"))
  expect_length(x$Warnings, 0)
  expect_length(FleetNames(x$OM), 5)
  expect_lt(.MaxMARE(x$OM), 0.01)

  x <- .ImportQuiet("BlackSeaBass")
  expect_true("cGN" %in% FleetNames(x$OM))
  expect_match(x$Warnings, 'c("rHB", "rGN"), Value = c(0.152, 0.137)', fixed = TRUE, all = FALSE)
  expect_match(x$Warnings, 'set the rate of "cGN"', fixed = TRUE, all = FALSE)
  expect_match(x$Warnings, '"cGN" may be the discards of cHL, cPT, cTW', fixed = TRUE, all = FALSE)
  expect_lt(.MaxMARE(x$OM), 0.01)

  # a discard-only fleet with a rate
  DF <- data.frame(Fleet = c("rHB", "rGN", "cGN"), Value = c(0.152, 0.137, 0.142), Year = 1977)
  x  <- .ImportQuiet("BlackSeaBass", DiscMortDF = DF)
  expect_length(x$Warnings, 0)
  expect_equal(unique(as.numeric(x$OM@Fleet[[1]]$cGN@DiscardMortality@MeanAtAge)), 0.142)
  expect_lt(.MaxMARE(x$OM), 0.01)

  for (Stock in c("VermilionSnapper", "BluelineTilefish")) {
    x <- .ImportQuiet(Stock)
    expect_length(x$Warnings, 0)
    expect_lt(.MaxMARE(x$OM), 0.01)
  }
  expect_equal(unique(as.numeric(x$OM@Stock[[1]]@SRR@AC)), 0)
  expect_equal(unique(as.numeric(x$OM@Stock[[1]]@SRR@SD)), 0.6)
})

test_that("BAM output with fleets missing from the total mortality gives a warning", {
  skip_on_cran()
  skip_if_not_installed("bamExtras")
  x <- .ImportQuiet("SpanishMackerel")
  expect_match(x$Warnings, "reproduced without", all = FALSE)
  expect_match(x$Warnings, 'No landings fleet was found for "SB"', all = FALSE)
})

test_that("fleet arguments that are not in the BAM output give an error", {
  skip_on_cran()
  skip_if_not_installed("bamExtras")
  expect_error(.ImportQuiet("VermilionSnapper", DiscFleets = c(X = "F.rGN.D")), "must be fleets in the OM")
  expect_error(.ImportQuiet("VermilionSnapper", DiscFleets = c(rGN = "F.X.D")), "not in the BAM output")
  expect_error(.ImportQuiet("VermilionSnapper", DiscSelFleets = c(rGN = "sel.m.X")), "not in the BAM output")
})

# mid-year numbers, two selectivity series and the predicted indices of a BAM model
.MockBAMIndices <- function() {
  Years <- 2001:2010
  Dn    <- list(Years, 1:6)
  set.seed(1)
  N     <- matrix(runif(60, 1, 10), 10, 6, dimnames = Dn)
  Curve <- \(a50) matrix(1 / (1 + exp(-(1:6 - a50))), 10, 6, byrow = TRUE, dimnames = Dn)
  Sel   <- list(sel.m.cHL = Curve(2), sel.m.rGN = Curve(4), sel.v.sTV = Curve(1)[1, ], sel.v.wgted.L = Curve(3)[1, ])
  Wt    <- (1:6)^3
  ts <- data.frame(year = Years)
  ts$U.cHL.pr <- 0.1 * colSums(t(N * Sel$sel.m.cHL) * Wt)
  ts$q.rHB    <- seq(0.1, 0.2, length.out = 10)
  ts$U.rHB.pr <- ts$q.rHB * rowSums(N * Sel$sel.m.rGN)
  ts$U.sTV.pr <- 0.1 * rowSums(N * Curve(1))
  ts$U.sVD.pr <- 0.1 * rowSums(N)
  ts$U.YOY.pr <- 0.1 * N[, 1]
  ts$U.sXX.pr <- runif(10)
  ts$U.sTV.pr[1:3] <- -99999
  list(t.series = ts, N.age.mdyr = N, sel.age = Sel, a.series = list(wgt.mt = Wt))
}

test_that("units and selectivity of an index are found from its predicted values", {
  BAMdata <- .MockBAMIndices()
  Model <- \(nm) .BAMIndexModel(paste0("U.", nm, ".ob"), BAMdata, 2001:2010)
  Sel   <- \(x) unname(x$Selectivity[1, , 1])

  x <- Model("cHL")
  expect_equal(x[c("Units", "Timing")], list(Units = "Biomass", Timing = 0.5))
  expect_equal(Sel(x), unname(BAMdata$sel.age$sel.m.cHL[1, ]))
  # no selectivity of its own name, and a trend in catchability
  x <- Model("rHB")
  expect_equal(x$Units, "Number")
  expect_equal(Sel(x), unname(BAMdata$sel.age$sel.m.rGN[1, ]))
  expect_equal(Sel(Model("sTV")), unname(BAMdata$sel.age$sel.v.sTV))
  expect_equal(Model("sVD"), list(Selectivity = "Biomass", Units = "Number", Timing = 0.5))
  expect_equal(Model("YOY"), list(Selectivity = "Biomass", Units = "Recruitment", Timing = 0.5))

  expect_message(x <- Model("sXX"), "could not be reproduced")
  expect_equal(x$Selectivity, "Biomass")
  BAMdata$N.age.mdyr <- NULL
  expect_message(x <- Model("cHL"), "sel.m.cHL")
  expect_equal(x$Units, "Biomass")
})

# range of the log ratio of the index predicted by BAM and by the OM
.IndexRange <- function(Hist, Stock, Name, BAMName, Type) {
  Data  <- slot(Hist@OM@Data[[1]], Type)
  k     <- match(Name, Data@Name)
  Years <- Years(Hist@OM, "H")
  OM <- .CalcNomIndex(Hist@Number[1], Hist, 1, Name, slot(Hist@OM@Obs[[1]][[Name]], Type), Years,
                      timing = Data@Timing[k], Units = Data@Units[k])[1, ]
  Series <- GetBAMOutput(Stock)$t.series
  Pred <- Series[[paste0("U.", BAMName, ".pr")]] / (Series[[paste0("q.", BAMName)]] %||% 1)
  Pred <- Pred[match(Years, Series$year)]
  diff(range(log(Pred / OM)[is.finite(Pred) & Pred > 0]))
}

test_that("indices match the BAM predictions", {
  skip_on_cran()
  skip_if_not_installed("bamExtras")

  # headboat index with no headboat fleet, and a survey of all ages
  OM <- .ImportQuiet("GreaterAmberjack")$OM
  expect_false("rHB" %in% FleetNames(OM))
  expect_equal(OM@Data[[1]]@Survey@Name, "sVD")
  expect_equal(OM@Data[[1]]@CPUE@Name, c(FleetNames(OM), "rHB"))
  Hist <- Simulate(OM, silent = TRUE)
  for (nm in c("cHL", "rHB")) expect_lt(.IndexRange(Hist, "GreaterAmberjack", nm, nm, "CPUE"), 0.02)
  expect_lt(.IndexRange(Hist, "GreaterAmberjack", "sVD", "sVD", "Survey"), 1e-4)
  MSE <- Project(Hist, MPs = "CurrentEffort", silent = TRUE)
  expect_true(all(is.finite(MSE@PPD[[1]][[1]][[1]]@CPUE@Value[nrow(MSE@PPD[[1]][[1]][[1]]@CPUE@Value), c("cHL", "rHB")])))

  OM <- .ImportQuiet("GreaterAmberjack", SurveyNames = c("Headboat", "Video"))$OM
  expect_true("Headboat" %in% OM@Data[[1]]@CPUE@Name)
  expect_equal(OM@Data[[1]]@Survey@Name, "Video")
  expect_error(.ImportQuiet("GreaterAmberjack", SurveyNames = "Video"), "must equal the number")

  # fleets with discards; CPUE in weight and in numbers
  Hist <- Simulate(.ImportQuiet("RedGrouper")$OM, silent = TRUE)
  expect_equal(Hist@OM@Data[[1]]@CPUE@Units[match(c("cHL", "rHB"), Hist@OM@Data[[1]]@CPUE@Name)],
               c("Biomass", "Number"), ignore_attr = TRUE)
  for (nm in c("cHL", "rHB")) expect_lt(.IndexRange(Hist, "RedGrouper", nm, nm, "CPUE"), 1e-4)
})
