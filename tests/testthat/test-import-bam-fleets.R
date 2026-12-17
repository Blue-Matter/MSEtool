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
