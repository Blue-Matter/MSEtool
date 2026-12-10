# Catch, effort and fleet composition data held by area: simulation, conditioning,
# accessors, MP data, CSV, utilities, validation

skip_on_cran()

.AreaOM <- function(ByArea = c("Landings", "LandingsAtAge"), nSim = 3, pYear = 3) {
  om <- UpdateObject(SingleStockOM)
  om@nSim  <- nSim
  om@pYear <- pYear
  st <- om@Stock[[1]]
  st@Spatial <- Spatial(UnfishedDist = 0.6, ProbStaying = 0.9, RelativeSize = 0.4)
  om@Stock[[1]] <- st
  for (fl in seq_along(om@Obs[[1]])) {
    o <- UpdateObject(om@Obs[[1]][[fl]])
    for (sl in ByArea)
      if (!EmptyObject(slot(o, sl))) slot(o, sl)@ByArea <- TRUE
    om@Obs[[1]][[fl]] <- o
  }
  om
}

.AreaCache <- local({
  cache <- list()
  function(name, build) {
    if (is.null(cache[[name]])) cache[[name]] <<- build()
    cache[[name]]
  }
})

.AreaHist   <- function() .AreaCache("hist", \() Simulate(.AreaOM(), silent = TRUE))
.NoAreaHist <- function() .AreaCache("nohist", \() Simulate(.AreaOM(character(0)), silent = TRUE))
.CondHist   <- function() .AreaCache("cond", \() {
  om <- .AreaOM()
  om@Data <- .AreaHist()@Data[[1]][[1]]
  Simulate(om, silent = TRUE)
})

test_that("area views of Hist sum to the catch and effort totals", {
  Hist  <- .NoAreaHist()
  Views <- MSEtool:::.HistAreaViews(Hist)
  expect_length(Views, 2)
  for (sl in c("Landings", "Discards", "Effort")) {
    Sum <- Reduce(`+`, lapply(Views, slot, sl))
    Diff <- ArraySubtract(Sum, slot(Hist, sl))
    expect_lt(max(abs(Diff)), 1e-8 * max(1, max(abs(slot(Hist, sl)))))
  }
  LAA <- Views[[1]]@LandingsAtAge[[1]]
  expect_equal(dim(LAA)[5], 1)
})

test_that("ByArea obs simulate catch and compositions by area", {
  Hist <- .AreaHist()
  d <- Hist@Data[[1]][[1]]
  expect_equal(names(dimnames(d@Landings@Value)), c("Year", "Fleet", "Area"))
  expect_equal(dimnames(d@Landings@Value)$Area, c("1", "2"))
  expect_equal(dim(d@LandingsAtAge@Value)[4], 2)
  expect_equal(dim(Hist@OM@Obs[[1]][[1]]@Landings@Error)[3], 2)

  O <- Hist@OM@Obs[[1]][[1]]@LandingsAtAge
  Years <- dimnames(d@LandingsAtAge@Value)$Year
  N <- apply(d@LandingsAtAge@Value, c(1, 4), sum)
  Obs <- !is.na(N[, 1]) & N[, 1] > 0
  SS <- MSEtool:::.ArraySubsetYear(O@SampleSize, as.numeric(Years))[1, ]
  expect_equal(unname(N[Obs, 1]), unname(round(SS[Obs])))
  expect_equal(unname(N[Obs, 2]), unname(round(SS[Obs])))

  # area landings follow the area share of the true landings
  Views <- MSEtool:::.HistAreaViews(Hist)
  True <- vapply(Views, \(V) apply(V@Landings[1, , , 1, drop = FALSE], "Year", sum), numeric(dim(Hist@Landings)[3]))
  Ratio <- d@Landings@Value[, 1, ] / True
  expect_true(all(abs(log(Ratio[True[, 1] > 0 & True[, 2] > 0, ])) < 1))
})

test_that("series without ByArea are unchanged when another series is by area", {
  A <- .AreaHist()@Data[[1]][[1]]
  B <- .NoAreaHist()@Data[[1]][[1]]
  expect_identical(A@Survey, B@Survey)
  expect_identical(.AreaHist()@OM@Obs[[1]][[1]]@Survey, .NoAreaHist()@OM@Obs[[1]][[1]]@Survey)
})

test_that("accessors sum areas unless byArea = TRUE", {
  d <- .AreaHist()@Data[[1]][[1]]
  L <- Landings(d)
  expect_equal(length(dim(L@Value)), 2)
  expect_equal(L@Value, apply(d@Landings@Value, 1:2, sum), ignore_attr = TRUE)
  expect_identical(Landings(d, byArea = TRUE), d@Landings)
  Age <- Landings(d, byAge = TRUE)
  AgeArea <- Landings(d, byAge = TRUE, byArea = TRUE)
  expect_false("Area" %in% names(Age))
  expect_true("Area" %in% names(AgeArea))
  expect_equal(sum(Age$Value, na.rm = TRUE), sum(AgeArea$Value, na.rm = TRUE))
  expect_equal(MSEtool:::.SumDataAreas(d)@Landings@Value, L@Value)
})

test_that("MPs get data summed over areas unless they have attribute ByArea", {
  Hist <- .AreaHist()
  assign(".DataAreaSeen", new.env(), envir = globalenv())
  on.exit(rm(".DataAreaSeen", envir = globalenv()))
  SumMP <- function(Data) {
    .DataAreaSeen$Sum <- dim(Data@Landings@Value)
    Advice(TAC = mean(Data@Landings@Value[nrow(Data@Landings@Value), ], na.rm = TRUE))
  }
  class(SumMP) <- "mp"
  AreaMP <- function(Data) {
    .DataAreaSeen$Area <- dim(Data@Landings@Value)
    Advice(TAC = sum(Data@Landings@Value[dim(Data@Landings@Value)[1], , ], na.rm = TRUE))
  }
  attr(AreaMP, "ByArea") <- TRUE
  class(AreaMP) <- "mp"
  MSE <- Project(Hist, MPs = list(SumMP = SumMP, AreaMP = AreaMP), parallel = FALSE, silent = TRUE)
  expect_length(.DataAreaSeen$Sum, 2)
  expect_length(.DataAreaSeen$Area, 3)
  p <- MSE@PPD[[1]][[1]][[1]]
  expect_equal(dim(p@Landings@Value)[3], 2)
  expect_equal(nrow(p@Landings@Value), length(Years(Hist, "H")) + Hist@OM@pYear)
})

test_that("conditioning on area data gives obs by area", {
  Hist <- .CondHist()
  O <- Hist@OM@Obs[[1]][[1]]
  expect_true(O@Landings@ByArea)
  expect_equal(dim(O@Landings@Error), c(3, length(Years(Hist)), 2))
  expect_equal(dim(O@Landings@Bias), c(3, 2))
  expect_true(O@LandingsAtAge@ByArea)
  expect_equal(names(dimnames(O@LandingsAtAge@SampleSize)), c("Sim", "Year", "Area"))
  expect_equal(names(dimnames(O@LandingsAtAge@Shift))[4], "Area")
  expect_identical(Hist@Data[[1]][[1]]@Landings, .AreaHist()@Data[[1]][[1]]@Landings)

  MSE <- Project(Hist, MPs = "CurrentCatch", parallel = FALSE, silent = TRUE)
  p <- MSE@PPD[[1]][[1]][[1]]
  HistYears <- dimnames(Hist@Data[[1]][[1]]@Landings@Value)$Year
  expect_equal(p@Landings@Value[HistYears, , , drop = FALSE], Hist@Data[[1]][[1]]@Landings@Value)
  expect_equal(dim(p@LandingsAtAge@Value)[4], 2)

  Tab <- ConditioningTable(Hist)
  expect_true(all(c("AsympExFleet (Area 1)", "AsympExFleet (Area 2)") %in% Tab$Fleet))
  expect_true("AsympExFleet" %in% Tab$Fleet[Tab$Type == "Survey"])
  expect_s3_class(PlotData(Hist@Data[[1]][[1]]), "patchwork")
})

test_that("real data not by area condition ByArea obs as one series", {
  om <- .AreaOM()
  om@Data <- MSEtool:::.SumDataAreas(.AreaHist()@Data[[1]][[1]])
  Hist <- Simulate(om, silent = TRUE)
  O <- Hist@OM@Obs[[1]][[1]]
  expect_false(O@Landings@ByArea)
  expect_equal(length(dim(Hist@Data[[1]][[1]]@Landings@Value)), 2)
})

test_that("user area errors are kept by Populate", {
  om <- .AreaOM("Landings")
  o <- om@Obs[[1]][[1]]@Landings
  nY <- length(c(Years(om, "H"), Years(om, "P")))
  Err <- array(rep(c(0.5, 2), each = om@nSim * nY), c(om@nSim, nY, 2),
               list(Sim = 1:om@nSim, Year = c(Years(om, "H"), Years(om, "P")), Area = 1:2))
  o@Error <- Err
  om@Obs[[1]][[1]]@Landings <- o
  p <- Populate(om, silent = TRUE)
  E <- p@Obs[[1]][[1]]@Landings@Error
  expect_equal(unname(E[1, 1, ]), c(0.5, 2))

  Hist <- Simulate(om, silent = TRUE)
  O <- Hist@OM@Obs[[1]][[1]]@Landings
  Views <- MSEtool:::.HistAreaViews(Hist)
  for (a in 1:2) {
    True <- apply(Views[[a]]@Landings[1, , , 1, drop = FALSE], "Year", sum)
    Ratio <- Hist@Data[[1]][[1]]@Landings@Value[, 1, a] / True
    expect_equal(unname(Ratio[True > 0]), rep(c(0.5, 2)[a] * O@Bias[1, a], sum(True > 0)))
  }
})

test_that("CSV round trip keeps the Area dimension", {
  d <- .AreaHist()@Data[[1]][[1]]
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  x <- WriteDataCSV(d, f, silent = TRUE)
  expect_true("Area" %in% names(x))
  expect_true(all(is.na(x$Area[x$Slot == "Survey"])))
  d2 <- ReadDataCSV(f, silent = TRUE)
  expect_equal(d2@Landings@Value, d@Landings@Value, ignore_attr = TRUE)
  expect_equal(unname(d2@LandingsAtAge@Value), unname(d@LandingsAtAge@Value))
  expect_equal(names(dimnames(d2@LandingsAtAge@Value))[4], "Area")

  x$Area[which(x$Slot == "Landings")[1]] <- NA
  utils::write.csv(x, f, row.names = FALSE, na = "")
  expect_error(ReadDataCSV(f, silent = TRUE), "Area")
})

test_that("fleets combine within area and Convert sums areas", {
  d  <- .AreaHist()@Data[[1]][[1]]
  om <- .AreaOM()
  om@Data <- d
  f2 <- om@Fleet[[1]][[1]]
  f2@Name <- "F2"
  om2 <- AddFleet(om, Fleet = f2, FleetName = "F2")
  expect_equal(dim(om2@Data[[1]]@Landings@Value), c(dim(d@Landings@Value)[1], 2, 2))
  om2@Data[[1]]@Landings@Value[, "F2", ] <- 1
  omc <- CombineFleets(om2, list(Both = FleetNames(om2)), silent = TRUE)
  L <- omc@Data[[1]]@Landings@Value
  expect_equal(dimnames(L)$Fleet, "Both")
  expect_equal(unname(L[, 1, ]), unname(d@Landings@Value[, 1, ] + 1))

  Legacy <- Convert(d, silent = TRUE)
  expect_equal(as.vector(Legacy@Cat[1, ]), unname(rowSums(d@Landings@Value[, 1, ])))
})

test_that("invalid area data and obs are rejected", {
  om <- .AreaOM()
  d <- .AreaHist()@Data[[1]][[1]]
  Bad <- d
  Bad@Landings@Value <- abind::abind(d@Landings@Value, d@Landings@Value[, , 1, drop = FALSE], along = 3, use.dnns = TRUE)
  Bad@Landings@CV <- NULL
  om@Data <- Bad
  expect_error(Populate(om, silent = TRUE), "areas? but the operating model has 2")

  om <- .AreaOM()
  Bad <- d
  Bad@Landings@CV <- Bad@Landings@CV[, , 1, drop = FALSE]
  om@Data <- Bad
  expect_error(Populate(om, silent = TRUE), "dimensions of")

  om <- .AreaOM()
  o <- om@Obs[[1]][[1]]
  o@SurveyAtAge <- CompObs(SampleSize = 100, ESS = 50, ByArea = TRUE)
  om@Obs[[1]][[1]] <- o
  expect_error(Populate(om, silent = TRUE), "Survey compositions")
})

test_that("a seasonal 3-area OM simulates and projects catch and effort by area", {
  om <- UpdateObject(SeasonalSpatialOM)
  om@nSim  <- 2
  om@pYear <- 1
  for (fl in seq_along(om@Obs[[1]])) {
    o <- UpdateObject(om@Obs[[1]][[fl]])
    for (sl in c("Landings", "Effort"))
      if (!EmptyObject(slot(o, sl))) slot(o, sl)@ByArea <- TRUE
    om@Obs[[1]][[fl]] <- o
  }
  Hist <- Simulate(om, silent = TRUE)
  d <- Hist@Data[[1]][[1]]
  expect_equal(dim(d@Landings@Value)[3], 3)
  expect_equal(dim(d@Effort@Value)[3], 3)
  MSE <- Project(Hist, MPs = "CurrentCatch", parallel = FALSE, silent = TRUE)
  p <- MSE@PPD[[1]][[1]][[1]]
  expect_equal(nrow(p@Landings@Value), length(Years(Hist)))
  expect_equal(dim(p@Effort@Value)[3], 3)
})
