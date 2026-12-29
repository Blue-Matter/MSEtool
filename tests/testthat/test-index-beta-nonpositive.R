# Zero and negative index `Beta`

.BetaOM <- function(Beta, Value = NULL, ...) {
  data(SingleStockOM, envir = environment())
  om <- UpdateObject(SingleStockOM)
  om@nSim  <- 3
  om@pYear <- 5
  fl <- FleetNames(om)[1]
  om@Obs[[1]][[fl]]@Survey <- IndicesObs(Beta = Beta, Selectivity = "Biomass", ...)
  if (!is.null(Value))
    om@Data <- list(Data(Years = c(Years(om, "H"), Years(om, "P")),
                         Survey = IndicesData(Name = fl, Value = Value)))
  om
}

# largest log difference between projected values and Efficiency * NomIndex^Beta * Error
.MaxProjDiff <- function(hist) {
  mse <- Project(hist, MPs = "CurrentEffort", parallel = FALSE, silent = TRUE)
  cx  <- names(.ResolveComplexes(mse@OM))[1]
  fl  <- FleetNames(mse@OM)[1]
  io  <- mse@OM@Obs[[1]][[fl]]@Survey
  idx <- .ExtractIndexSeries(mse, TRUE, "Survey", cx, fl)
  nom <- .ExtractTrueSeries(mse, TRUE, "Survey", cx, fl, .ResolveComplexes(mse@OM))
  idx <- idx[idx$Period == "Projection", c("Sim", "Year", "Value")]
  nom <- nom[nom$MP == "CurrentEffort", c("Sim", "Year", "Value")]
  names(nom)[3] <- "Nom"
  d <- merge(idx, nom, by = c("Sim", "Year"))
  expect_equal(nrow(d), 15)
  d$Sim <- as.numeric(d$Sim)
  Err  <- io@Error[cbind(d$Sim, match(as.character(d$Year), colnames(io@Error)))]
  Pred <- .SimValues(io@Efficiency, 3)[d$Sim] * d$Nom^.SimValues(io@Beta, 3)[d$Sim] * Err
  max(abs(log(d$Value) - log(Pred)))
}

test_that("any finite Beta is valid", {
  for (Beta in list(0, -0.4, c(-0.8, 0), 1.5)) {
    io <- IndicesObs(CV = 0.2, Beta = Beta)
    expect_true(validObject(io))
    expect_null(.InputProblems_indicesobs(io))
  }
  expect_error(IndicesObs(Beta = Inf), "finite")
  expect_error(IndicesObs(Beta = -Inf), "finite")
  io <- PopulateIndexObs(IndicesObs(CV = 0.2, Beta = c(-0.8, 0)), 8, 2001:2010, 2011:2015)
  expect_true(all(io@Beta >= -0.8 & io@Beta <= 0))
})

test_that("a zero nominal index is NA only for negative Beta", {
  expect_equal(.NomIndexPower(c(0, 1, 4), 0.5), c(0, 1, 2))
  expect_equal(.NomIndexPower(c(0, 1, 4), 0), c(1, 1, 1))
  expect_equal(.NomIndexPower(c(0, 1, 4), -0.5), c(NA, 1, 0.5))
  expect_equal(.NomIndexPower(matrix(c(0, 4, 4, 0), 2), c(-0.5, 1)), matrix(c(NA, 4, 0.5, 0), 2))
})

test_that("simulated indices follow a zero or negative Beta", {
  skip_on_cran()
  for (Beta in c(0, -0.4)) {
    hist <- Simulate(.BetaOM(Beta, CV = 1e-6), silent = TRUE)
    fl   <- FleetNames(hist@OM)[1]
    io   <- hist@OM@Obs[[1]][[fl]]@Survey
    Nom  <- .CalcNomIndex(hist@Number[1], hist, 1, fl, io, Years(hist, "H"))
    for (s in 1:3) {
      Value <- hist@Data[[s]][[1]]@Survey@Value[, 1]
      expect_equal(mean(Value), 1, tolerance = 1e-6)
      expect_equal(unname(coef(lm(log(Value) ~ log(Nom[s, ])))[2]), Beta, tolerance = 1e-4)
    }
    expect_lt(.MaxProjDiff(hist), 1e-8)
  }
})

test_that("a supplied zero or negative Beta is kept when conditioning on real data", {
  skip_on_cran()
  om0 <- .BetaOM(1, CV = 0.2)
  HY  <- Years(om0, "H")
  set.seed(1)
  Value <- matrix(exp(rnorm(length(HY), 0, 0.2)), ncol = 1, dimnames = list(HY, FleetNames(om0)[1]))
  for (Beta in c(0, -0.4)) {
    hist <- Simulate(.BetaOM(Beta, Value, CV = 0.2, AC = 0), silent = TRUE)
    io   <- hist@OM@Obs[[1]][[1]]@Survey
    expect_equal(.SimValues(io@Beta, 3), rep(Beta, 3))
    expect_equal(.SimValues(io@CV, 3), rep(0.2, 3))
    expect_equal(unname(hist@Data[[1]][[1]]@Survey@Value[, 1]), unname(Value[, 1]))
    expect_lt(.MaxProjDiff(hist), 1e-8)
  }
})
