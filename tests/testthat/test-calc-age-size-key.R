.KeyArray <- function(Values, Years) {
  array(Values, c(1, 10, length(Years)), dimnames = list(Sim = 1, Age = 0:9, Year = Years))
}

.KeyMean <- function(Years) {
  .KeyArray(outer(seq(5, 50, length.out = 10), seq_along(Years) - 1, `+`), Years)
}

.KeyCV <- function(Years) {
  .KeyArray(rep(0.1 + 0.02 * (seq_along(Years) - 1), each = 10), Years)
}

.KeyClasses <- seq(1, 70, 2)

test_that("CalcAgeSizeKey() covers the years of both mean and CV", {
  Cases <- list(
    MeanLonger    = list(2001:2003, 2001),
    CVLonger      = list(2001, 2001:2003),
    CVEarlier     = list(2003, 2001:2003),
    PartialMean   = list(2001:2002, 2001:2003),
    CVOutside     = list(2001:2003, 2005),
    ShiftedYears  = list(2001:2003, 2002:2004),
    Seasonal      = list(2001, 2001 + 0:3 / 4)
  )
  for (nm in names(Cases)) {
    Mean  <- .KeyMean(Cases[[nm]][[1]])
    CV    <- .KeyCV(Cases[[nm]][[2]])
    Years <- sort(unique(unlist(Cases[[nm]])))
    for (Dist in c("normal", "lognormal")) {
      ASK <- CalcAgeSizeKey(Mean, CV, .KeyClasses, Dist = Dist, silent = TRUE)
      expect_identical(dimnames(ASK)$Year, as.character(Years), info = paste(nm, Dist))

      FullMean <- ExtendYears(Mean, Years, backfill = TRUE)
      FullCV   <- ExtendYears(CV, Years, backfill = TRUE)
      for (y in seq_along(Years)) {
        One <- CalcAgeSizeKey(FullMean[, , y, drop = FALSE], FullCV[, , y, drop = FALSE],
                              .KeyClasses, Dist = Dist, silent = TRUE)
        expect_equal(unname(ASK[1, , , y]), unname(One[1, , , 1]), info = paste(nm, Dist, Years[y]))
      }
    }
  }
})

test_that("an OM with a year-varying Length CVatAge simulates", {
  skip_on_cran()
  OM   <- SingleStockOM
  OM@nSim <- 2
  Ages <- OM@Stock[[1]]@Ages@Classes
  Yrs  <- Years(OM)
  CV   <- array(rep(seq(0.1, 0.15, length.out = length(Yrs)), each = length(Ages)),
                c(1, length(Ages), length(Yrs)),
                dimnames = list(Sim = 1, Age = Ages, Year = Yrs))
  OM@Stock[[1]]@Length@CVatAge <- CV
  Hist <- Simulate(OM, silent = TRUE)
  ALK  <- Hist@OM@Stock[[1]]@Length@ALK
  expect_identical(dimnames(ALK)$Year, as.character(Yrs))
  expect_false(isTRUE(all.equal(unname(ALK[1, , , 1]), unname(ALK[1, , , length(Yrs)]))))
})
