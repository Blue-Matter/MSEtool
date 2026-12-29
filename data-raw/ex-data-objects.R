library(MSEtool)

## ---- ex-data-years ----
Years <- 1986:2025

## ---- ex-data-helpers ----
# One value for each life history parameter, used in the operating model and in the data
MakeLifeHistory <- function(object, MaxAge, Linf, K, t0, M, L50, h, SD) {
  Classes <- seq(0, 1.4 * Linf, by = 4)
  Ages(object)             <- Ages(MaxAge = MaxAge)
  Length(object)           <- Length(Pars = list(Linf = Linf, K = K, t0 = t0), CVatAge = 0.1, Classes = Classes, Units = "cm")
  Weight(object)           <- Weight(Pars = list(alpha = 1e-5, beta = 3), Units = "kg")
  NaturalMortality(object) <- NaturalMortality(Pars = list(M = M))
  Maturity(object)         <- Maturity(Pars = list(L50 = L50, L50_95 = 0.15 * L50))
  SRR(object)              <- SRR(Pars = list(h = h), SD = SD, AC = 0)
  object
}

MakeStock <- function(Name, R0, Final, MaxAge, ...) {
  object <- MakeLifeHistory(Stock(Name = Name), MaxAge = MaxAge, ...)
  SRR(object)@R0 <- R0
  SRR(object)@Units <- 1000
  SRR(object)@RecDevInit <- matrix(1, 1, MaxAge, dimnames = list(Sim = 1, Age = seq_len(MaxAge)))
  Depletion(object) <- Depletion(Final = Final, Reference = "SB0")
  object
}

MakeFleet <- function(Name, Points, Effort, L5, LFS, Vmaxlen = 1) {
  object <- Fleet(Name = Name)
  Effort(object) <- Effort(Effort = data.frame(Year = Points, Lower = Effort, Upper = Effort, CV = 0.05))
  Selectivity(object) <- Selectivity(Pars = list(L5 = L5, LFS = LFS, Vmaxlen = Vmaxlen))
  object
}

## ---- ex-data-simulate ----
SimulateData <- function(Stock, Fleet, Obs, Seed, ...) {
  OM <- OM(Name = Stock@Name, nSim = 1, nYear = length(Years), pYear = 5, CurrentYear = max(Years),
           Stock = Stock, Fleet = Fleet, Obs = Obs, Imp = Imp(), Seed = Seed, ...)
  Simulate(OM, silent = TRUE)
}

## ---- ex-data-format ----
# Values with a row for each year, and NA in the years without observations
KeepYears <- function(x, Keep, Digits) {
  x <- signif(x, Digits)
  x[!Years %in% Keep, ] <- NA
  x
}

MakeCV <- function(x, CV) {
  x[!is.na(x)] <- CV
  x
}

MakeIndex <- function(object, Name, Keep, CV, Units) {
  Value <- KeepYears(object@Value[, 1, drop = FALSE], Keep, 3)
  dimnames(Value) <- list(Year = Years, Fleet = Name)
  IndicesData(Name = Name, Value = Value, CV = MakeCV(Value, CV), Units = Units)
}

# Compositions of all fleets, with NA for the fleets and years without samples
MakeComps <- function(object, Fleets, Sampled, Keep, Units) {
  Value <- array(NA_real_, c(length(Years), length(Fleets), dim(object@Value)[3]),
                 c(list(Year = Years, Fleet = Fleets), dimnames(object@Value)[3]))
  Value[Years %in% Keep, Sampled, ] <- object@Value[Years %in% Keep, Sampled, ]
  Classes <- object@Classes
  if (is.list(Classes)) Classes <- stats::setNames(rep(Classes[Sampled], length(Fleets)), Fleets)
  CompData(Name = Fleets, Value = Value, Classes = Classes, Units = Units)
}

MakeLandings <- function(object, CV) {
  Value <- signif(object@Value, 4)
  CatchData(Name = colnames(Value), Value = Value, CV = MakeCV(Value, CV), Units = rep("t", ncol(Value)))
}

## ---- ex-data-true-values ----
# Values of the operating model that are listed in the documentation of each object
TrueValues <- function(Hist) {
  SB0  <- Hist@Unfished@Equilibrium@SBiomass[1, 1, 1]
  Last <- \(x) x$Value[x$Year == max(Years)]
  signif(c(R0      = Hist@OM@Stock[[1]]@SRR@R0[1],
           SB0     = SB0,
           SB_SB0  = Hist@SBiomass[1, 1, length(Years)] / SB0,
           SB_SBMSY = Last(SB_SBMSY(Hist)),
           F_FMSY  = Last(F_FMSY(Hist)),
           FMSY    = FMSY(Hist)[1],
           MSY     = MSYLandings(Hist)[1]), 3)
}

## ---- ex-data-rich-om ----
DataRichLH <- list(MaxAge = 20, Linf = 100, K = 0.25, t0 = -0.5, M = 0.3, L50 = 60, h = 0.8, SD = 0.4)

DataRichStock <- do.call(MakeStock, c(list(Name = "Example Stock", R0 = 5000, Final = 0.35), DataRichLH))
DataRichFleet <- MakeFleet("Trawl", c(0, 0.3, 0.6, 0.8, 1), c(0.02, 0.4, 1, 0.9, 0.6), L5 = 25, LFS = 45)

## ---- ex-data-rich-obs ----
DataRichExObs <- Obs("DataRichExData")
Landings(DataRichExObs)      <- CatchObs(CV = 0.05, Bias = 1)
Survey(DataRichExObs)        <- IndicesObs(CV = 0.15, Selectivity = "Biomass", AC = 0)
LandingsAtAge(DataRichExObs) <- CompObs(SampleSize = 200, ESS = 200, Theta = 1)

## ---- ex-data-rich-create ----
DataRichHist <- SimulateData(DataRichStock, DataRichFleet, DataRichExObs, Seed = 101)
Simulated    <- Data(DataRichHist)[[1]][[1]]

DataRichExData <- Data(
  Name          = "Example Stock",
  Region        = "Simulated data",
  Years         = Years,
  LifeHistory   = do.call(MakeLifeHistory, c(list(object = LifeHistoryData()), DataRichLH)),
  Landings      = MakeLandings(Simulated@Landings, CV = 0.05),
  Survey        = MakeIndex(Simulated@Survey, "Trawl Survey", Keep = 1996:2025, CV = 0.15, Units = "Biomass"),
  LandingsAtAge = MakeComps(Simulated@LandingsAtAge, "Trawl", "Trawl", Keep = 2001:2025, Units = "years")
)

## ---- ex-data-rich-true ----
TrueValues(DataRichHist)

## ---- ex-data-two-fleet-om ----
TwoFleetLH <- list(MaxAge = 30, Linf = 80, K = 0.15, t0 = -0.5, M = 0.15, L50 = 42, h = 0.7, SD = 0.5)

TwoFleetStock <- do.call(MakeStock, c(list(Name = "Example Two-Fleet Stock", R0 = 2000, Final = 0.3), TwoFleetLH))
TwoFleetFleets <- list(
  Longline = MakeFleet("Longline", c(0, 0.4, 0.7, 1), c(0.02, 0.7, 1, 0.8), L5 = 35, LFS = 52),
  Trawl    = MakeFleet("Trawl", c(0, 0.3, 0.6, 1), c(0.02, 0.2, 1, 0.5), L5 = 20, LFS = 40)
)

## ---- ex-data-two-fleet-obs ----
LonglineObs <- Obs("Longline")
Landings(LonglineObs)       <- CatchObs(CV = 0.05, Bias = 1)
CPUE(LonglineObs)           <- IndicesObs(CV = 0.2, AC = 0)
Survey(LonglineObs)         <- IndicesObs(CV = 0.2, Selectivity = "Biomass", AC = 0)
LandingsAtSize(LonglineObs) <- CompObs(SampleSize = 300, ESS = 300, Theta = 1)

TrawlObs <- Obs("Trawl")
Landings(TrawlObs) <- CatchObs(CV = 0.1, Bias = 1)

## ---- ex-data-two-fleet-create ----
TwoFleetHist <- SimulateData(TwoFleetStock, list(TwoFleetFleets), list(list(LonglineObs, TrawlObs)), Seed = 102,
                             CatchFrac = list(`Example Two-Fleet Stock` = matrix(c(0.6, 0.4), 1, 2)))
Simulated    <- Data(TwoFleetHist)[[1]][[1]]

TrawlExploitation <- ExploitationData()
Selectivity(TrawlExploitation) <- Selectivity(Pars = list(L5 = 20, LFS = 40, Vmaxlen = 1))

TwoFleetExData <- Data(
  Name           = "Example Two-Fleet Stock",
  Region         = "Simulated data",
  Years          = Years,
  LifeHistory    = do.call(MakeLifeHistory, c(list(object = LifeHistoryData()), TwoFleetLH)),
  Exploitation   = list(Trawl = TrawlExploitation),
  Landings       = MakeLandings(Simulated@Landings, CV = 0.1),
  CPUE           = MakeIndex(Simulated@CPUE, "Longline", Keep = 1996:2025, CV = 0.2, Units = "Biomass"),
  Survey         = MakeIndex(Simulated@Survey, "Trawl Survey", Keep = seq(1999, 2025, by = 2), CV = 0.2, Units = "Biomass"),
  LandingsAtSize = MakeComps(Simulated@LandingsAtSize, c("Longline", "Trawl"), "Longline", Keep = c(2004:2012, 2015:2025), Units = "cm")
)

## ---- ex-data-two-fleet-true ----
TrueValues(TwoFleetHist)

## ---- ex-data-limited-om ----
DataLimitedLH <- list(MaxAge = 12, Linf = 45, K = 0.4, t0 = -0.3, M = 0.5, L50 = 25, h = 0.75, SD = 0.3)

DataLimitedStock <- do.call(MakeStock, c(list(Name = "Example Data-Limited Stock", R0 = 8000, Final = 0.3), DataLimitedLH))
DataLimitedFleet <- MakeFleet("Handline", c(0, 0.5, 0.8, 1), c(0.05, 0.6, 1, 1), L5 = 15, LFS = 25)

## ---- ex-data-limited-obs ----
DataLimitedObs <- Obs("DataLimitedExData")
Landings(DataLimitedObs) <- CatchObs(CV = 0.1, Bias = 1)
Survey(DataLimitedObs)   <- IndicesObs(CV = 0.25, Selectivity = "Biomass", AC = 0)

## ---- ex-data-limited-create ----
DataLimitedHist <- SimulateData(DataLimitedStock, DataLimitedFleet, DataLimitedObs, Seed = 103)
Simulated       <- Data(DataLimitedHist)[[1]][[1]]

HandlineExploitation <- ExploitationData()
Selectivity(HandlineExploitation) <- Selectivity(Pars = list(L5 = 15, LFS = 25, Vmaxlen = 1))

DataLimitedExData <- Data(
  Name         = "Example Data-Limited Stock",
  Region       = "Simulated data",
  Years        = Years,
  LifeHistory  = do.call(MakeLifeHistory, c(list(object = LifeHistoryData()), DataLimitedLH)),
  Exploitation = list(Handline = HandlineExploitation),
  Landings     = MakeLandings(Simulated@Landings, CV = 0.1),
  Survey       = MakeIndex(Simulated@Survey, "Survey", Keep = 2001:2025, CV = 0.25, Units = "Biomass")
)

## ---- ex-data-limited-true ----
TrueValues(DataLimitedHist)

## ---- save object ----
usethis::use_data(DataRichExData, TwoFleetExData, DataLimitedExData, overwrite = TRUE)
