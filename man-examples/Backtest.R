\donttest{
OM <- SingleStockOM
nSim(OM) <- 4
Hist <- Simulate(OM)

# history ends 10 years earlier; projection covers the realised years
BT <- Backtest(Hist, CurrentYear = CurrentYear(Hist) - 10, pYear = 10)

MSE <- Project(BT, MPs = list(Realised = RealisedMP(Hist),
                              CurrentCatch = CurrentCatch))
SBiomass(MSE)
}
