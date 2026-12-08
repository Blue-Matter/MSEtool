# The `stocktargeting` S4 Class

The `stocktargeting` object defines the properties of a fleet's ability
to selectively target individual stocks in a mixed-stock fishery.
Targeting weights scale the effective fishing effort of each fleet
toward or away from each stock relative to the fleet mean.

## Slots

- `Mean`:

  `array[sim, stock, fleet]`. Mean targeting weight for each simulation,
  stock, and fleet. Values of 1 indicate neutral (equal) targeting
  across stocks.

- `Covariance`:

  `array[sim, stock_i, stock_j, fleet]`. Log-space residual covariance
  matrix of targeting weights for each fleet and simulation. Diagonal
  entries represent per-stock variance; off-diagonal entries represent
  co-variation in targeting between pairs of stocks. In projections, a
  fleet's targeting of each complex is kept within two standard
  deviations of its mean; a variance of zero holds the targeting at its
  mean.

- `AC`:

  `array[sim, stock, fleet]`. Lag-1 autocorrelation of log targeting
  deviations for each simulation, stock, and fleet. Not used.

- `Targeting`:

  `array[sim, stock, fleet, year]`. Realised targeting deviations in
  normal space. For each fleet and year, values represent each stock's
  share of effective fishing effort relative to the fleet mean. Values
  greater than 1 indicate preferential targeting; values less than 1
  indicate avoidance.

- `Misc`:

  `list`. Reserved for additional information or user-defined
  extensions. Not used internally.

## See also

openMSE Technical Manual: [Stock
Targeting](https://docs.openmse.com/tech-stock-targeting.html)
