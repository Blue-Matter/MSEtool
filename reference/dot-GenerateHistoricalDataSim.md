# Generate Historical Data for a Single Simulation

Internal function to generate historical data for a single simulation

## Usage

``` r
.GenerateHistoricalDataSim(
  sim,
  Hist,
  HistYears,
  nArea,
  FleetNames,
  StockNames,
  silent = FALSE,
  id = NULL,
  Observed = NULL,
  AreaViews = NULL
)
```

## Arguments

- sim:

  Integer index of the simulation

- Hist:

  Operating model history object

- HistYears:

  Numeric vector of historical years

- nArea:

  Integer number of spatial areas

- FleetNames:

  Character vector of fleet names

- StockNames:

  Character vector of stock names

- silent:

  Logical; if `TRUE`, suppress progress bars and status messages

- id:

  Optional progress bar ID from
  [`cli::cli_progress_bar`](https://cli.r-lib.org/reference/cli_progress_bar.html)

- Observed:

  Observed life history and exploitation of all sims from
  `.GenerateObservedBiology()`

- AreaViews:

  Area views of `Hist` from `.HistAreaViews()`, a list by area, when any
  obs generates data by area; otherwise `NULL`

## Value

A list of `data` objects for each stock complex, containing simulated
historical values for effort, catch, and indices

## Details

Applies the appropriate observation bias, error, and selectivity for
each data type and updates metadata such as names, years, and seasons.
