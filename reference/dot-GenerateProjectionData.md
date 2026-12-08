# Generate Fishery Data for a single projection time step

Internal wrapper function to generate projection fishery data for a
single timestep. Existing data will not be replaced with simulated data

## Usage

``` r
.GenerateProjectionData(Proj, Year, YearsHist, YearsProj, DataYear = NULL)
```

## Arguments

- Proj:

  A `hist` object populated with fishery dynamics up to `Year`

- Year:

  The 'current' year when the function is being called

- YearsHist:

  Numeric vector of historical years

- YearsProj:

  Numeric vector of projection years

- DataYear:

  The year to generate data for. Defaults to the time-step before
  `Year`.

  By default, generates data up to the time-step before `Year`:

  - `YearsAll <- c(YearsHist, YearsProj)`

  - `TSIndex <- match(Year, YearsAll) - 1`

  - `DataYear <- YearsAll[TSIndex]`

## Value

Updated `hist` object with `Hist@Data` updated with the simulated data
