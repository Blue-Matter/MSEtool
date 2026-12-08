# Import a WHAM Assessment into an Operating Model

`ImportWHAM()` imports a stock assessment fitted with the Woods Hole
Assessment Model (`wham` R package,
<https://github.com/timjmiller/wham>, version 2.0 or later) and converts
it into an operating model
([`OM()`](https://msetool.openmse.com/reference/OM.md)) with
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).
The fitted model (the list returned by `wham::fit_wham()`) is used
directly; `wham` does not need to be installed.

## Usage

``` r
ImportWHAM(
  x,
  Name = NULL,
  StockName = NULL,
  FleetNames = NULL,
  IndexNames = NULL,
  WeightUnits = "kg",
  NumberUnits = 1000,
  ProcError = NULL,
  RecSD = NULL,
  RecAC = NULL,
  incData = TRUE,
  silent = FALSE,
  ...
)
```

## Arguments

- x:

  A fitted WHAM model, or a path to an `.rds` or `.rda`/`.RData` file
  containing one.

- Name:

  Character. Name of the OM. Defaults to the WHAM `model_name`.

- StockName:

  Character. Name of the stock. Defaults to the WHAM stock name.

- FleetNames, IndexNames:

  Optional character vectors of fleet and index names. Default the WHAM
  `fleet_names` and `index_names`.

- WeightUnits:

  Character. Units of the WHAM weight-at-age (`Weight@Units`). Default
  `"kg"`.

- NumberUnits:

  Numeric. Scale of the WHAM numbers-at-age (`SRR@Units`). Default
  `1000`. Used only for labels.

- ProcError:

  Character or `NULL`. See *Process error* and
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).

- RecSD, RecAC:

  Optional numeric. Standard deviation and lag-1 autocorrelation of log
  recruitment deviations for the projections.

- incData:

  Logical. Include the observed data in `OM@Data`?

- silent:

  Logical. Suppress messages?

- ...:

  Additional arguments passed to
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md),
  e.g., `nSim`, `pYear`, `Seed`, `MPStartYear`, `InterimAdvice`,
  `Interval`.

## Value

An [om](https://msetool.openmse.com/reference/om-class.md) object.

## Details

The numbers-at-age (`rep$NAA`), fishing mortality-at-age (`rep$FAA`),
natural mortality-at-age (`rep$MAA`), and predicted catch-at-age
(`rep$pred_CAA`) are taken from the fitted model, with the spawning
weight-at-age (`waa` at `waa_pointer_ssb`), maturity-at-age (`mature`),
and fleet weight-at-age (`waa` at `waa_pointer_fleets`) from the model
data. Spawning biomass is calculated at `fracyr_SSB` of the year. The
last age class is a plus group. Projection years added by
`wham::project_wham()` are not imported.

Models with more than one stock, region, or season are not supported.

### Process error

With recruitment random effects only (`NAA_re$sigma = "rec"`) or no
random effects, the numbers-at-age after the first age class follow from
F and M, and the OM reproduces the WHAM numbers-at-age with
`ProcError = "none"`. With random effects on all ages (`"rec+1"`),
`ProcError = "N"` applies the WHAM process error as deviations in the OM
numbers-at-age
([`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)),
so the OM reproduces the numbers-at-age, catch-at-age and F. The
projection deviations have the WHAM standard deviation of each age class
(the marginal standard deviation, including AR(1) autocorrelation in
ages and years) and autocorrelation in years. The default
`ProcError = NULL` selects between these. See
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).

### Stock-recruitment relationship

WHAM predicts the recruitment of the first age class in year \\y\\ from
the spawning biomass in year \\y - 1\\, whatever the first age, so the
OM recruitment lag is one year (`SRR@SpawnLag = 1`). The recruitment
model (`recruit_model`) is imported as:

- `3`, Beverton-Holt: \\R = a S / (1 + b S)\\, with the WHAM `a` and `b`
  as `alpha` and `beta`.

- `4`, Ricker: \\R = a S e^{-b S}\\.

- `2`, mean recruitment: constant recruitment \\R_0\\ = the WHAM mean
  recruitment, as a
  [`HockeyStick()`](https://msetool.openmse.com/reference/SRRModels.md)
  with the hinge at 0.1% of the unfished spawning biomass.

- `1`, random walk or fixed-effect recruitment: as for `2`, with \\R_0\\
  the mean historical recruitment.

Stock-recruitment parameters that vary among years (e.g., with an
environmental covariate) are taken from the final historical year; the
historical recruitment deviations reproduce the WHAM recruitment.

The projection recruitment deviations have the WHAM recruitment standard
deviation (the marginal standard deviation, including AR(1)
autocorrelation in years) and autocorrelation, unless `RecSD` or `RecAC`
are provided. Without recruitment random effects they are calculated
from the historical deviations. The projection deviations have a mean of
1, so the stock-recruitment relationship gives the mean recruitment, as
in WHAM with process-error bias correction
(`bias_correct_process = TRUE`).

### Data

If `incData = TRUE`, the data used in the fit are added to `OM@Data`.
Years not used in the WHAM likelihood are `NA`. CVs are calculated from
the WHAM log-scale standard deviations (\\CV = \sqrt{e^{\sigma^2} -
1}\\).

- Landings: aggregate catch by fleet (`agg_catch`).

- Survey: abundance indices (`agg_indices`), with units from
  `units_indices` (biomass or numbers), timing from `fracyr_indices`,
  and selectivity-at-age from the WHAM catchability-at-age (`rep$QAA`)
  relative to its maximum in each year. Index biomass is calculated with
  the stock weight-at-age.

- `LandingsAtAge` and `SurveyAtAge`: age compositions multiplied by the
  effective sample sizes (`catch_Neff`, `index_Neff`). Index
  compositions in biomass are converted to numbers with the index
  weight-at-age.

## See also

[`Import()`](https://msetool.openmse.com/reference/Import.md),
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md),
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)

openMSE Technical Manual: [Importing
WHAM](https://docs.openmse.com/om-import.html#sec-om-import-wham)
