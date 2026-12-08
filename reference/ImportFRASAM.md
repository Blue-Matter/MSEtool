# Import a frasam Assessment into an Operating Model

`ImportFRASAM()` imports a stock assessment fitted with the `frasam` R
package (<https://github.com/ShotaNishijima/frasam>), a state-space
age-structured assessment model, and converts it into an operating model
([`OM()`](https://msetool.openmse.com/reference/OM.md)) with
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).
The fitted object (class `sam`, as returned by `frasam::sam()`, with
elements `naa`, `faa`, `caa`, and `input`) is used directly; `frasam`
does not need to be installed.

## Usage

``` r
ImportFRASAM(
  x,
  Scenario = NULL,
  Name = NULL,
  StockName = "Stock",
  FleetName = "Fishery",
  SurveyNames = NULL,
  WeightScale = 1000,
  NumberUnits = 1e+06,
  ProcError = "N",
  RecSD = NULL,
  RecAC = NULL,
  incData = TRUE,
  silent = FALSE,
  ...
)
```

## Arguments

- x:

  A fitted `frasam` object, or a path to an `.rda`/`.RData` or `.rds`
  file containing one (or a list of them, in which case `Scenario`
  selects one).

- Scenario:

  Character or integer. Selects the fit when `x` is a list of `frasam`
  fits.

- Name:

  Character. Name of the OM. Defaults to `Scenario`.

- StockName, FleetName:

  Character. Names of the stock and fleet.

- SurveyNames:

  Optional character vector of index names. Defaults to the row names of
  `input$dat$index`, or `Index1`, `Index2`, ...

- WeightScale:

  Numeric. Weight-at-age is divided by this value. Default `1000` (g to
  kg).

- NumberUnits:

  Numeric. Scale of the `frasam` numbers-at-age (`SRR@Units`). Default
  `1e6` (millions of fish). Used only for labels.

- ProcError:

  Character. See
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).
  Default `"N"`.

- RecSD, RecAC:

  Optional numeric. Standard deviation and lag-1 autocorrelation of log
  recruitment deviations for the projections. Default calculated from
  the historical recruitment deviations.

- incData:

  Logical. Include observed catch and indices in `OM@Data`?

- silent:

  Logical. Suppress messages?

- ...:

  Additional arguments passed to
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md),
  e.g., `nSim`, `pYear`, `Seed`, `MPStartYear`, `Interval`.

## Value

An [om](https://msetool.openmse.com/reference/om-class.md) object.

## Details

The numbers-at-age (`naa`), fishing mortality-at-age (`faa`), predicted
catch-at-age (`caa`), and the natural mortality, weight, and
maturity-at-age (`input$dat`) are taken from the fitted model.
Weight-at-age is divided by `WeightScale` (default `1000`, i.e., g to
kg), so that with numbers in millions, biomass is in thousand tonnes.
Spawning biomass is calculated at the beginning of the year
(`SpawnTimeFrac = 0`), as in `frasam`.

### Process error

`frasam` estimates process error in the survival of all age classes, so
the default `ProcError = "N"` applies it as deviations in the OM
numbers-at-age
([`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)),
and the OM reproduces the `frasam` numbers-at-age, catch-at-age and F.
The projection deviations have the standard deviation and
autocorrelation of the historical deviations of each age class. See
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).

### Stock-recruitment relationship

The `frasam` stock-recruitment parameters (`rec.par`, \\a\\ and \\b\\)
are converted to the units of the OM. `frasam` predicts recruitment from
\\S' = SSB / s\\, the spawning biomass divided by `input$scale` (\\s\\),
in units of `input$scale_number` (\\s_N\\):

- Beverton-Holt (`SR = "BH"`): \\R / s_N = a S' / (1 + b S')\\.

- Ricker (`"RI"`): \\R / s_N = a S' e^{-b S'}\\.

- Hockey-stick (`"HS"`): \\R / s_N = a \min(S', b)\\, imported as
  [`HockeyStick()`](https://msetool.openmse.com/reference/SRRModels.md)
  with plateau \\R_0 = s_N a b\\ and hinge \\b\\.

- Smooth hockey-stick (`"Mesnil"`, Mesnil and Rochet 2010): \\R / s_N =
  (a/2) (S' + \sqrt{b^2 + \gamma^2/4} - \sqrt{(S' - b)^2 +
  \gamma^2/4})\\, with \\\gamma\\ = `input$gamma`. Imported as
  [`HockeyStick()`](https://msetool.openmse.com/reference/SRRModels.md)
  with plateau \\R_0 = s_N (a/2) (b + \sqrt{b^2 + \gamma^2/4})\\, hinge
  \\b\\ and smoothing parameter \\\gamma\\.

The `frasam` random walk, constant, and proportional recruitment models
are not supported.

### Data

If `incData = TRUE`, the observed catch (sum of the observed
catch-at-age multiplied by weight-at-age, divided by `WeightScale`) and
the abundance indices are added to `OM@Data`. Index CVs are the `frasam`
observation error standard deviations (`sigma`). The index type
(`input$abund`) determines the index selectivity and units:

- `"N"`: numbers of fish in ages `min.age` to `max.age`.

- `"SSB"`: spawning biomass.

- `"B"`: total biomass.

- `"Bf"`: biomass vulnerable to a fleet, with selectivity equal to the
  fishing mortality-at-age multiplied by the catch share at age
  (`input$catch_prop`), relative to its mean (`sel.def = "mean"`) or
  maximum across ages.

The `frasam` catchability power (`b`) is the index `Beta`. Indices of
other types are imported as biomass indices with a warning.

## See also

[`Import()`](https://msetool.openmse.com/reference/Import.md),
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md),
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)

openMSE Technical Manual: [Import OM from a Stock
Assessment](https://docs.openmse.com/om-import.html), [Process
Error](https://docs.openmse.com/om-import.html#sec-om-import-procerror)
