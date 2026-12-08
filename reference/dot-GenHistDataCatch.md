# Generate Historical Catch Data

Internal function to generate simulated historical fleet catch (landings
or discards) when real observations are not available.

## Usage

``` r
.GenHistDataCatch(
  x,
  Data,
  Hist,
  HistYears,
  i,
  stocks,
  FleetNames,
  defaultCV = .DefaultDataCV(Hist, type),
  type = c("Landings", "Discards")
)
```

## Arguments

- x:

  Integer index of the simulation replicate.

- Data:

  Existing `data` object from `OM@Data`.

- Hist:

  A `hist` class object.

- HistYears:

  Numeric vector of historical years.

- i:

  Integer index of the stock complex.

- stocks:

  Integer vector of stock indices in the complex.

- FleetNames:

  Character vector of fleet names.

- defaultCV:

  Numeric default coefficient of variation applied when no
  fleet-specific CV is provided. Default `SimControl(DataCV)`.

- type:

  Character. Either `"Landings"` or `"Discards"`.

## Value

A [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
object with:

- `@Name`: character vector of fleet names

- `@Value`: `[nYear x nFleet]` array of observed catch

- `@CV`: `[nYear x nFleet]` array of reported CVs

- `@Units`: per-fleet units, from
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
  `@Units` where defined, otherwise `"Biomass"`

## Details

### Early Exit Conditions

The function returns `slot(Data, type)` unchanged in two cases:

- **Real data exist**: `slot(Data, type)` is already populated
  (`!EmptyObject(slot(Data, type))`).

- **No observation structure defined**: every fleet's
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
  object is a default (unconditioned) object, as determined by
  [`isNewObject()`](https://msetool.openmse.com/reference/isNewObject.md).

### True Catch Aggregation

Before applying observation error, true catch for replicate `x` is
aggregated over the stocks within the complex. The source depends on
whether each fleet's `CatchObs@Units` is a count or a mass unit:

- `"Number"`: `Hist@LandingsAtAge` or `Hist@DiscardsAtAge` (selected by
  `type`), summed over age and area.

- `"Biomass"`: the landed or discarded biomass `Hist@Landings` or
  `Hist@Discards` (selected by `type`), subset to `HistYears`.

`Units` that are not a recognized catch unit raise an error. Units
default to `"Biomass"` unless specified in the
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
object.

### Observation Error Model

For each fleet with a non-empty
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
object, observed catch is generated as:

\$\$\tilde{C}\_{t} = C\_{t} \cdot b \cdot \varepsilon\_{t}\$\$

- \\C\_{t}\\ — true aggregated catch in year \\t\\ (see above)

- \\b\\ — multiplicative bias for replicate `x` (`catchobs@Bias[x]`);
  see [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)

- \\\varepsilon\_{t}\\ — lognormal error multiplier for replicate `x`,
  year \\t\\ (`catchobs@Error[x, t]`); see
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)

The `Error` array is subset to `HistYears` only before multiplication,
dropping any years outside the historical period.

### CV Handling

CVs are set from the
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
`DataCV` where defined, otherwise `defaultCV`.

### Obs Structure

Observation parameters are accessed via:

    Hist@OM@Obs[[i]][[fl]]  # obs object; slot selected by `type`

where `i` is the stock complex index and `fl` the fleet index. The
relevant
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) slots
are:

- `@Bias[x]`: per-replicate multiplicative bias

- `@Error[x, t]`: per-replicate, per-year lognormal error multiplier

- `@Units`: catch units, propagated to the output
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)

See [obs](https://msetool.openmse.com/reference/obs-class.md) and
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) for
full slot documentation.

## See also

[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md)
