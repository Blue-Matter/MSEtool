# Generate Historical Fishing Effort Data

Internal function to generate simulated historical fleet effort when
real observations are not available.

## Usage

``` r
.GenHistDataEffort(
  x,
  Data,
  Hist,
  HistYears,
  i,
  stocks,
  FleetNames,
  defaultCV = .DefaultDataCV(Hist, "Effort")
)
```

## Arguments

- x:

  Integer index of the simulation replicate to extract.

- Data:

  Existing `data` object from `OM@Data`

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

## Value

An
[effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
object with:

- `@Name`: character vector of fleet names

- `@Value`: `[nYear x nFleet]` array of observed effort

- `@CV`: `[nYear x nFleet]` array of reported CVs

- `@Units`: per-fleet units, from
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
  `@Units` where defined, otherwise `"unitless"`

## Details

### Early Exit Conditions

The function returns `Data@Effort` unchanged in two cases:

- **Real data exist**: `Data@Effort` is already populated
  (`!EmptyObject(Data@Effort)`).

- **No observation structure defined**: every fleet's
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
  object is a default (unconditioned) object, as determined by
  [`isNewObject()`](https://msetool.openmse.com/reference/isNewObject.md).

Fleets without an
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
object receive `NA` effort values; only fleets with a configured
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md) have
simulated effort generated.

### Observation Error Model

For each fleet with a non-empty
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
object, observed effort is generated as:

\$\$\tilde{E}\_{t} = E\_{t} \cdot b \cdot \varepsilon\_{t}\$\$

- \\E\_{t}\\ — true OM effort in year \\t\\ (`Hist@Effort[x, t, fl]`)

- \\b\\ — multiplicative bias for replicate `x` (`effortobs@Bias[x]`);
  see
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)

- \\\varepsilon\_{t}\\ — lognormal error multiplier for replicate `x`,
  year \\t\\ (`effortobs@Error[x, t]`); see
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)

The `Error` array is subset to `HistYears` only before multiplication,
dropping any years outside the historical period.

### CV Handling

CVs are set from the
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
`DataCV` where defined, otherwise `defaultCV`.

### Obs Structure

Observation parameters are accessed via:

    Hist@OM@Obs[[i]][[fl]]@Effort  # returns an effortobs object

where `i` is the stock complex index and `fl` the fleet index. The
relevant
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md)
slots are:

- `@Bias[x]`: per-replicate multiplicative bias

- `@Error[x, t]`: per-replicate, per-year lognormal error multiplier

- `@Units`: effort units propagated to the output
  [effortdata](https://msetool.openmse.com/reference/effortdata-class.md)

See [obs](https://msetool.openmse.com/reference/obs-class.md) and
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md) for
full slot documentation.

## See also

[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
[obs](https://msetool.openmse.com/reference/obs-class.md)
