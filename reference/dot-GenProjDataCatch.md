# Generate Projected Catch Data

Internal function to append one year of simulated observed catch to the
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
object of every simulation during the projection period.

## Usage

``` r
.GenProjDataCatch(
  Proj,
  DataYear,
  YearsAll,
  i,
  stocks,
  nSim,
  type = c("Landings", "Discards")
)
```

## Arguments

- Proj:

  A `hist` class object used in the projection.

- DataYear:

  Numeric. The calendar year to generate data for.

- YearsAll:

  Numeric vector of all calendar years spanning the historical and
  projection periods.

- i:

  Integer index of the stock complex.

- stocks:

  Integer vector of stock indices used to subset catch-at-age arrays.

- nSim:

  Integer. Number of simulation replicates.

- type:

  Character. Either `"Landings"` or `"Discards"`.

## Value

A list of length `nSim` of
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
objects, each with `DataYear` appended to `@Value` and `@CV`:

- `@Value`: `[nYear+1 x nFleet]` array of observed catch

- `@CV`: `[nYear+1 x nFleet]` array of CVs

## Details

### Early Exit Conditions

The existing `CatchData` of every simulation is returned unchanged in
two cases, both evaluated on simulation 1
(`slot(Proj@Data[[1]][[i]], type)`):

- **No catch data exist**: the object is empty
  (`EmptyObject(CatchData)`). Catch was not simulated historically, so
  projection data are not generated.

- **Year already present**: `DataYear` is already a row in
  `CatchData@Value`, indicating this year has been appended previously.

### True Catch Aggregation

True catch in `DataYear` is summed over the stocks in `stocks`, from a
source that depends on `CatchData@Units[fl]`:

- `"Number"`: `Proj@LandingsAtAge` or `Proj@DiscardsAtAge` (selected by
  `type`), summed over age and area.

- `"Biomass"`: the landed or discarded biomass `Proj@Landings` or
  `Proj@Discards` (selected by `type`).

### Value Resolution

For each fleet, the new observed value is resolved in order of
precedence:

- **OM data present**: if `Proj@OM@Data[[i]]` contains a pre-computed
  value for `type` in year `DataYear`, it is used for all simulations
  without applying observation error.

- **Stochastic**: otherwise, the aggregated true catch is multiplied by
  bias and error from the
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
  object:

\$\$\tilde{C}\_{x,t} = C\_{x,t} \cdot b_x \cdot \varepsilon\_{x,t}\$\$

- \\C\_{x,t}\\ — true aggregated catch for replicate \\x\\ in `DataYear`

- \\b_x\\ — multiplicative bias (`catchobs@Bias[x]`); see
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)

- \\\varepsilon\_{x,t}\\ — lognormal error multiplier
  (`catchobs@Error[x, t]`); see
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)

`Bias` and `Error` with fewer rows than `nSim` are recycled from their
last row.

The CV for the new year, per simulation, is the CV supplied for the year
in `OM@Data`, else the
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md)
`DataCV`, else the last CV in that simulation's existing
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
object, else `SimControl(DataCV)`.

### Obs Structure

Observation parameters are accessed via:

    Proj@OM@Obs[[i]][[fl]]  # obs object; slot selected by `type`

where `i` is the stock complex index and `fl` the fleet index. The
relevant
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) slots
are:

- `@Bias[x]`: per-replicate multiplicative bias

- `@Error[x, t]`: per-replicate, per-year lognormal error multiplier

See [obs](https://msetool.openmse.com/reference/obs-class.md) and
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) for
full slot documentation.

### Appending

The new year's `Value` and `CV` arrays (dimensions `[1 x nFleet]`) are
bound to each simulation's existing arrays along the year dimension
using `abind::abind(..., along = 1)`, preserving dimension names.

## See also

[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md)
