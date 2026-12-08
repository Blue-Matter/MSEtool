# Convert Between Legacy `Data` and New `data` Classes

Converts a legacy
[Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
object to the current
[data](https://msetool.openmse.com/reference/data-class.md), or a
[data](https://msetool.openmse.com/reference/data-class.md) object (or
list of [data](https://msetool.openmse.com/reference/data-class.md)
objects, one per simulation) to a legacy
[Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
object. Direction is determined automatically from the class of `x`.

## Usage

``` r
ConvertData(x, Seasons = 1, sim = 1, silent = FALSE)
```

## Arguments

- x:

  A
  [Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
  object, a [data](https://msetool.openmse.com/reference/data-class.md)
  object, or a `list` of
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  (one per simulation, to be combined into a single multi-sim legacy
  `Data` object via
  [`joinData()`](https://msetool.openmse.com/reference/joinData.md)).

- Seasons:

  Integer. Number of seasons per year. Only used when converting legacy
  `Data` -\> `data`. Default `1`.

- sim:

  Integer. Simulation index to extract from the legacy object. Only used
  when converting legacy `Data` -\> `data`. Default `1`.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

- Legacy `Data` -\> `data`: a
  [data](https://msetool.openmse.com/reference/data-class.md) object
  populated from simulation `sim` of `x`.

- `data` (or list of `data`) -\> legacy `Data`: a
  [Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
  object with `nsim` equal to `1` (single `data` object) or `length(x)`
  (list of `data` objects).

## Details

### Legacy `Data` -\> `data`

Legacy `Data` objects do not distinguish between landings and discards.
`Data@Cat` is mapped to `Landings` only; `Discards` will be empty in the
resulting [data](https://msetool.openmse.com/reference/data-class.md)
object. If `Data@Cat` represents total removals, the `Discards` slot
must be populated manually after conversion.

`Ind`, `SpInd`, `VInd`, and every column of `AddInd` become indices in
`data@Survey`. The tracked biomass component (total, spawning,
vulnerable) is recorded in `Survey@Misc$IndexType`, and `AddIunits` sets
the `Units` of each `AddInd` index (`Ind`, `SpInd`, and `VInd` are
`"Biomass"`). `FMSY_M` is converted to an absolute `Reference@FMSY` via
`FMSY_M * Mort`. Slots with no structural equivalent anywhere in `data`
(`ML`, `Lc`, `Lbar`, `Abun`, `SpAbun`, `BMSY_B0`, `Bref`, `Rec`, `AvC`,
`Dt`, `Ref`, `Ref_type`) are stashed under
`data@Misc`/`data@Reference@Misc` rather than dropped.

### `data` -\> Legacy `Data`

A [data](https://msetool.openmse.com/reference/data-class.md) object
holds a single realization (no `Sim` dimension), so the result always
has `nsim = 1` - callers of a legacy MP must use `x = 1`. Multi-fleet
time series and composition data are aggregated to the single-fleet
legacy shape (landings + discards summed across fleets for `Cat`; effort
summed across fleets; age/size composition summed across fleets, with
size-composition bins rebinned onto a common grid first). When multiple
`CPUE`/`Survey` indices are present, one is selected for `Data@Ind`
(`Survey` preferred over `CPUE`, then most complete, then longest span).
Slots with no equivalent in `data` (see `Data@Misc$UnmappedSlots` on the
result) are left `NA`. Every lossy or approximated mapping is recorded
in `Data@Log` (see
[`Log()`](https://msetool.openmse.com/reference/Log.md)).

`FMSY_M` is `Reference@FMSY` divided by `Mort`, `BMSY_B0` is
`Reference@SBMSY` divided by the unfished spawning biomass
(`Reference@Misc$SB0`), and `Cref` is `Reference@MSYLandings` when
`Landings@Ref` is not set. `ML`, `Lc` (modal length) and `Lbar` (mean
length above `Lc`) are calculated from `CAL`, `AvC` is the mean of
`Cat`, and `Dt` is `Dep`. Years with a missing `CV_Cat` take the mean of
the other years. Life-history CVs not given in `data` keep the legacy
`Data` defaults.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`joinData()`](https://msetool.openmse.com/reference/joinData.md)

## Examples

``` r
data_new <- ConvertData(China_rockfish, sim = 1)
#> → Converting object of class <Data> (Simulation 1) to class <data>.
Data_again <- ConvertData(data_new)
#> → Converting object of class <data> to class <Data> (nsim = 1).
```
