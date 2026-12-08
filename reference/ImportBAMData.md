# Import BAM Assessment Data into an Operating Model

Populates the `Data` and `Obs` slots of an
[om](https://msetool.openmse.com/reference/om-class.md) object with
observed time-series data extracted from a BAM stock assessment.
Landings, discards, fleet CPUE indices, and independent survey indices
are imported and stored in the appropriate
[data](https://msetool.openmse.com/reference/data-class.md) sub-objects.
Survey selectivity schedules are stored in the corresponding
[obs](https://msetool.openmse.com/reference/obs-class.md) objects so
that the data object holds the observed values and the obs object
records how those data were generated.

## Usage

``` r
ImportBAMData(
  OM,
  BAMdata,
  SurveyNames = NULL,
  UnitsLandings = NULL,
  UnitsDiscards = NULL,
  DiscFleets = NULL
)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- BAMdata:

  A named list returned by
  [`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md)
  or directly from the `bamExtras` pacakge.

- SurveyNames:

  A character vector of user-facing names for survey indices detected in
  `BAMdata` (i.e. `U.*` columns not matched to any fleet name, excluding
  discard indices). Must have the same length as the number of such
  surveys detected. If `NULL`, names are derived from the BAM column
  names directly.

- UnitsLandings:

  Optional named character vector or list mapping fleet names to unit
  strings. Names must be a subset of
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md).
  Supported unit strings:

  - `"1000 lb"`: converts from thousands of pounds to kg.

  - `"1000 n"`: multiplies by 1,000 (numbers in thousands). Fleets not
    named here (all fleets if `NULL`) have their units detected from
    `BAMdata` - see *Unit conversion*.

- UnitsDiscards:

  A named character vector or list following the same convention as
  `UnitsLandings`, applied to discard columns (`D.*`). When `DiscFleets`
  is supplied, names here must be the final (retained-fleet) names it
  maps to, not the raw BAM discard stub - see `DiscFleets`.

- DiscFleets:

  A named character vector mapping final fleet names (i.e. names
  appearing in
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md)) to
  raw BAM discard column stubs, in the form `FinalName = "F.RawStub.D"`
  (the middle component, `"RawStub"`, is extracted and matched against
  detected `D.*` columns). Used when a BAM assessment's discard columns
  use a different fleet code than the corresponding retained fleet (e.g.
  a discard-only code distinct from the landings code) - matching raw
  discard columns are remapped to their final fleet name before import,
  so `UnitsDiscards` and the resulting `@Discards` data are keyed by
  final fleet names throughout, consistently with `@Landings`. If `NULL`
  (default), discard columns are matched directly against
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md) with
  no remapping.

## Value

The `OM` object with two slots updated:

- `OM@Data[[1]]`: a
  [data](https://msetool.openmse.com/reference/data-class.md) object
  containing:

  - `@CPUE`: an
    [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
    object with fleet-matched CPUE indices and CVs.

  - `@Survey`: an
    [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
    object with unmatched (non-fleet) survey indices and CVs.

  - `@Landings`: a
    [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
    object with landings by fleet, converted to metric units where
    specified.

  - `@Discards`: a
    [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
    object with discards by fleet, converted to metric units where
    specified.

- `OM@Obs[[1]]`: updated with a named
  [obs](https://msetool.openmse.com/reference/obs-class.md) entry for
  each survey, containing the selectivity-at-age schedule matched from
  `BAMdata$sel.age`. If no matching selectivity is found for a survey,
  full selection across all age classes is assumed and a warning is
  issued.

## Details

### Fleet matching

Fleet CPUE columns are identified by searching `U.*` column names in
`BAMdata$t.series` for strings matching
[`FleetNames()`](https://msetool.openmse.com/reference/Names.md).
Matched columns are stored in `@CPUE`; unmatched `U.*` columns
(excluding those containing `.D.`, which are discard CPUE) are stored in
`@Survey`.

### Unit conversion

Conversion is applied fleet-by-fleet. Units given in `UnitsLandings` and
`UnitsDiscards` are used as supplied. For all other fleets, the units
are detected from `BAMdata$LD.pr.tseries`: the fleet's predicted series
(`L.<fleet>.pr` or `D.<fleet>.pr` in `BAMdata$t.series`) is matched
against the predictions in thousands of pounds (`.klb`, `.gutklb`;
`"1000 lb"`) and thousands of fish (`.knum`; `"1000 n"`). If no match is
found, the units are taken from `BAMdata$info$units.landings` or
`BAMdata$info$units.discards`, with a warning. For discards, any raw BAM
column stub named in `DiscFleets` is remapped to its final fleet name
before units are matched (see `DiscFleets`).

### Age and length composition

Composition data are not imported.

## See also

[`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md),
[`Data()`](https://msetool.openmse.com/reference/Data.md),
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md)

openMSE Technical Manual: [Importing
BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)

## Examples

``` r
if (FALSE) { # \dontrun{
bam <- GetBAMOutput('Red Snapper')
OM  <- ImportBAM(bam, nSim = 2, incData = FALSE)

# landings in 1000 lb, discards in 1000 fish; surveys are the chevron trap and video indices
OM <- ImportBAMData(
  OM            = OM,
  BAMdata       = bam,
  SurveyNames   = c("ChevronTrap", "Video"),
  UnitsLandings = c(cHL = "1000 lb", rHB = "1000 lb", rGN = "1000 lb"),
  UnitsDiscards = c(cHL = "1000 n", rHB = "1000 n", rGN = "1000 n")
)
} # }
```
