# Combine Multiple Operating Models into One

Combine multiple
[`om`](https://msetool.openmse.com/reference/om-class.md) objects into a
single unified operating model. Each element of `OM_List` represents a
distinct stock or stock complex (e.g., sex-structured populations). The
resulting object spans the full union of historical and projection years
across all inputs.

## Usage

``` r
CombineOMs(
  OM_List,
  Name = "Combined OM",
  FillEffort = list(nYears = 3, SD = 0.1, Mean = NULL, Values = NULL),
  FillEfficiency = list(nYears = 3, SD = 0.1, Mean = NULL, Values = NULL),
  StandardizeEffort = TRUE,
  record_assumption = TRUE,
  silent = FALSE
)
```

## Arguments

- OM_List:

  Named list of
  [`om`](https://msetool.openmse.com/reference/om-class.md) objects. All
  elements must share the same `nSim`, `Seasons`, and fleet names in
  identical order. See
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md).

- Name:

  `character(1)`. Name assigned to the combined OM. Default
  `"Combined OM"`

- FillEffort:

  List controlling effort forward-filling. See `Details`.

- FillEfficiency:

  List controlling efficiency forward-filling. See `Details`.

- StandardizeEffort:

  `logical(1)`. If `TRUE` (default), calls
  [`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md)
  after combining, which equalises effort across stocks for each fleet
  and back-calculates stock targeting weights.

- record_assumption:

  `logical(1)`. Passed to
  [`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md).
  Record the effort-standardization as an `"assumption"` in `OM@Log`?
  Default `TRUE`. Ignored if `StandardizeEffort = FALSE`.

- silent:

  `logical(1)`. If `TRUE`, suppresses informational messages. Default
  `FALSE`.

## Value

An [`om`](https://msetool.openmse.com/reference/om-class.md) object
with:

- `@Stock`: concatenation of all stocks across input OMs, in list order.

- `@Fleet`: concatenation of all fleet lists across input OMs.

- `@nYear`: length of the unified historical year range.

- `@pYear`: number of projection years strictly after the latest
  historical year.

- `@CurrentYear`: the latest historical year across all input OMs.

- Administrative metadata (`Agency`, `Author`, `nSim`, `Seed`, etc.)
  copied from `OM_List[[1]]`.

## Details

### Processing steps

1.  Validate that all OMs share `nSim`, `Seasons`, and fleet names.

2.  Standardize each OM via
    [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md).

3.  Construct unified historical and projection year ranges: historical
    years are the union across all OMs; projection years are those
    strictly greater than the maximum historical year.

4.  Extend every stock and fleet object to the unified year range.
    Missing early years are back-filled; missing later historical years
    are forward-filled using `FillEffort` and `FillEfficiency`.

5.  Concatenate stocks and fleets.

6.  Optionally standardize effort across stocks, which populates
    `@StockTargeting`

Correlated projection recruitment deviations are not generated here –
they are generated automatically (and lazily) the next time the combined
`OM` is populated, e.g. via
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md) or
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md). See
[`GenMultiStockRecDevs()`](https://msetool.openmse.com/reference/GenMultiStockRecDevs.md)
and `OM@Control$CorrelatedRecDevs`.

### Fill Controls

Both `FillEffort` and `FillEfficiency` accept:

- `nYears` *(integer)*: Number of trailing historical years used to
  compute a reference mean

- `SD` *(numeric)*: Lognormal standard deviation applied during
  stochastic filling

- `Mean` *(numeric)*: Optional override (length 1 or `nSim`)

- `Values` *(array)*: Optional `nSim x n_fill_years` matrix used
  directly

If `Values` is supplied, all other parameters are ignored.

### Metadata

The following slots are copied verbatim from `OM_List[[1]]`: `Agency`,
`Author`, `Email`, `Region`, `Latitude`, `Longitude`, `Sponsor`, `nSim`,
`Seasons`, `DataLag`, `Interval`, `nReps`, `pStar`, `maxF`, `Seed`,
`Control`. Ensure the first OM contains the desired global
configuration.

## See also

[`GenMultiStockRecDevs()`](https://msetool.openmse.com/reference/GenMultiStockRecDevs.md)

## Examples

``` r
# \donttest{
om_a <- SingleStockOM
om_b <- SingleStockOM
Stock(om_b) <- ButterfishExStock
combined <- CombineOMs(
  OM_List = list(StockA = om_a, StockB = om_b),
  Name = "Combined OM",
  FillEffort = list(nYears = 5, SD = 0.05),
  FillEfficiency = list(nYears = 5, SD = 0.05)
)
# }
```
