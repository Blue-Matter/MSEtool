# Check catch data availability and units

Warns if none of the catch slots in `slot_names` (by default `Landings`
and `Discards`) contain data, or if `Landings` and `Discards` are not in
the same units as each other. Missing `Discards` alone is not a problem:
TACs are then set from `Landings`.

## Usage

``` r
CheckCatch(Data, incUnits = TRUE, slot_names = c("Landings", "Discards"))
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- incUnits:

  Logical. If `TRUE` (default), an additional warning is issued when
  `Landings` and `Discards` units do not match each other (only checked
  when both are included in `slot_names`).

- slot_names:

  Slots to check. Defaults are `Landings` and `Discards`

## Value

`NULL` invisibly, called for its side-effect warnings.

## Details

If no catch data are available and the MP cannot produce a finite TAC,
fleets with no `TAC` or `Effort` advised fish the effort of the last
historical year, as under
[`CurrentEffort()`](https://msetool.openmse.com/reference/ExampleMPs.md).

If `Landings` and `Discards` are not in the same units (e.g. one in
`Biomass` and the other in `Number`, or one in `"t"` and the other in
`"kg"`), summing them to produce a removals TAC is not meaningful. The
unit-mismatch check is only performed when both `'Landings'` and
`'Discards'` are included in `slot_names`.

Within a projection, warnings are issued only for the first simulation
on the MP's first call (`Data@Misc$FirstAdvice`), so they appear once
per MP.

## See also

openMSE Technical Manual: [Checking Simulations and MSE
Results](https://docs.openmse.com/concept-diagnostics.html)
