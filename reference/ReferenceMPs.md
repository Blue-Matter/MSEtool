# Reference Management Procedures

Diagnostic management procedures that fish at fixed fractions of `FMSY`
(effort-based) or `MSY` (TAC-based), using true operating-model
reference points.

## Usage

``` r
refFMSY(Data)

refFMSY75(Data)

refFMSY50(Data)

refMSY(Data)

refMSY75(Data)

refMSY50(Data)

refFCurr(Data)

NoFishing(Data)

ReferenceMPs()
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object
  containing historical observations.

## Value

An [advice](https://msetool.openmse.com/reference/advice-class.md)
object.

## Details

`refFMSY`, `refFMSY75`, `refFMSY50` set effort so that realised F equals
100%, 75%, or 50% of `FMSY`, and default to being applied every year
(like any MP, this can be overridden via `OM@Interval`).

`refMSY`, `refMSY75`, `refMSY50` set an annual removals TAC to 100%,
75%, or 50% of `MSY` (landings plus discards). On a seasonal `OM`
(`OM@Seasons > 1`) the annual TAC is split across seasons by
[`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).

`refFCurr` fixes F at its last historical value. It is currently a
wrapper around
[`CurrentEffort()`](https://msetool.openmse.com/reference/ExampleMPs.md),
since `advice-class` has no way to specify apical F directly. In spatial
models, or where catchability (`q`) drifts over time, realised F can
diverge from the last historical effort. It will be updated to set F
directly once `advice-class` supports it.

`NoFishing` sets Effort to 0 every year

`FMSY`/`MSY` are computed once, during
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md), at
the terminal historical year (or `OM@Control$RefYears`) and held fixed
for the whole projection; i.e., they are not recalculated per projection
year.

In simulations where reference points are not available, each reference
MP returns empty advice, and a single warning listing those simulations
is issued in the first projection year.

The `refFMSY*` and `refMSY*` MPs read reference points from
`Data@Misc$DataOM@Reference`, requested by their
`attr(MP, 'DataOM') <- list(Reference = TRUE)`. A custom MP that calls
one of them needs `Reference` as well, via its own `DataOM` attribute or
`OM@Control$DataOM`; see
[OMControl](https://msetool.openmse.com/reference/OMControl.md).

In spatial `OM`s, fleet targeting means the realised F from `refFMSY*`
may differ from the specified fraction of `FMSY`, because the `FMSY`
calculation does not account for spatial structure.

## See also

[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[advice](https://msetool.openmse.com/reference/advice-class.md),
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`CurrentEffort()`](https://msetool.openmse.com/reference/ExampleMPs.md)

openMSE Technical Manual: [Example Management
Procedures](https://docs.openmse.com/mp-example-mps.html), [Management
Procedures](https://docs.openmse.com/mp-management-procedures.html)
