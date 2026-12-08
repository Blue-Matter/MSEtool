# Extract Advice Logs and Detect Total MP Failure

Flattens per-sim, per-stock `Advice@Log` entries (and any `try-error`/
non-`advice` results) into `Proj@Log`, tagging each entry with `sim`,
`year`, and `mp` for later filtering. Also determines, directly from
`AdviceSimList` rather than from the Log content, whether every
sim/stock failed this year - keeping that control-flow decision
independent of what an MP chooses to log as a warning or assumption on
its own `Advice`.

## Usage

``` r
.ExtractAdviceLogs(
  AdviceSimList,
  Proj,
  Year,
  MPName = NULL,
  DebugSimList = NULL
)
```

## Arguments

- AdviceSimList:

  Nested list of `Advice` objects (or `try-error`/ character failures),
  one per sim, then per stock/complex.

- Proj:

  `Hist` object to record log entries onto.

- Year:

  Integer. Current projection year.

- MPName:

  Character. Name of the management procedure.

- DebugSimList:

  List of debug records of the failed MP calls, one element per sim (see
  [`.SplitMPDebug()`](https://msetool.openmse.com/reference/dot-SplitMPDebug.md)).
  Records are stored as the `debug` field of the error entries, as set
  by `options(MSEtool.DebugMP)`.

## Value

A list with `Proj` (updated) and `AllFailed` (logical - `TRUE` if every
sim/stock combination in `AdviceSimList` was a failure).
