# Convert a Legacy `Rec` Object to an `advice` Object

Maps the slots of a legacy
[Rec](https://msetool.openmse.com/reference/Rec-class.md) recommendation
(returned by a `class(fn) <- "MP"` management procedure, see
[`.WrapLegacyMP()`](https://msetool.openmse.com/reference/dot-WrapLegacyMP.md))
onto the equivalent
[advice](https://msetool.openmse.com/reference/advice-class.md) slots
used by the new MP framework. Only slots the legacy MP actually
populated are set; everything else remains `NULL` (unchanged from the
previous timestep), matching `Rec`'s own "only some slots set"
behaviour. `Rec@LR5`/`LFR`/`Rmaxlen` map to
[`DoubleNormalRetention()`](https://msetool.openmse.com/reference/Retention-Models.md)
(with an upper harvest slot when `Rec@HS` is set) and
`Rec@L5`/`LFS`/`Vmaxlen` to
[`DoubleNormal()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
selectivity. `Rec@Fdisc`/`Rec@DR` (discard mortality) have no mapping in
v1 and are recorded as an assumption if set. Any `Log` entries recorded
on `LegacyData` (e.g. by
[`Convert()`](https://msetool.openmse.com/reference/Convert.md)/`.ConvertDataToLegacy()`)
are folded into the returned `Advice@Log`.

## Usage

``` r
.Rec2Advice(Rec, LegacyData = NULL)
```

## Arguments

- Rec:

  A [Rec](https://msetool.openmse.com/reference/Rec-class.md) object
  returned by a legacy MP.

- LegacyData:

  The legacy
  [Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
  object the MP was called with (used only to carry forward any `Log`
  entries from conversion).

## Value

An [advice](https://msetool.openmse.com/reference/advice-class.md)
object.
