# Wrap a Legacy `"MP"`-Class Function for the New MP Framework

Wraps a legacy (DLMtool/SAMtool) management procedure -
`class(fn) <- "MP"`, signature `function(x, Data, reps, plot)`,
consuming a legacy
[Data-legacy](https://msetool.openmse.com/reference/Data-legacy-class.md)
object and returning a
[Rec](https://msetool.openmse.com/reference/Rec-class.md) object - so it
can be called by the new `om`/`hist` projection pipeline, which calls
MPs as `function(Data)` on a
[data](https://msetool.openmse.com/reference/data-class.md) object and
expects an
[advice](https://msetool.openmse.com/reference/advice-class.md) object
back.

## Usage

``` r
.WrapLegacyMP(MP)
```

## Arguments

- MP:

  A function of class `"MP"`.

## Value

A function of class `"mp"` wrapping `MP`.

## Details

The wrapped function converts `Data` (new `data`-class) to a legacy
`Data` object with `nsim = 1` via
[`Convert()`](https://msetool.openmse.com/reference/Convert.md), calls
`MP` with `x = 1` and `reps = 1` (a single draw, since
`advice@TAC`/`advice@Effort` expect a single value rather than the
distribution over `reps` legacy MPs use to express implementation
uncertainty), then maps the returned `Rec` onto an `advice` object via
[`.Rec2Advice()`](https://msetool.openmse.com/reference/dot-Rec2Advice.md).

If `MP` needs a `Data` slot that
[`Convert()`](https://msetool.openmse.com/reference/Convert.md) could
not populate from the source `data` object (see
`Data@Misc$UnmappedSlots`), the call to `MP` will typically error; this
is caught by the caller
([`.CalcAdviceSimMP()`](https://msetool.openmse.com/reference/dot-CalcAdviceSimMP.md))
and logged rather than aborting the run.
