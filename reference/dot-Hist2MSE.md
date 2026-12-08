# Initialise an `mse` Object from a `hist` Object

Constructs a skeleton
[mse](https://msetool.openmse.com/reference/mse-class.md) object from a
completed [hist](https://msetool.openmse.com/reference/hist-class.md)
object by copying the operating model, unfished reference state,
reference points, and historical time-series slots via
[`.CopyTimeseriesSlots()`](https://msetool.openmse.com/reference/dot-CopyTimeseriesSlots.md).
MP functions are attached via
[`.AddMPFunctions()`](https://msetool.openmse.com/reference/dot-AddMPFunctions.md),
the management interval resolved for each MP is stored in
`MSE@Misc$Interval`, and projection-period arrays are pre-allocated via
[`.InitializeTimeSeries()`](https://msetool.openmse.com/reference/dot-InitializeTimeSeries.md).

## Usage

``` r
.Hist2MSE(Hist, MPs)
```

## Arguments

- Hist:

  A populated
  [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- MPs:

  Named list of MP functions (from
  [`.ResolveMPs()`](https://msetool.openmse.com/reference/dot-ResolveMPs.md)),
  or a character vector of MP function names.

## Value

An [mse](https://msetool.openmse.com/reference/mse-class.md) object with
historical slots populated and projection arrays initialised, ready for
closed-loop simulation.
