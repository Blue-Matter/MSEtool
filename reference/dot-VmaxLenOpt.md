# Rescale Vmaxlen from Linf to the Maximum Length Class

Returns the double-normal `Vmaxlen` at `maxlen` that gives the same
descending limb as selectivity `vmaxlen` at `linf`. Called internally by
[`.SolveForVmaxlen()`](https://msetool.openmse.com/reference/dot-SolveForVmaxlen.md).

## Usage

``` r
.VmaxLenOpt(lfs, vmaxlen, linf, maxlen)
```

## Arguments

- lfs:

  Numeric. Length at full selectivity.

- vmaxlen:

  Numeric. Selectivity at `linf` (between 0 and 1).

- linf:

  Numeric. Asymptotic length (`Linf`).

- maxlen:

  Numeric. Largest length-class midpoint.

## Value

Numeric. `Vmaxlen` at `maxlen`. Returns `vmaxlen` unchanged if
`lfs >= linf`.

## See also

[`.SolveForVmaxlen()`](https://msetool.openmse.com/reference/dot-SolveForVmaxlen.md)
