# Scale initial numbers-at-age to `Depletion@Initial`

Scales all ages of the initial numbers-at-age by a common factor so that
the initial depletion equals `Depletion@Initial`. Used when the initial
age structure is supplied by `Depletion@Misc$InitialAtAge`.

## Usage

``` r
.ScaleInitialDepletion(Hist, st)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- st:

  Integer stock index.

## Value

The modified [hist](https://msetool.openmse.com/reference/hist-class.md)
object.
