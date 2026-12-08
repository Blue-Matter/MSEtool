# Apply a Log-Normal Random Walk to Time-Varying Parameters

Scans `Pars` for entries whose name ends in `"SD"` (case-insensitive).
For each such entry, applies a mean-preserving log-normal random walk to
the matching base parameter (identified by stripping the trailing
`"SD"`), then removes the SD entry from the list.

## Usage

``` r
.ApplyRandomWalk(Pars, Years)
```

## Arguments

- Pars:

  Named list of structured parameter arrays (output of
  [`.StructurePar()`](https://msetool.openmse.com/reference/dot-StructurePar.md)).

## Value

`Pars` with random walks applied to matched parameters and all `*SD`
entries removed.
