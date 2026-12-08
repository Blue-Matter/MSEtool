# Total mortality at age for the requested time steps

\\Z_a = M_a + \sum_f F^{dead}\_{a,f}\\, resolved per area.

## Usage

``` r
.TotalMortalityAtAge(Proj, st, x, TSIndex, areas)
```

## Arguments

- Proj:

  A `hist`/`Proj` object.

- st:

  Integer. Stock index.

- x:

  Integer. Simulation index.

- TSIndex:

  Integer vector of time-step indices.

- areas:

  Integer vector of area indices to include.

## Value

`[Age x Area]` when `TSIndex` is length 1, otherwise
`[Age x Year x Area]`. `NULL` when the inputs are unavailable.
