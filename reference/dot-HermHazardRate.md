# Convert a Herm `Frac` Curve to a Per-Age Hazard Rate

Convert a Herm `Frac` Curve to a Per-Age Hazard Rate

## Usage

``` r
.HermHazardRate(Frac)
```

## Arguments

- Frac:

  `array` or `NULL`. `[sim, age]` or `[sim, age, year]`, values in
  `[0, 1]`. `NULL` returns `NULL`.

## Value

An array the same shape as `Frac`: `hazard[,1,] = 0` (no younger age to
compare against); for age `a >= 2`,
`hazard[,a,] = clamp(1 - Frac[,a,]/Frac[,a-1,], 0, 1)`, with the ratio
forced to `1` (full hazard) wherever `Frac[,a-1,] <= 0` (nobody left in
`From` at the previous age, avoiding `0/0`/`x/0`).
