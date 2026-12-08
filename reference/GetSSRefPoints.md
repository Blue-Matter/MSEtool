# Get Reference Points from Stock Synthesis Output

Reads biological reference points from one or more Stock Synthesis (SS3)
model outputs and returns the requested quantities from the
`derived_quants` table.

## Usage

``` r
GetSSRefPoints(
  SSDir,
  Labels = c("annF_F01", "Dead_Catch_F01", "SSB_SPR", "annF_SPR", "Dead_Catch_SPR",
    "SSB_MSY", "SPR_MSY", "annF_MSY", "Dead_Catch_MSY", "Ret_Catch_MSY")
)
```

## Arguments

- SSDir:

  One of:

  - A character string giving the path to an SS3 output directory,
    passed to
    [`ImportSSReport()`](https://msetool.openmse.com/reference/ImportSSReport.md).

  - A `RepList` object returned by
    [`ImportSSReport()`](https://msetool.openmse.com/reference/ImportSSReport.md).

  - A plain list in `RepList` format, i.e. `RepList[[1]]`.

- Labels:

  Character vector of `derived_quants` labels to extract. Defaults to a
  standard set of F, catch, and biomass reference points:

  - `"annF_F01"`, `"Dead_Catch_F01"` — F0.1 fishing mortality and dead
    catch.

  - `"SSB_SPR"`, `"annF_SPR"`, `"Dead_Catch_SPR"` — SSB, F, and dead
    catch at the SPR target.

  - `"SSB_MSY"`, `"SPR_MSY"`, `"annF_MSY"`, `"Dead_Catch_MSY"`,
    `"Ret_Catch_MSY"` — SSB, SPR, F, dead catch, and retained catch at
    MSY.

  Labels from older SS3 versions (`Fstd_`, `TotYield_`, `RetYield_`) are
  returned under their current names (`annF_`, `Dead_Catch_`,
  `Ret_Catch_`).

## Value

If `SSDir` contains a single model, a data frame with columns:

- `Label` — the `derived_quants` label.

- `Value` — the point estimate, rounded to 2 decimal places.

- `StdDev` — the standard deviation, rounded to 2 decimal places.

If `SSDir` contains multiple models, a list of such data frames, one per
model.

## See also

[`ImportSSReport()`](https://msetool.openmse.com/reference/ImportSSReport.md)
