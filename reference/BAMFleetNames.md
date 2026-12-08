# Get and Fix BAM Fleet Names

`GetBAMFleetNames()` extracts and classifies fleet names from a BAM
stock assessment, separating retained (landings) fleets from discard
fleets. Fleets are taken from the end-year F proportions (`F.prop.*` in
`BAMdata$parms`), plus any fleet with a fishing mortality series (`F.*`)
and observed landings (`L.*.ob`) in `BAMdata$t.series`.
`FixFleetNames()` is a helper that standardises raw BAM fleet name
strings by stripping leading `"L."` prefixes and converting leading
`"D."` prefixes to trailing `".D"` suffixes.

## Usage

``` r
GetBAMFleetNames(Stock)

FixFleetNames(FleetNames)
```

## Arguments

- Stock:

  A character string matching a stock name available in `bamExtras`
  (e.g., `'Red Snapper'`), or a list of BAM output objects containing
  elements `rdat` and `dat`.

- FleetNames:

  A character vector of raw fleet name strings as extracted from BAM
  output.

## Value

`GetBAMFleetNames()` returns a named list with four elements:

- `$FleetNames`: character vector of all fleet names, cleaned via
  `FixFleetNames()`.

- `$RetainFleets`: character vector of landings (retained catch) fleets,
  i.e. all fleets not classified as discard fleets.

- `$DiscardFleets`: character vector of discard fleets, identified as
  those ending in `".D"` or, if none found, starting with `"D."`.

- `$FleetNamesOrig`: character vector of original fleet names as they
  appear in `BAMdata$parms` or `BAMdata$t.series`, before cleaning.

`FixFleetNames()` returns a character vector the same length as
`FleetNames` with standardised names.

## See also

[`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md)

openMSE Technical Manual: [Importing
BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)

## Examples

``` r
if (FALSE) { # \dontrun{
GetBAMFleetNames('Red Snapper')
} # }

FixFleetNames(c('L.cHL', 'D.rHB', 'cPT'))
#> [1] "cHL"   "rHB.D" "cPT"  
```
