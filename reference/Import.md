# Import a Stock Assessment into an Operating Model

`Import()` detects the stock assessment framework from `x` and calls the
matching importer to build an operating model
([`OM()`](https://msetool.openmse.com/reference/OM.md)). Use
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)
to check that the OM reproduces the assessment.

## Usage

``` r
Import(x, ...)
```

## Arguments

- x:

  The assessment output; see the table.

- ...:

  Arguments passed to the importer, e.g., `nSim`, `pYear`, `Name`.

## Value

An [om](https://msetool.openmse.com/reference/om-class.md) object.

## Details

|  |  |  |
|----|----|----|
| `x` | Framework | Importer |
| Directory containing `Report.sso`, path to a `Report.sso` file, or output of [`r4ss::SS_output()`](https://r4ss.github.io/r4ss/reference/SS_output.html) | Stock Synthesis (SS3) | [`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md) |
| JJM R report file (`*_R.rep`) or the list returned by [`ReadJJM()`](https://msetool.openmse.com/reference/ImportJJM.md) | Joint Jack Mackerel model | [`ImportJJM()`](https://msetool.openmse.com/reference/ImportJJM.md) |
| Fitted `frasam` object, a list of them, or an `.rda`/`.RData`/`.rds` file containing one | frasam | [`ImportFRASAM()`](https://msetool.openmse.com/reference/ImportFRASAM.md) |
| Name of a stock in the `bamExtras` package, the object returned by [`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md), or a list with elements `rdat` and `dat` | Beaufort Assessment Model (BAM) | [`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md) |
| Directory of iSCAM output files (containing `iscam.dat`) | iSCAM | [`ImportiSCAM()`](https://msetool.openmse.com/reference/ImportiSCAM.md) |
| Fitted WHAM model (the list returned by `wham::fit_wham()`), or an `.rds`/`.rda`/`.RData` file containing one | Woods Hole Assessment Model (WHAM) | [`ImportWHAM()`](https://msetool.openmse.com/reference/ImportWHAM.md) |

## See also

[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md),
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md)

openMSE Technical Manual: [Import OM from a Stock
Assessment](https://docs.openmse.com/om-import.html)
