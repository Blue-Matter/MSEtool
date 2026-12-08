# Project a Hist Object Across Management Procedures

Runs the MSE projection loop for all MPs in `MPs` and returns a
completed
[MSE-legacy](https://msetool.openmse.com/reference/MSE-legacy-class.md)
object. Dispatches to the appropriate projection function based on the
class of `Hist`:
[hist](https://msetool.openmse.com/reference/hist-class.md) calls
`Project_hist()` recursively, `multiHist` calls
[`ProjectMOM()`](https://msetool.openmse.com/reference/multiMSE.md), and
[Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
runs the full legacy projection loop.

## Usage

``` r
Project_Hist(
  Hist = NULL,
  MPs = NA,
  parallel = FALSE,
  silent = FALSE,
  extended = FALSE,
  checkMPs = FALSE
)
```

## Arguments

- Hist:

  A
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md),
  or `multiHist` object.

- MPs:

  Character vector of MP names to project. Default `NA`.

- parallel:

  Logical or named list controlling parallel MP execution. Default
  `FALSE`.

- silent:

  Logical. Suppress progress messages. Default `FALSE`.

- extended:

  Logical. If `TRUE`, stores full age- and area-structured arrays in
  `MSE@Misc$extended`. Default `FALSE`.

- checkMPs:

  Logical. Validate MPs before projecting. Default `FALSE`.

## Value

A
[MSE-legacy](https://msetool.openmse.com/reference/MSE-legacy-class.md)
object.
