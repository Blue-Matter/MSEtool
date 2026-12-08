# Calculate TAC recommendations for more than one MP

A function that returns the stochastic TAC recommendations from a vector
of output control MPs given a data object Data

## Usage

``` r
TAC(Data, MPs = NA, reps = 100, timelimit = 1, checkMP = TRUE, silent = FALSE)
```

## Arguments

- Data:

  A data-limited methods data object, or an
  [mse](https://msetool.openmse.com/reference/mse-class.md),
  [advice](https://msetool.openmse.com/reference/advice-class.md), or
  [imp](https://msetool.openmse.com/reference/imp-class.md) object

- MPs:

  optional vector of MP names

- reps:

  Number of repetitions

- timelimit:

  The maximum time (seconds) taken to complete 10 reps

- checkMP:

  Logical. Check if the MP can be run first?

- silent:

  Logical. Suppress messages?

## Details

When `Data` is an
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
`TAC()` returns the TAC recommendations of each MP, as
[`TACs()`](https://msetool.openmse.com/reference/TACs.md) does. When
`Data` is an
[advice](https://msetool.openmse.com/reference/advice-class.md) or
[imp](https://msetool.openmse.com/reference/imp-class.md) object, it
returns the `TAC` slot.

## See also

[`TACs()`](https://msetool.openmse.com/reference/TACs.md)

## Author

T. Carruthers

## Examples

``` r
if (FALSE) { # \dontrun{
library(MSEtool)
Data <- TAC(MSEtool::Cobia)
plot(Data)
} # }
```
