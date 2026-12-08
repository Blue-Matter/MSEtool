# Convert a Legacy Imp Object to a New imp Class

Converts a legacy
[Imp-legacy](https://msetool.openmse.com/reference/Imp-legacy-class.md)
object to the current
[imp](https://msetool.openmse.com/reference/imp-class.md) by mapping
implementation error parameters to their corresponding new S4 slots.

## Usage

``` r
ConvertImp(Imp, silent = FALSE)
```

## Arguments

- Imp:

  An
  [Imp-legacy](https://msetool.openmse.com/reference/Imp-legacy-class.md)
  object to convert.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

An [imp](https://msetool.openmse.com/reference/imp-class.md) object with
`TAC`, `Effort`, and `Size` implementation error slots populated.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md)

## Examples

``` r
imp_new <- ConvertImp(Perfect_Imp)
#> → Converting object of class <Imp> to class <imp>
```
