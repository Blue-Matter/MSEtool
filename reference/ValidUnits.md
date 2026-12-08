# Return Valid Units

Returns the valid units for
[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md), and
[`Weight()`](https://msetool.openmse.com/reference/Weight.md) objects.

## Usage

``` r
ValidUnits(x = "ages")
```

## Arguments

- x:

  An [ages](https://msetool.openmse.com/reference/ages-class.md),
  [length](https://msetool.openmse.com/reference/length-class.md), or
  [weight](https://msetool.openmse.com/reference/weight-class.md)
  object, or a character string specifying the class: one of `"ages"`,
  `"length"`, or `"weight"` (case-insensitive). If `NULL`, returns a
  named list of valid units for all three classes. Default `"ages"`.

## Value

- If `x` is `NULL`: a named list with elements `Age`, `Length`, and
  `Weight`, each containing a character vector of valid unit strings.

- If `x` is an
  [ages](https://msetool.openmse.com/reference/ages-class.md) object or
  `"ages"`: a character vector of valid age units: `"year"`,
  `"half-year"`, `"quarter"`, `"month"`, `"week"`.

- If `x` is a
  [length](https://msetool.openmse.com/reference/length-class.md) object
  or `"length"`: a character vector of valid length units: `"mm"`,
  `"cm"`, `"inch"`.

- If `x` is a
  [weight](https://msetool.openmse.com/reference/weight-class.md) object
  or `"weight"`: a character vector of valid weight units: `"g"`,
  `"kg"`, `"lb"`.

- If no match is found: the string `"No units found"`.

## See also

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md)

## Examples

``` r
ValidUnits()           # age units (default)
#> [1] "year"      "half-year" "quarter"   "month"     "week"     
ValidUnits("length")   # length units
#> [1] "mm"   "cm"   "inch"
ValidUnits("weight")   # weight units
#> [1] "g"  "kg" "lb"
ValidUnits(NULL)       # all units as a named list
#> $Age
#> [1] "year"      "half-year" "quarter"   "month"     "week"     
#> 
#> $Length
#> [1] "mm"   "cm"   "inch"
#> 
#> $Weight
#> [1] "g"  "kg" "lb"
#> 
ValidUnits(Ages())     # age units from an ages-class object
#> [1] "year"      "half-year" "quarter"   "month"     "week"     
```
