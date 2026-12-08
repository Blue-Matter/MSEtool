# Ages Constructor and Accessors

Construct an [ages](https://msetool.openmse.com/reference/ages-class.md)
object defining the discrete age structure of a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Ages` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) object and
its individual slots.

## Usage

``` r
Ages(MaxAge, MinAge = 0, Units = "year", PlusGroup = TRUE)

Ages(x) <- value

MaxAge(x)

MaxAge(x) <- value

MinAge(x)

MinAge(x) <- value

PlusGroup(x)

PlusGroup(x) <- value
```

## Arguments

- MaxAge:

  `numeric(1)`. Maximum age in units of `Units`. When `PlusGroup = TRUE`
  (the default), fish at or older than this age are pooled into an
  open-ended plus group. Required for a non-empty object; if omitted the
  constructor returns an uninitialised
  [ages](https://msetool.openmse.com/reference/ages-class.md) suitable
  for placeholder use inside a
  [stock](https://msetool.openmse.com/reference/stock-class.md). An
  object that contains `Ages` objects returns them; see *Pass-Through
  Access*.

- MinAge:

  `numeric(1)`. Minimum (youngest) age class in units of `Units`. Must
  be non-negative and less than or equal to `MaxAge`. Default `0`.

- Units:

  `character(1)`. Time unit for `MinAge` and `MaxAge`. Must be one of
  the strings returned by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  (e.g., `"year"`, `"month"`). Default `"year"`.

- PlusGroup:

  `logical(1)`. If `TRUE`, `MaxAge` is an open-ended plus group that
  accumulates all fish at or beyond that age. If `FALSE`, the age
  classes terminate at exactly `MaxAge` with no pooling. Default `TRUE`.

- x:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object
  for slot accessors (`MaxAge()`, `MinAge()`, `PlusGroup()`), or an
  object that contains `Ages` objects for `Ages<-` (see *Pass-Through
  Access*).

- value:

  For `Ages<-`: an
  [ages](https://msetool.openmse.com/reference/ages-class.md) object.
  For `MaxAge<-`, `MinAge<-`, `PlusGroup<-`: the replacement value for
  the corresponding slot (see *Slot Accessors*).

## Value

`Ages()` returns an
[ages](https://msetool.openmse.com/reference/ages-class.md) object. If
`MaxAge` contains `Ages` objects, returns them (see *Pass-Through
Access*).

`Ages<-` returns `x` with the `Ages` slot replaced by `value` and the
object re-validated.

`MaxAge()`, `MinAge()`, `PlusGroup()` return the value of the
corresponding slot from `x`.

`MaxAge<-`, `MinAge<-`, `PlusGroup<-` return `x` with the named slot
updated and the object re-validated.

## Details

### Age Class Calculation

The `Classes` slot — a numeric vector of age classes expressed in years
— is derived automatically from `MinAge`, `MaxAge`, and `Units` via
[`CalcAgeClasses()`](https://msetool.openmse.com/reference/CalcAgeClasses.md)
and cannot be set directly. For seasonal models (`Units != "year"`),
fractional year values are produced (e.g., `0`, `0.25`, `0.5`, … for
quarterly seasons with `MinAge = 0`). Retrieve the computed vector with
`Classes(x)`.

### Plus Group

When `PlusGroup = TRUE`, the final age class absorbs all individuals at
or beyond `MaxAge`. Mortality, growth, and selectivity at the plus-group
age represent the average for that pooled cohort. Setting
`PlusGroup = FALSE` treats `MaxAge` as an exact terminal age with no
accumulation.

### Uninitialised Objects

Calling `Ages()` without `MaxAge` returns an object with empty `MaxAge`
and `MinAge` slots (`numeric(0)`). Validity checks are skipped for
uninitialised objects, so they can be stored as placeholders inside a
[stock](https://msetool.openmse.com/reference/stock-class.md) before
parameters are specified. The model will not run until `MaxAge` is
supplied.

### Slot Accessors

Individual slots can be read or replaced using functions that match the
slot names. All replacement functions re-validate the object after
assignment:

    MaxAge(a)        <- 20
    MinAge(a)        <- 1
    PlusGroup(a)     <- FALSE

## Pass-Through Access

When `MaxAge` is an object that contains `Ages` objects, `Ages()`
returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Ages` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Ages` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Ages` slot of the life-history
  information.

`Ages(x) <- value` replaces the slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md),
[om](https://msetool.openmse.com/reference/om-class.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md),
[lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md),
or
[lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
object, or of each object in a list of them. When `x` has more than one
stock, `value` must be a list named by stock (see
[`StockNames()`](https://msetool.openmse.com/reference/Names.md)). The
slot cannot be replaced in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
because it was used to simulate the historical dynamics.

## See also

[ages](https://msetool.openmse.com/reference/ages-class.md) for the
class definition and slot-level documentation.
[`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
enclosing stock constructor.
[`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
for accepted unit strings.
[`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md)
to retrieve the derived age-class vector.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html), [Life
History Schedules](https://docs.openmse.com/tech-life-history.html)

Other ages:
[`ages-class`](https://msetool.openmse.com/reference/ages-class.md)

## Examples

``` r
# Basic construction
a <- Ages(MaxAge = 20)
a
#> 
#> ── An `?MSEtool::ages-class()` Object ──
#> 
#> `MinAge`: 0
#> `MaxAge`: 20
#> `Units`: "year"
#> `PlusGroup`: TRUE
#> `Classes`: "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12",
#> "13", "14", "15", "16", "17", …, "19", and "20+"

# Seasonal model: quarterly age classes
a_qtr <- Ages(MaxAge = 20, Units = "quarter")
Classes(a_qtr)
#>  [1] 0.00 0.25 0.50 0.75 1.00 1.25 1.50 1.75 2.00 2.25 2.50 2.75 3.00 3.25 3.50
#> [16] 3.75 4.00 4.25 4.50 4.75 5.00

# No plus group
a_exact <- Ages(MaxAge = 20, PlusGroup = FALSE)

# Slot accessors
MaxAge(a)
#> [1] 20
MaxAge(a) <- 25
PlusGroup(a) <- FALSE

# Pass-through access from a stock
s <- Stock(Name = "Cod", Ages = Ages(MaxAge = 15))
Ages(s)
#> 
#> ── An `?MSEtool::ages-class()` Object ──
#> 
#> `MinAge`: 0
#> `MaxAge`: 15
#> `Units`: "year"
#> `PlusGroup`: TRUE
#> `Classes`: "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12",
#> "13", "14", and "15+"
Ages(s) <- Ages(MaxAge = 20)
```
