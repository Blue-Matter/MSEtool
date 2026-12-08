# Object Metadata

Access and replace the descriptive metadata slots of `openMSE` objects:
names, species, authorship, location, and miscellaneous information.

## Usage

``` r
Name(x)

Name(x) <- value

CommonName(x)

CommonName(x) <- value

Species(x)

Species(x) <- value

Agency(x)

Agency(x) <- value

Author(x)

Author(x) <- value

Email(x)

Email(x) <- value

Region(x)

Region(x) <- value

Latitude(x)

Latitude(x) <- value

Longitude(x)

Longitude(x) <- value

Sponsor(x)

Sponsor(x) <- value

Source(x)

Source(x) <- value

Misc(x)

Misc(x) <- value
```

## Arguments

- x:

  An S4 object with the corresponding slot, a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of these objects.

- value:

  The value to assign to the slot. For a list `x`, a list with one value
  per element of `x`, or a single non-list value assigned to every
  element.

## Value

- Accessor functions return the value stored in the named slot of `x`,
  or a list of values when `x` is a list.

- Replacement functions return `x` with the named slot updated to
  `value`.

## Details

|  |  |
|----|----|
| Function | Slot of |
| `Name()` | [om](https://msetool.openmse.com/reference/om-class.md), [stock](https://msetool.openmse.com/reference/stock-class.md), [fleet](https://msetool.openmse.com/reference/fleet-class.md), [obs](https://msetool.openmse.com/reference/obs-class.md), [imp](https://msetool.openmse.com/reference/imp-class.md), [data](https://msetool.openmse.com/reference/data-class.md), [pm](https://msetool.openmse.com/reference/pm-class.md), and the data components (e.g. [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)) |
| `CommonName()`, `Species()` | [stock](https://msetool.openmse.com/reference/stock-class.md), [data](https://msetool.openmse.com/reference/data-class.md) |
| `Agency()`, `Author()`, `Email()`, `Region()`, `Latitude()`, `Longitude()` | [om](https://msetool.openmse.com/reference/om-class.md), [data](https://msetool.openmse.com/reference/data-class.md) |
| `Sponsor()`, `Source()` | [om](https://msetool.openmse.com/reference/om-class.md) |
| `Misc()` | most objects |

All functions except `Misc()` act on the embedded `OM` of a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object.
`Misc()` returns or replaces the `Misc` slot of the object itself.

All functions accept a list of objects (e.g. a list of
[data](https://msetool.openmse.com/reference/data-class.md) objects, one
per stock, or a list of
[stock](https://msetool.openmse.com/reference/stock-class.md) objects),
and return a list with the slot of each.

## See also

[Names](https://msetool.openmse.com/reference/Names.md) for the names of
the stocks, fleets, indices, complexes, and management procedures in an
object.

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)

## Examples

``` r
Name(SingleStockOM)
#> [1] "Single Stock - Single Fleet"
Agency(SingleStockOM) <- "My Agency"
Agency(SingleStockOM)
#> [1] "My Agency"
```
