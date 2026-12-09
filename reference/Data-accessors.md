# Data Slot Accessors

Access and replace the component slots of
[data](https://msetool.openmse.com/reference/data-class.md) and
[obs](https://msetool.openmse.com/reference/obs-class.md) objects, and
the slots of the data components
([catchdata](https://msetool.openmse.com/reference/catchdata-class.md),
[effortdata](https://msetool.openmse.com/reference/effortdata-class.md),
[indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md),
[compdata](https://msetool.openmse.com/reference/compdata-class.md)).
Functions work on any S4 object that contains the corresponding slot,
and on a list of
[data](https://msetool.openmse.com/reference/data-class.md) objects,
where they return a list with the slot of each.

## Usage

``` r
CPUE(x, byStock = FALSE)

CPUE(x) <- value

Survey(x, byAge = FALSE, bySize = FALSE, byFleet = TRUE, byStock = FALSE)

Survey(x) <- value

LifeHistory(x)

LifeHistory(x) <- value

Exploitation(x)

Exploitation(x) <- value

LandingsAtAge(x)

LandingsAtAge(x) <- value

LandingsAtSize(x)

LandingsAtSize(x) <- value

DiscardsAtAge(x)

DiscardsAtAge(x) <- value

DiscardsAtSize(x)

DiscardsAtSize(x) <- value

SurveyAtAge(x)

SurveyAtAge(x) <- value

SurveyAtSize(x)

SurveyAtSize(x) <- value

Value(x)

Value(x) <- value

Ref(x)

Ref(x) <- value

RefCV(x)

RefCV(x) <- value

Reference(x)

Reference(x) <- value
```

## Arguments

- x:

  An S4 object with the corresponding slot.

- byStock:

  For `CPUE()` and `Survey()` of a
  [data](https://msetool.openmse.com/reference/data-class.md) object:
  `TRUE` returns the slot as stored, with indices or compositions held
  by stock kept separate (see
  [data](https://msetool.openmse.com/reference/data-class.md)); `FALSE`
  (default) returns the indices of every element in one object, or
  compositions summed over stocks.

- value:

  The value to assign to the slot.

- byAge, bySize:

  For `Survey()` of a
  [data](https://msetool.openmse.com/reference/data-class.md) object:
  `TRUE` returns the survey age (`SurveyAtAge`) or size (`SurveyAtSize`)
  compositions as a tidy `data.frame` (see
  [`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)).

- byFleet:

  For `Survey()` compositions: `FALSE` sums over surveys.

## Value

- Accessor functions return the value stored in the named slot of `x`.

- Replacement functions return `x` with the named slot updated to
  `value`.

## Details

|  |  |
|----|----|
| Function | Slot of |
| `CPUE()`, `Survey()`, `LifeHistory()`, `Exploitation()` | `data`, `obs` |
| `LandingsAtAge()`, `LandingsAtSize()`, `DiscardsAtAge()`, `DiscardsAtSize()`, `SurveyAtAge()`, `SurveyAtSize()` | `data`, `obs`, [hist](https://msetool.openmse.com/reference/hist-class.md), [mse](https://msetool.openmse.com/reference/mse-class.md), [timeseries](https://msetool.openmse.com/reference/timeseries-class.md) |
| `Reference()` | `data`, `hist`, `mse`, [depletion](https://msetool.openmse.com/reference/depletion-class.md) |
| `Value()` | the data components |
| `Ref()` | `catchdata`, `indicesdata`; also the observation components and [pm](https://msetool.openmse.com/reference/pm-class.md) |
| `RefCV()` | `catchdata`, `indicesdata` |

The other slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object are
accessed with
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[`Years()`](https://msetool.openmse.com/reference/Years.md),
[`YearLH()`](https://msetool.openmse.com/reference/Data.md),
[`Seasons()`](https://msetool.openmse.com/reference/Years.md),
[`nArea()`](https://msetool.openmse.com/reference/Dimensions.md), and
the [Metadata](https://msetool.openmse.com/reference/Metadata.md)
accessors.

## See also

[`Data()`](https://msetool.openmse.com/reference/Data.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md)

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html)

Other slot-accessors:
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
