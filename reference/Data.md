# Constructor and Accessor for `Data`

Creates a new
[data](https://msetool.openmse.com/reference/data-class.md) object, or
extracts the `Data` or `PPD` slot from an existing
[om](https://msetool.openmse.com/reference/om-class.md),
[hist](https://msetool.openmse.com/reference/hist-class.md), or
[mse](https://msetool.openmse.com/reference/mse-class.md) class object.

## Usage

``` r
Data(
  Name = "New Data Object",
  CommonName = NULL,
  Species = NULL,
  Agency = NULL,
  Author = NULL,
  Email = NULL,
  Region = NULL,
  Latitude = NULL,
  Longitude = NULL,
  Years = NULL,
  YearLH = NULL,
  Seasons = 1,
  nArea = 1,
  LifeHistory = NULL,
  Exploitation = NULL,
  Reference = NULL,
  Effort = NULL,
  Landings = NULL,
  Discards = NULL,
  CPUE = NULL,
  Survey = NULL,
  LandingsAtAge = NULL,
  DiscardsAtAge = NULL,
  LandingsAtSize = NULL,
  DiscardsAtSize = NULL,
  SurveyAtAge = NULL,
  SurveyAtSize = NULL,
  Advice = NULL,
  Misc = list()
)

Data(x) <- value

YearLH(x)

YearLH(x) <- value
```

## Arguments

- Name:

  Either a character string naming the new
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  an existing [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object from
  which to extract data. Defaults to `"New Data Object"`.

- CommonName:

  Optional character string. Common name of the stock.

- Species:

  Optional character string. Scientific name of the species.

- Agency:

  Optional character string. Name of the managing agency.

- Author:

  Optional character string. Name of the data author.

- Email:

  Optional character string. Contact email for the author.

- Region:

  Optional character string. Geographic region of the stock.

- Latitude:

  Optional numeric. Latitude of the stock.

- Longitude:

  Optional numeric. Longitude of the stock.

- Years:

  Vector of calendar years covered by the data. **Required** when
  attached to an OM with catch, effort or composition data; every row of
  their `Value` must be one of these years.

- YearLH:

  The last historical calendar year; always a whole integer, even when
  `Seasons > 1` and `Years` holds sub-annual decimal steps. Separates
  the historical period from the projection period. Defaults to
  `floor(max(Years))`.

- Seasons:

  A positive integer giving the number of seasons per year. Defaults to
  `1`.

- nArea:

  A positive integer giving the number of spatial areas. Defaults to
  `1`.

- LifeHistory:

  Optional. An object of class
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md),
  or a list of them named by stock. See *Life History and Exploitation*
  below.

- Exploitation:

  Optional. An object of class
  [exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md),
  a list of them named by fleet, or a list named by stock of lists named
  by fleet. See *Life History and Exploitation* below.

- Reference:

  Optional. An object of class
  [referencedata](https://msetool.openmse.com/reference/referencedata-class.md).

- Effort:

  Optional. An object of class
  [effortdata](https://msetool.openmse.com/reference/effortdata-class.md).

- Landings:

  Optional. An object of class
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  for landed catch.

- Discards:

  Optional. An object of class
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  for dead discards (fish released alive are not included).

- CPUE:

  Optional. An object of class
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  for catch-per-unit- effort indices.

- Survey:

  Optional. An object of class
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  for fishery- independent survey indices.

- LandingsAtAge:

  Optional. An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for age composition of landings.

- DiscardsAtAge:

  Optional. An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for age composition of dead discards.

- LandingsAtSize:

  Optional. An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for size composition of landings.

- DiscardsAtSize:

  Optional. An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for size composition of dead discards.

- SurveyAtAge:

  Optional. An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for age composition of survey samples, named by survey.

- SurveyAtSize:

  Optional. An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  for size composition of survey samples, named by survey.

- Advice:

  Optional. An object of class
  [advicedata](https://msetool.openmse.com/reference/advicedata-class.md)
  containing TAC and related advice.

- Misc:

  A named list for any additional user-defined data. Defaults to
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object, for
  use with `Data<-`; a
  [data](https://msetool.openmse.com/reference/data-class.md) object or
  a list of them, for `YearLH()` and `YearLH<-`.

- value:

  For `Data<-`: a
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  a list of [data](https://msetool.openmse.com/reference/data-class.md)
  objects with one per stock complex, named by complex, to assign to the
  `Data` slot. For `YearLH<-`: the last historical year.

## Value

A [data](https://msetool.openmse.com/reference/data-class.md) object, or
when `Name` is an
[mse](https://msetool.openmse.com/reference/mse-class.md) object, a list
of [data](https://msetool.openmse.com/reference/data-class.md) objects
from the `@PPD` slot. `Data<-` returns `x` with the `Data` slot replaced
by `value`. `YearLH()` returns the last historical year of the data, and
`YearLH<-` returns `x` with the `YearLH` slot replaced.

The other slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object are
accessed with the
[Metadata](https://msetool.openmse.com/reference/Metadata.md),
[Data-accessors](https://msetool.openmse.com/reference/Data-accessors.md),
[Years](https://msetool.openmse.com/reference/Years.md), and
[Dimensions](https://msetool.openmse.com/reference/Dimensions.md)
accessors, and with
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md), and
[`Advice()`](https://msetool.openmse.com/reference/Advice.md).

## Details

When `Name` is an
[om](https://msetool.openmse.com/reference/om-class.md) or
[hist](https://msetool.openmse.com/reference/hist-class.md) object, the
function returns the corresponding `@Data` slot. When `Name` is an
[mse](https://msetool.openmse.com/reference/mse-class.md) object, the
`@PPD` slot is returned instead. Otherwise, a new `data` object is
constructed from the supplied arguments.

All slot arguments default to `NULL`, in which case an empty sub-object
of the appropriate class is initialised automatically:

- `LifeHistory` →
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)

- `Exploitation` →
  [exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)

- `Reference` →
  [referencedata](https://msetool.openmse.com/reference/referencedata-class.md)

- `Effort` →
  [effortdata](https://msetool.openmse.com/reference/effortdata-class.md)

- `Landings`, `Discards` →
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)

- `CPUE`, `Survey` →
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)

- `LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`,
  `SurveyAtAge`, `SurveyAtSize` →
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)

- `Advice` →
  [advicedata](https://msetool.openmse.com/reference/advicedata-class.md)

### Stock Complexes

A [data](https://msetool.openmse.com/reference/data-class.md) object
holds the data of one stock complex. `OM@Data` is a list with one object
per complex, named by complex (see the `Complexes` argument of
[`OM()`](https://msetool.openmse.com/reference/OM.md)); when no
complexes are defined, each stock is its own complex. A single object
assigned to `OM@Data` is the data of the first complex. The catch,
effort, index, and composition data are for all stocks in the complex
combined.

### Life History and Exploitation

`LifeHistory` holds one
[lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
object per stock and `Exploitation` one
[exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)
object per stock and fleet. When the data are attached to an operating
model, a single object is converted to a list named by the stock (and,
for `Exploitation`, a list of lists named by stock and fleet) if the
stock complex has one stock and the OM has one fleet. Otherwise supply
lists named by
[`StockNames()`](https://msetool.openmse.com/reference/Names.md) and
[`FleetNames()`](https://msetool.openmse.com/reference/Names.md).

Each component of the objects (e.g. `Length`, `NaturalMortality`,
`Selectivity`) is described by `Pars` and `Model`, or by `MeanAtAge` or
`MeanAtLength`. Uncertainty in a parameter is reported as a `Pars` entry
named `<parameter>_CV`, e.g. `Linf_CV`. A component with values in
`OM@Data` is used as supplied; the observation model conditions on it
(see
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md)
and
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md)).

## See also

[data](https://msetool.openmse.com/reference/data-class.md),
[`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md),
[`LastHistYearInd()`](https://msetool.openmse.com/reference/DataHelpers.md),
[`ProjectionYear()`](https://msetool.openmse.com/reference/DataHelpers.md)

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html), [The Operating
Model:
Data](https://docs.openmse.com/start-objects.html#sec-primaryobjects-data)
