# The `data` S4 Class

The `data` class stores observed or simulated fishery data used by an
[`OM()`](https://msetool.openmse.com/reference/OM.md) object. Data may
include life-history information, exploitation patterns, catches,
indices, age and size compositions, and management advice.

## Details

A `data` object holds the data of one stock complex. `OM@Data` is a list
with one `data` object per complex, named by complex (see the
`Complexes` argument of
[`OM()`](https://msetool.openmse.com/reference/OM.md)); when no
complexes are defined, each stock is its own complex. The catch, effort,
index, and composition slots hold data for all stocks in the complex
combined. `LifeHistory` and `Exploitation` hold values for each stock in
the complex.

Objects should be created with the
[`Data()`](https://msetool.openmse.com/reference/Data.md) constructor,
which initialises all sub-object slots to empty objects of the
appropriate class when not supplied.

## Slots

- `Name`:

  Optional character string. Name of the data object.

- `CommonName`:

  Optional character string. Common name of the stock.

- `Species`:

  Optional character string. Scientific name of the species.

- `Agency`:

  Optional character string. Name of the managing agency.

- `Author`:

  Optional character string. Name(s) of the data author(s).

- `Email`:

  Optional character string. Contact email(s) for the author(s).

- `Region`:

  Optional character string. Geographic region of the stock.

- `Latitude`:

  Optional numeric. Latitude of the stock in decimal degrees.

- `Longitude`:

  Optional numeric. Longitude of the stock in decimal degrees.

- `Years`:

  Numeric vector of calendar years covered by the data.

- `YearLH`:

  Numeric. The last historical calendar year (always a whole integer,
  even when `Seasons > 1` and `Years` holds sub-annual decimal steps),
  separating the historical period from the projection period. Defaults
  to `floor(max(Years))` when not supplied to
  [`Data()`](https://msetool.openmse.com/reference/Data.md).

- `Seasons`:

  Positive integer. Number of seasons per year. Defaults to `1`.

- `nArea`:

  Positive integer. Number of spatial areas. Defaults to `1`.

- `LifeHistory`:

  An object of class
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  containing biological parameters such as growth, maturity, and natural
  mortality, or a list of them named by stock. In an
  [om](https://msetool.openmse.com/reference/om-class.md), a single
  object is converted to a list named by the stock when the complex has
  one stock. Simulated data hold one element per stock in the complex.
  See
  [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md).

- `Exploitation`:

  An object of class
  [exploitationdata](https://msetool.openmse.com/reference/exploitationdata-class.md)
  containing selectivity, retention, and discard mortality parameters,
  or a list of them named by fleet, or a list named by stock of lists
  named by fleet. In an
  [om](https://msetool.openmse.com/reference/om-class.md), a single
  object is converted to the nested list when the complex has one stock
  and the OM has one fleet. See
  [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md).

- `Reference`:

  An object of class
  [referencedata](https://msetool.openmse.com/reference/referencedata-class.md)
  containing MSY-based reference points. Empty in simulated data.

- `Effort`:

  An object of class
  [effortdata](https://msetool.openmse.com/reference/effortdata-class.md)
  containing fishing effort time series.

- `Landings`:

  An object of class
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  containing landed catch time series.

- `Discards`:

  An object of class
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  containing dead discards time series. Fish released alive are not
  included: convert total discards to dead discards with the discard
  mortality assumed in the operating model before adding them.

- `CPUE`:

  An object of class
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  containing catch-per-unit-effort indices.

- `Survey`:

  An object of class
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  containing fishery-independent survey indices.

- `LandingsAtAge`:

  An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  containing age composition of landed catch.

- `DiscardsAtAge`:

  An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  containing age composition of dead discards.

- `LandingsAtSize`:

  An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  containing size composition of landed catch.

- `DiscardsAtSize`:

  An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  containing size composition of dead discards.

- `SurveyAtAge`:

  An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  containing age composition of survey samples, named by survey
  (matching `Survey`).

- `SurveyAtSize`:

  An object of class
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)
  containing size composition of survey samples, named by survey.

- `Advice`:

  An object of class
  [advicedata](https://msetool.openmse.com/reference/advicedata-class.md)
  containing TAC recommendations and related management advice.

- `Misc`:

  A named list for any additional user-defined data. Defaults to
  [`list()`](https://rdrr.io/r/base/list.html).

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

## Stock-specific data

`Landings`, `Discards`, `CPUE`, `Survey`, and the composition slots each
hold one object, with data for all stocks of the complex combined, or a
list of objects named by the complex name and/or the names of stocks in
the complex. An element named by a stock holds data for that stock only;
an element named by the complex holds data for all its stocks combined.
Each element may hold a subset of the fleets or indices, and covers
`Years`. Catch and index values for a fleet or index in a year are held
at one level only. Compositions of the complex and of its stocks for the
same fleet and year are independent samples; compositions of several
stocks for the same fleet and year are one sample when the fleet is
`Joint` in those elements (see
[compdata](https://msetool.openmse.com/reference/compdata-class.md)).

## Data by area

`Landings`, `Discards`, `Effort`, and the fleet composition slots
(`LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`)
may hold their data by area of the operating model: `Value`, `CV`, `Ref`
and `RefCV` then have a trailing dimension named `Area`, with one entry
for each area, named `"1"` to the number of areas. Every element of a
slot holds its data by area, or none does. Indices and survey
compositions are not held by area; an index or survey of part of the
stock area is its own index, with `Areas` set in its
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

Data by area are simulated when `ByArea = TRUE` in the
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md) or
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) objects
of the operating model, and real data by area condition the observation
error of each area separately. Accessors such as
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)
return values summed over areas unless `byArea = TRUE`, and management
procedures receive data summed over areas unless the MP function has the
attribute `ByArea` set to `TRUE` (see the `MPs` argument of
[`Project()`](https://msetool.openmse.com/reference/Project.md)).

## See also

[`Data()`](https://msetool.openmse.com/reference/Data.md)

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html), [The Operating
Model:
Data](https://docs.openmse.com/start-objects.html#sec-primaryobjects-data)
