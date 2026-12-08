# Obs Constructor and Accessor

Construct an [obs](https://msetool.openmse.com/reference/obs-class.md)
object defining the observation error structure for each data type in
the operating model, or extract the `Obs` slot from an enclosing object.

## Usage

``` r
Obs(
  Name = NULL,
  LifeHistory = NULL,
  Exploitation = NULL,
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
  Misc = list()
)

Obs(x) <- value
```

## Arguments

- Name:

  `character(1)` or an S4 object. Unique identifier for this observation
  model. Default `NULL`.

  If `Name` is an
  [om](https://msetool.openmse.com/reference/om-class.md) object,
  `Obs()` returns `Name@Obs` (the top-level observation model list)
  rather than constructing a new object. If `Name` is a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object,
  `Obs()` returns the `Obs` slot of the embedded OM (`Name@OM@Obs`). See
  *Pass-Through Access* in Details.

- LifeHistory:

  A
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  is created via
  [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
  which defines the observation error of the life history stored in
  `Data@LifeHistory`.

- Exploitation:

  An
  [exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
  is created via
  [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
  which defines the observation error of the exploitation pattern stored
  in `Data@Exploitation`.

- Effort:

  An
  [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  is created via
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- Landings:

  A [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [catchobs](https://msetool.openmse.com/reference/catchobs-class.md) is
  created via
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).
  Defines observation error for landed catch.

- Discards:

  A [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [catchobs](https://msetool.openmse.com/reference/catchobs-class.md) is
  created via
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).
  Defines observation error for discarded catch.

- CPUE:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  is created via
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).
  Defines observation error for CPUE indices.

- Survey:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  is created via
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).
  Defines observation error for fishery-independent survey indices.

- LandingsAtAge:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [compobs](https://msetool.openmse.com/reference/compobs-class.md) is
  created via
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).
  Defines observation error for landed catch-at-age composition.

- DiscardsAtAge:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [compobs](https://msetool.openmse.com/reference/compobs-class.md) is
  created via
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).
  Defines observation error for discarded catch-at-age composition.

- LandingsAtSize:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [compobs](https://msetool.openmse.com/reference/compobs-class.md) is
  created via
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).
  Defines observation error for landed catch-at-length composition.

- DiscardsAtSize:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object, or `NULL` (default). When `NULL`, an empty
  [compobs](https://msetool.openmse.com/reference/compobs-class.md) is
  created via
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).
  Defines observation error for discarded catch-at-length composition.

- SurveyAtAge, SurveyAtSize:

  [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  objects, or `NULL` (default). Observation error for survey age and
  length composition, set in the `obs` object of a survey.

- Misc:

  `list`. Miscellaneous additional objects. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- value:

  A two-level named list of
  [obs](https://msetool.openmse.com/reference/obs-class.md) objects, or
  a single [obs](https://msetool.openmse.com/reference/obs-class.md)
  object, to assign to the `Obs` slot.

## Value

- `Obs()` returns an
  [obs](https://msetool.openmse.com/reference/obs-class.md) object. When
  `Name` is an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object,
  returns the `Obs` slot of the embedded OM (a two-level named list of
  [obs](https://msetool.openmse.com/reference/obs-class.md) objects).

- `Obs<-` returns `x` with the `Obs` slot replaced by `value`.

## Details

### Sub-Object Initialisation

All sub-object slots are initialised to empty objects of the appropriate
class when not supplied. Empty sub-objects cause the model to skip
observation error for that data type (e.g., an empty `Landings` slot
means catch is reported without observation error). To activate
observation error for a data type, supply a sub-object with at least
`CV` specified.

### Pass-Through Access

When `Name` is an
[om](https://msetool.openmse.com/reference/om-class.md),
[hist](https://msetool.openmse.com/reference/hist-class.md), or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
`Obs()` extracts the `Obs` slot of the embedded OM rather than
constructing a new object:

- `Obs(om)` → `om@Obs`

- `Obs(hist)` → `hist@OM@Obs`

- `Obs(mse)` → `mse@OM@Obs`

The result in all cases is the two-level named list
`[[stock_complex]][[fleet_name]]` of
[obs](https://msetool.openmse.com/reference/obs-class.md) objects stored
in the OM.

### Attaching to an OM

A single [obs](https://msetool.openmse.com/reference/obs-class.md)
object can be assigned to a specific stock complex and fleet slot with:

    Obs(om) <- MyObs           # replaces the full Obs list

Individual sub-objects are more commonly set directly on the `obs`
object before it is inserted into the OM.

## See also

- [obs](https://msetool.openmse.com/reference/obs-class.md) for the
  class definition and slot-level documentation.

- [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) for
  sub-object constructors.

- [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
  [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md)
  for the life history and exploitation sub-objects.

- [data](https://msetool.openmse.com/reference/data-class.md) and
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for the
  complementary observed-values object.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md)
  for converting legacy
  [Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md)
  objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html), [Generating
Data](https://docs.openmse.com/generate-data.html), [Conditioning the
Obs Object](https://docs.openmse.com/conditioning-obs.html), [Fishery
Data and Observations](https://docs.openmse.com/tech-observations.html)

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
[`catchobs-class`](https://msetool.openmse.com/reference/catchobs-class.md),
[`compobs-class`](https://msetool.openmse.com/reference/compobs-class.md),
[`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md),
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)

## Examples

``` r
# Empty obs object
obs <- Obs()
obs
#> 
#> ── An `?MSEtool::obs-class()` Object ──
#> 
#> `Name`: not specified
#> 
#> `LifeHistory`: not specified
#> `Exploitation`: not specified
#> `Effort`: not specified
#> `Landings`: not specified
#> `Discards`: not specified
#> `CPUE`: not specified
#> `Survey`: not specified
#> `LandingsAtAge`: not specified
#> `DiscardsAtAge`: not specified
#> `LandingsAtSize`: not specified
#> `DiscardsAtSize`: not specified
#> `SurveyAtAge`: not specified
#> `SurveyAtSize`: not specified

# Obs with catch observation error specified
obs <- Obs(
  Name     = "MyObs",
  Landings = CatchObs(CV = 0.2, Bias = 1.0),
  CPUE     = IndicesObs(CV = 0.3)
)
```
