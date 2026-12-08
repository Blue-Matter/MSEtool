# Populate an Obs Object

Populate an [obs](https://msetool.openmse.com/reference/obs-class.md)
object by expanding observation error parameters across simulation
replicates and years, generating stochastic error arrays, and applying
default values where slots are unspecified.

## Usage

``` r
PopulateObs(
  Obs,
  HistYears,
  ProjYears,
  nSim,
  AgeBins = NULL,
  SizeBins = NULL,
  CompBins = NULL
)
```

## Arguments

- Obs:

  An [obs](https://msetool.openmse.com/reference/obs-class.md) object to
  populate.

- HistYears:

  Integer vector. Calendar years of the historical period.

- ProjYears:

  Integer vector. Calendar years of the projection period.

- nSim:

  Integer. Number of simulation replicates.

- AgeBins:

  Numeric vector. Age class values used to name the `Bin` dimension of
  populated age-composition arrays. Required when `Obs@LandingsAtAge` or
  `Obs@DiscardsAtAge` is non-empty.

- SizeBins:

  Numeric vector. Lower bounds of the length bins, used to name the
  `Bin` dimension of populated size-composition arrays. Required when
  `Obs@LandingsAtSize`, `Obs@DiscardsAtSize`, or `Obs@SurveyAtSize` is
  non-empty.

  `AgeBins` and `SizeBins` may also be lists named by the complex and/or
  stocks, giving the classes of each element of a composition slot that
  is a list named by stock (see
  [obs](https://msetool.openmse.com/reference/obs-class.md)).

- CompBins:

  Optional list named by composition slot (e.g. `SurveyAtAge`), each a
  numeric vector of bins or a list of them named by the complex and/or
  stocks. Used in place of `AgeBins`/`SizeBins` for that slot, e.g. the
  bins of the observed composition data.

## Value

A populated [obs](https://msetool.openmse.com/reference/obs-class.md)
object.

## Details

`PopulateObs()` coordinates population of all observation error
components of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object,
calling a dedicated sub-function for each slot:

- Life history observation error, checked by
  [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md)
  rules

- Exploitation observation error, checked by
  [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md)
  rules

- Effort observation error via
  [`PopulateEffortObs()`](https://msetool.openmse.com/reference/PopulateEffortObs.md)

- Landed catch observation error via
  [`PopulateCatchObs()`](https://msetool.openmse.com/reference/PopulateCatchObs.md)

- Discarded catch observation error via
  [`PopulateCatchObs()`](https://msetool.openmse.com/reference/PopulateCatchObs.md)

- CPUE index observation error via
  [`PopulateIndexObs()`](https://msetool.openmse.com/reference/PopulateIndexObs.md)

- Survey index observation error via
  [`PopulateIndexObs()`](https://msetool.openmse.com/reference/PopulateIndexObs.md)

- Landed catch-at-age composition error via
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

- Discarded catch-at-age composition error via
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

- Landed catch-at-size composition error via
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

- Discarded catch-at-size composition error via
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

- Survey age and size composition error via
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

The `LifeHistory` and `Exploitation` specifications are validated and
kept as supplied; their random draws are made when the data are
generated, from the `Seed` of the operating model.

If a slot contains an empty object (as determined by
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)),
it is returned unchanged. Otherwise the slots set by the user before
population are recorded in `Misc$UserSupplied`; when conditioning on
real data,
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) uses
these values for projection years in place of the conditioned estimates.
See the individual sub-function documentation for details on expansion
rules, default values, and accepted input forms.

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateEffortObs()`](https://msetool.openmse.com/reference/PopulateEffortObs.md),
[`PopulateCatchObs()`](https://msetool.openmse.com/reference/PopulateCatchObs.md),
[`PopulateIndexObs()`](https://msetool.openmse.com/reference/PopulateIndexObs.md),
[`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Simulated Data
Generation](https://docs.openmse.com/tech-observations.html#sec-tech-observations-simulation)
