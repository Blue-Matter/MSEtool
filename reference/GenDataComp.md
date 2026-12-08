# Generate Composition Data

Internal functions that generate simulated age and size composition data
for fleets (`LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`,
`DiscardsAtSize`) and surveys (`SurveyAtAge`, `SurveyAtSize`):
`.GenHistDataComp()` for the historical period of one simulation, and
`.GenProjDataComp()` for one projection year of every simulation.

## Arguments

- x:

  Integer index of the simulation replicate.

- Data:

  A `data` object of the stock complex.

- Hist, Proj:

  A `hist` class object.

- HistYears:

  Numeric vector of historical years.

- DataYear:

  Numeric. The calendar year to generate data for.

- YearsAll:

  Numeric vector of historical and projection years.

- i:

  Integer index of the stock complex.

- stocks:

  Integer vector of stock indices in the complex.

- nSim:

  Integer. Number of simulation replicates.

- type:

  Character. The composition slot.

- Area:

  Integer area of an area view of `Proj`, or `NULL`. Keys the random
  draws of the area.

## Value

`.GenHistDataComp()` returns the composition slot of `Data`.
`.GenProjDataComp()` returns a list of length `nSim` of composition
slots with `DataYear` appended.

## Details

### Elements

A composition slot holds one
[compdata](https://msetool.openmse.com/reference/compdata-class.md)
object or a list named by the complex and/or its stocks (see
[data](https://msetool.openmse.com/reference/data-class.md)). Real
historical data are returned unchanged. Otherwise the elements follow
the composition slots of the `obs` objects: a single
[compobs](https://msetool.openmse.com/reference/compobs-class.md) object
generates data for all stocks of the complex combined, and a list named
by stock generates data for each stock. In projection years the elements
of the historical data are extended, and a single
[compobs](https://msetool.openmse.com/reference/compobs-class.md) object
applies to every element.

### True composition

The true composition of a fleet is the catch-at-age or catch-at-size of
the element's stocks, summed over stocks and areas. The true composition
of a survey is the survey's selected numbers-at-age (and, for size,
multiplied by the age-length key) of the element's stocks.

### Sampling

For each year with a `SampleSize` \\n\\, a sample of \\n\\ fish is drawn
with expected proportions \\w_b \propto q_b \exp(\mathrm{Shift}\_b)\\,
where \\q\\ is the true composition normalised to proportions, and the
variance of a multinomial sample of \\E = \Theta \cdot \mathrm{ESS}\\
fish (`.SampleComp()`): a multinomial draw when \\E \ge n\\, a
Dirichlet-multinomial draw with concentration \\n (E - 1) / (n - E)
\cdot w\\ when \\1 \< E \< n\\, and all \\n\\ fish in one class when \\E
\le 1\\. A fleet or survey whose
[compobs](https://msetool.openmse.com/reference/compobs-class.md)
objects are `Joint` in several stock elements is drawn as one sample
over the classes of all those elements, with the `SampleSize`, `ESS`,
and `Theta` of the first.

In projection years, values of `OM@Data` for `DataYear` are used in
place of simulated values, and no composition is drawn when the gap
between the last historical observation and the last historical year
exceeds `MaxGap`.

## See also

[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`rDirichletMultinomial()`](https://msetool.openmse.com/reference/rDirichletMultinomial.md)
