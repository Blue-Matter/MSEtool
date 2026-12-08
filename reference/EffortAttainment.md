# Extract Effort Attainment from an MSE Object

Reports, for every simulation, time step, and fleet whose effort was set
by effort advice from the MP in the projection, the effort the MP
advised and the effort the fleet fished.

## Usage

``` r
EffortAttainment(MSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Value

A data frame with one row per simulation, MP, time step, and fleet with
effort advice:

- `Sim`: simulation index.

- `MP`: management procedure name.

- `Year`: calendar year (or decimal date for sub-annual time steps).

- `Fleet`: fleet name.

- `Advised`: the effort advised by the MP. Where several stock complexes
  advise effort for a fleet, the advice of the complex that sets its
  effort (see `Imp@Effort@Compliance`).

- `Implemented`: the advised effort after implementation error
  (`Imp@Effort@Error`).

- `Effort`: the effort the fleet fished (`Effort(MSE)`).

- `Fished`: `Effort / Implemented`.

- `Limit`: `"None"` where the implemented effort was fished in full;
  otherwise the first limit that reduced it: `"Maximum"`, `"BagLimit"`,
  or `"MaxF"`.

## Details

Advised effort is fished in full unless a limit applies. The fleet's
maximum effort (`Effort@Maximum`, see
[`Effort()`](https://msetool.openmse.com/reference/Effort.md)) caps it;
a bag limit with `ClosureMode = "stop"` shortens the fishing time of
each trip (see
[`BagLimitEffect()`](https://msetool.openmse.com/reference/BagLimitEffect.md));
and the cap on fishing mortality (`OM@maxF`) scales down the fishing of
all fleets in an area where it is exceeded (see
[`MaxFEffect()`](https://msetool.openmse.com/reference/MaxFEffect.md)).
A fleet with both effort and TAC advice fishes to its TAC, with the
effort advice as a ceiling, and is reported by
[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md).

Relative effort advice (`EffType = "Rel"`) is reported as absolute
effort. In seasonal operating models, annual effort advice is reported
as each time step's share.

## See also

[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md),
[`MaxFEffect()`](https://msetool.openmse.com/reference/MaxFEffect.md),
[`BagLimitEffect()`](https://msetool.openmse.com/reference/BagLimitEffect.md)

openMSE Technical Manual: [Checking Simulations and MSE
Results](https://docs.openmse.com/concept-diagnostics.html),
[Implementing Management Advice
(technical)](https://docs.openmse.com/tech-advice-implementation.html)
