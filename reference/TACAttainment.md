# Extract TAC Attainment from an MSE Object

Reports, for every simulation, time step, stock complex, and fleet where
a TAC applied in the projection, the TAC the fleet fished to and the
catch it took.

## Usage

``` r
TACAttainment(MSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Value

A data frame with one row per simulation, stock complex, MP, time step,
and fleet with a TAC:

- `Sim`: simulation index.

- `Stock`: stock complex name (`names(OM@Complexes)`).

- `MP`: management procedure name.

- `Year`: calendar year (or decimal date for sub-annual time steps).

- `Fleet`: fleet name.

- `TAC`: the fleet's TAC in this time step, after fleet and seasonal
  allocation and implementation error, in the units and catch type
  (removals or landings) of the advice.

- `Catch`: the fleet's catch of the complex in this time step of the
  projection, in the same units and catch type.

- `Attained`: `Catch / TAC`; `NA` where the TAC is zero.

- `Limit`: `"None"` where the TAC was caught; `"Ceiling"` where the
  fleet was at its effort ceiling; `"MaxF"` where the fishing mortality
  cap (`OM@maxF`) reduced the fleet's effort (see
  [`MaxFEffect()`](https://msetool.openmse.com/reference/MaxFEffect.md));
  `"Choke"` where the fleet stopped because the TAC of another complex
  was reached first (multi-complex operating models, see
  `Imp@TAC@Compliance`); `"Solver"` where the fleet was below its
  ceiling because the effort solver did not converge (also reported by
  [`SummarizeConvergence()`](https://msetool.openmse.com/reference/SummarizeConvergence.md)).

- `Advised`: the fleet's TAC from the MP in this time step, after fleet
  and seasonal allocation and before implementation error.

- `Binding`: the stock complex whose TAC set the fleet's effort. In
  multi-complex operating models, a fleet with `Limit = "Choke"` stopped
  at this complex's TAC.

## Details

A TAC is a catch target: each fleet fishes until it has caught its share
of the TAC, or until its effort reaches a ceiling. The ceiling is the
fleet's maximum effort (`Effort@Maximum`, see
[`Effort()`](https://msetool.openmse.com/reference/Effort.md)) where one
is set, otherwise the effort at which the fishing mortality cap
(`OM@maxF`) is reached, and never more than any effort advice from the
MP. A TAC that is not caught is reported with the reason it was not
caught (`Limit`).

In seasonal operating models, each time step's TAC is that season's
share of the annual TAC (`OM@SeasonalAllocation`). A share that is not
caught in its season is not carried over to later seasons.

## See also

[`TACs()`](https://msetool.openmse.com/reference/TACs.md),
[`PM_TACAttained()`](https://msetool.openmse.com/reference/PM.md),
[`SummarizeConvergence()`](https://msetool.openmse.com/reference/SummarizeConvergence.md),
[`EffortAttainment()`](https://msetool.openmse.com/reference/EffortAttainment.md),
[`MaxFEffect()`](https://msetool.openmse.com/reference/MaxFEffect.md)

openMSE Technical Manual: [Checking Simulations and MSE
Results](https://docs.openmse.com/concept-diagnostics.html),
[Implementing Management Advice
(technical)](https://docs.openmse.com/tech-advice-implementation.html)
