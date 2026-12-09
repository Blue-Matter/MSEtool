# Extract TAC Recommendations from an MSE Object

Extracts the total allowable catch (TAC) recommendations issued by each
management procedure (MP) in each simulation, year, stock complex, and
fleet from the `PPD` slot of an
[mse](https://msetool.openmse.com/reference/mse-class.md) object.
Returns a tidy data frame suitable for plotting and performance
indicator calculations.

## Usage

``` r
TACs(MSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Value

A data frame with columns:

- `Sim`: simulation index.

- `Stock`: stock complex name (`names(OM@Complexes)`). TAC advice is set
  per complex; for single-stock complexes this is the stock name.

- `MP`: management procedure name.

- `Year`: calendar year (or decimal date for sub-annual time steps).

- `Period`: always `"Projection"` for the reasons above.

- `Fleet`: fleet name.

- `Value`: TAC recommendation in the units of the operating model.

- `Variable`: always `"TAC"`.

## Details

An MP's `Advice(TAC = ...)` only gets recorded in the year it actually
changes (see
[`Advice()`](https://msetool.openmse.com/reference/Advice.md): a TAC
applies from the year it's issued "until a new Advice object is
returned"), so the raw recommendation history is sparse. `TACs()`
forward-fills each gap (via
[`ExtendYears()`](https://msetool.openmse.com/reference/Extend.md)) so
the returned series has one row per year the TAC was actually in effect,
not just the years it changed. Years before an MP's first recommendation
(i.e. the historical period, where no MP has run yet) are absent rather
than filled with a placeholder.

[`TAC()`](https://msetool.openmse.com/reference/TAC.md) returns the same
data frame when given an
[mse](https://msetool.openmse.com/reference/mse-class.md) object.
[`Advice()`](https://msetool.openmse.com/reference/Advice.md) returns
all of the advice issued by each MP, including effort, closures, bag
limits, and size regulations.

## See also

[`TAC()`](https://msetool.openmse.com/reference/TAC.md),
[mse](https://msetool.openmse.com/reference/mse-class.md),
[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[`PPD()`](https://msetool.openmse.com/reference/PPD.md)

openMSE Technical Manual: [The Advice
Object](https://docs.openmse.com/mp-advice-object.html)
