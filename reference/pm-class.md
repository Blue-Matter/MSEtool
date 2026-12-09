# `pm` Class

Stores the result of evaluating a performance metric (PM) function
against an [mse](https://msetool.openmse.com/reference/mse-class.md)
object (or a list of
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
combined via
[`CombineMSE()`](https://msetool.openmse.com/reference/CombineMSE.md)).
Replaces the legacy `PMobj` class.

## Slots

- `Name`:

  Character. Short name of the performance metric.

- `Caption`:

  Character. Description of the performance metric, used for
  plotting/reporting.

- `Stat`:

  Array with dimensions `Sim x Stock x MP`. The underlying statistic
  (e.g. `SB/SBMSY`), averaged over the `Years` window, on its natural
  scale.

- `Ref`:

  Numeric. Reference/threshold value the statistic is compared against.

- `Prob`:

  Array with dimensions `Sim x Stock x MP`. Probability (proportion of
  years in `Years` meeting the objective) per simulation. Always scaled
  so that higher values are better outcomes.

- `Mean`:

  Array with dimensions `Stock x MP`. `Prob` averaged over `Sim`.

- `MPs`:

  Character vector. Names of the MPs evaluated.

- `Years`:

  Numeric vector. Projection years over which the PM was calculated.

## See also

[PM](https://msetool.openmse.com/reference/PM.md) for the full list of
performance metric functions,
[PM-equations](https://msetool.openmse.com/reference/PM-equations.md)
for their mathematical definitions, and
[`CombineMSE()`](https://msetool.openmse.com/reference/CombineMSE.md).

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

openMSE Technical Manual: [The pm
Object](https://docs.openmse.com/results-performance-metrics.html#sec-performance-pm)
