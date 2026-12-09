# Performance Metric Equations

Mathematical definitions of the performance metrics computed by the
[PM](https://msetool.openmse.com/reference/PM.md) functions. Notation:
`s` indexes simulation replicates, `y` indexes the projection years in
the evaluation window, and each metric is computed per management
procedure (MP).

## Status

`PM_FFMSY`: fishing mortality relative to \\F\_{MSY}\\, \$\$F\_{s,y} /
F\_{MSY,s}\$\$ with the probability metric \\P(F/F\_{MSY} \< Ref)\\.

`PM_SBSBMSY` / `PM_SPSPMSY`: spawning biomass or spawning production
relative to its value at MSY, \$\$SB\_{s,y} / SB\_{MSY,s}
\quad\text{or}\quad SP\_{s,y} / SP\_{MSY,s}\$\$ with the probability
metric \\P(SB/SB\_{MSY} \> Ref)\\ (or the SP equivalent).

`PM_SBSB0` / `PM_SPSP0`: spawning biomass or spawning production
relative to its unfished level, \$\$SB\_{s,y} / SB\_{0,s,y}
\quad\text{or}\quad SP\_{s,y} / SP\_{0,s,y}\$\$ with the probability
metric \\P(SB/SB_0 \> Ref)\\ (or the SP equivalent), where \\SB_0\\ is
the equilibrium or dynamic unfished level according to `type`.

`PM_Status`: the joint probability that a complex is neither overfished
nor experiencing overfishing, \$\$P\left(\frac{SB\_{y}}{SB\_{MSY}} \> 1
\\ \text{and}\\ \frac{F\_{y}}{F\_{MSY}} \< 1\right)\$\$ evaluated at the
complex level, where `SB` is spawning biomass or spawning production
according to `Definition`.

`PM_Kobe`: the probability of being in a quadrant of the Kobe plot, e.g.
for the red quadrant, \$\$P\left(\frac{SB\_{y}}{SB\_{MSY}} \< 1 \\
\text{and}\\ \frac{F\_{y}}{F\_{MSY}} \> 1\right)\$\$ (see
[PM](https://msetool.openmse.com/reference/PM.md) for the definition of
each quadrant).

`PM_MinStatus`: the lowest annual stock status over the evaluation
window, \$\$\min\_{y \in Y} \frac{SB\_{s,y}}{SB\_{ref,s}}\$\$ where
\\SB\_{ref}\\ is \\SB\_{MSY}\\ or \\SB_0\\ according to `Reference`.

## Safety

The Safety and Rebuild metrics are shown relative to MSY; with
`Reference = "Unfished"`, \\SB\_{MSY}\\ is replaced by the unfished
level \\SB\_{0,s,y}\\ selected by `type`.

`PM_SBSBlim` / `PM_SPSPlim`: spawning biomass or spawning production
relative to MSY, relative in turn to a limit fraction `Lim` of `SBMSY`/
`SPMSY`, \$\$\frac{SB\_{s,y}/SB\_{MSY,s}}{Lim_s} \quad\text{or}\quad
\frac{SP\_{s,y}/SP\_{MSY,s}}{Lim_s}\$\$ with the probability metric
\\P(\frac{SB/SB\_{MSY}}{Lim} \> 1)\\ (or the SP equivalent) – i.e. the
probability that `SB/SBMSY` exceeds `Lim`.

`PM_Safety`: the probability that the stock-status metric, relative to
MSY, never falls below the limit fraction `Lim` at any point during the
projection, \$\$P\left(\min\_{y \in Y} \frac{SB\_{s,y}}{SB\_{MSY,s}} \>
Lim_s\right)\$\$ where `SB` is spawning biomass or spawning production
according to `Definition`.

## Rebuild

`PM_Rebuild`: for stocks overfished (\\SB/SB\_{MSY} \< 1\\, or \\SB/SB_0
\< \mathrm{Target}\\ with `Reference = "Unfished"`) at the end of the
historical period, the probability that the stock has rebuilt to a
target multiple of \\SB\_{MSY}\\ by a target year,
\$\$P\left(\frac{SB\_{s,\mathrm{Year}}}{SB\_{MSY,s}} \>
\mathrm{Target}\right)\$\$

## Yield

`PM_Yield` / `PM_Removals` / `PM_Landings`: mean catch over the
evaluation window, \$\$\frac{1}{\|Y\|}\sum\_{y \in Y} C\_{s,y}\$\$ where
`C` is annual removals (landings + discards), or landings only, summed
over seasons in seasonal models.

`PM_LogYield`: mean log catch over the evaluation window, with catch
floored at a fraction `Floor` of the simulation's mean historical catch
\\\bar{C}^{hist}\_s\\ so that a zero catch has a finite log,
\$\$\frac{1}{\|Y\|}\sum\_{y \in Y} \log\left(\max\left(C\_{s,y},\\
\mathrm{Floor} \cdot \bar{C}^{hist}\_s\right)\right)\$\$ where `C` is
landings (default) or removals, per `Type`.

`PM_RelYield`: mean catch over the evaluation window, expressed relative
to MSY yield, \$\$\frac{1}{\|Y\|}\sum\_{y \in Y} C\_{s,y} \Big/
MSY_s\$\$ with the probability metric \\P(\mathrm{RelYield} \> Ref)\\
when `Ref` is supplied.

## Stability

`PM_AAVY` / `PM_AAVE`: average annual variability in TAC, removals,
landings (per `Type`), or effort, across management intervals,
\$\$\frac{1}{\|Y\|-1}\sum\_{y \in Y \setminus \\y_1\\}
\frac{\|C\_{s,y} - C\_{s,y-1}\|}{C\_{s,y-1}}\$\$

where `Y` is the set of management years in the evaluation window and
`y-1` denotes the preceding management year. When \\C\_{s,y-1} = 0\\,
e.g. after a closure, the relative change is 0 if \\C\_{s,y} = 0\\ and 1
otherwise, the same as the change from a positive value to 0.

`PM_Stability`: the probability that the series selected by `Type`
changes by no more than a threshold amount between one management
interval and the next, \$\$P\left(\frac{\|C\_{s,y} -
C\_{s,y-1}\|}{C\_{s,y-1}} \le \mathrm{Threshold}\right)\$\$ evaluated
per interval `y` and averaged across the evaluation window and
simulations. Relative changes from 0 are defined as for `PM_AAVY`.

`PM_TACLimited`: the probability that the change in the TAC between one
management interval and the next is at the limit of the MP,
\$\$P\left(\frac{TAC\_{s,y} - TAC\_{s,y-1}}{TAC\_{s,y-1}} \ge
\Delta^{up} \\ \text{or}\\ \frac{TAC\_{s,y-1} -
TAC\_{s,y}}{TAC\_{s,y-1}} \ge \Delta^{down}\right)\$\$ where
\\\Delta^{up}\\ and \\\Delta^{down}\\ are the maximum proportional
increase and decrease (`DeltaUp[2]` and `DeltaDown[2]` of the MP).

With `IncludeFirst = TRUE`, `y-1` of the first management year in the
evaluation window is the value in effect before it (see
[PM](https://msetool.openmse.com/reference/PM.md)).

`PM_TACAttained`: the probability that the catch reaches the TAC,
\$\$P\left(\frac{C\_{s,y}}{TAC\_{s,y}} \ge 1\right)\$\$ where
\\C\_{s,y}\\ and \\TAC\_{s,y}\\ are the catch and the TAC of complex `s`
in year `y`, summed over fleets, in the units and catch type of the
advice.

## Stat, Prob, and Mean

Every `PM_*` function returns a
[pm](https://msetool.openmse.com/reference/pm-class.md) object with
three related summaries: `Stat` is the raw metric above, computed per
simulation (and averaged over the evaluation window for the Yield-family
metrics); `Prob` is the per-simulation probability/indicator of meeting
the stated objective (`NA` for metrics with no such objective, e.g.
`PM_Yield`); `Mean` is `Prob` averaged across simulations, or — for
metrics with no `Prob` — `Stat` averaged across simulations instead.

## See also

[PM](https://msetool.openmse.com/reference/PM.md) for the full list of
performance metric functions and their arguments;
[`NewPM()`](https://msetool.openmse.com/reference/NewPM.md) to create a
custom metric.

openMSE Technical Manual: [Built-In
Metrics](https://docs.openmse.com/results-performance-metrics.html#sec-performance-builtin)
