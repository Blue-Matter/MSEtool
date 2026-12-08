# Fleet

Construct and manipulate a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object
defining the exploitation characteristics of a fleet for a stock in an
operating model.

## Usage

``` r
Fleet(
  Name = NULL,
  Effort = new("effort"),
  Catchability = new("catchability"),
  Selectivity = new("selectivity"),
  Retention = new("retention"),
  DiscardMortality = new("discardmortality"),
  Closure = array(),
  WeightFleetRetained = array(),
  WeightFleetSelected = array(),
  Bioeconomic = new("bioeconomic"),
  Dynamics = list(),
  Misc = list()
)

Closure(x)

Closure(x) <- value

WeightFleetRetained(x)

WeightFleetRetained(x) <- value

WeightFleetSelected(x)

WeightFleetSelected(x) <- value

Fleet(x) <- value
```

## Arguments

- Name:

  Character or `NULL`. Fleet name, or an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object for
  pass-through access (see Details).

- Effort:

  An [effort](https://msetool.openmse.com/reference/effort-class.md)
  object defining historical fishing effort, spatial distribution, and
  targeting. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md) for full
  documentation. Default is an empty
  [effort](https://msetool.openmse.com/reference/effort-class.md). When
  `Name` is an [om](https://msetool.openmse.com/reference/om-class.md)
  object, a numeric value here indexes the stock within the OM (see
  Details).

- Catchability:

  A
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object defining gear efficiency and optional projected-year
  stochasticity or trends. See
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  for full documentation. Default is an empty
  [catchability](https://msetool.openmse.com/reference/catchability-class.md).
  When `Name` is an
  [om](https://msetool.openmse.com/reference/om-class.md) object and
  `Effort` is numeric, a numeric value here further indexes the fleet
  within the stock (see Details).

- Selectivity:

  A
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object defining selectivity-at-age, -at-length, or -at-weight.
  Required for all fleets. See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  for full documentation. Default is an empty
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md).

- Retention:

  A
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object defining retention-at-age, -at-length, or -at-weight. Optional.
  If not specified, all age and length classes are assumed fully
  retained during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).
  See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  for full documentation. Default is an empty
  [retention](https://msetool.openmse.com/reference/retention-class.md).

- DiscardMortality:

  A
  [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
  object defining the proportion of discarded catch that dies. Optional.
  If not specified, discard mortality is set to 0 (all discards survive)
  during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).
  See
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  for full documentation. Default is an empty
  [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md).

- Closure:

  Numeric array or `NULL`. Spatio-temporal closure schedule with
  dimensions `Sim x Year x Area`. Values of 1 indicate an open area; 0
  indicates a closed area. The fleet does not fish an area closed for
  every stock it catches; in an area closed for some stocks only, it
  releases those stocks. The `Sim` and `Year` dimensions may be length 1
  (replicated internally). Default is an empty array; if not specified,
  [`PopulateClosure()`](https://msetool.openmse.com/reference/PopulateClosure.md)
  sets all areas to open (1) across all simulations and years.

- WeightFleetRetained:

  Numeric array or `NA`. Mean weight-at-age of fish retained (landed) by
  this fleet (`Sim x Age x Year`), selectivity- and retention-weighted.
  Used to convert landed numbers-at-age to landed biomass. If `NA`
  (default),
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
  computes it from selectivity, retention, and the stock's
  weight-at-length. Accessed via `WeightFleetRetained()`.

- WeightFleetSelected:

  Numeric array or `NA`. Mean weight-at-age of fish selected
  (encountered, before retention) by this fleet (`Sim x Age x Year`),
  selectivity-weighted only. Combined with `WeightFleetRetained` to
  compute discards biomass. If `NA` (default),
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
  computes it from selectivity and the stock's weight-at-length.

- Bioeconomic:

  A
  [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
  object. Not used in simulations. Default is an empty
  [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md).

- Dynamics:

  List. Not used. Default [`list()`](https://rdrr.io/r/base/list.html).

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md) object
  or an [om](https://msetool.openmse.com/reference/om-class.md) object
  for `Fleet<-`.

- value:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md) object
  or named list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects
  for `Fleet<-`.

## Value

- `Fleet()` returns a
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) object.
  If `Name` is an
  [om](https://msetool.openmse.com/reference/om-class.md) object,
  returns the fleet list or a specific fleet from the OM.

- `Fleet<-` returns the
  [om](https://msetool.openmse.com/reference/om-class.md) object `x`
  with the `Fleet` slot updated.

- `Closure()`, `WeightFleetRetained()`, and `WeightFleetSelected()`
  return the corresponding slot from the
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) object
  `x`.

- Their replacement forms return `x` with the corresponding slot
  updated.

## Details

A [fleet](https://msetool.openmse.com/reference/fleet-class.md) object
describes the fishing characteristics of a fleet for a particular stock
in an operating model, including effort dynamics, catchability,
selectivity, retention, discard mortality, and spatial closures.

### Required and Optional Components

[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
and [`Effort()`](https://msetool.openmse.com/reference/Effort.md) are
required for all fleets. All other components are optional and will use
default values if not specified:

- [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md):
  defaults to efficiency = 1 across all years.

- [`Retention()`](https://msetool.openmse.com/reference/Retention.md):
  defaults to full retention for all age and length classes.

- [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md):
  defaults to 0 (all discards survive).

- `Closure`: defaults to 1 (all areas open) across all simulations and
  years.

- `WeightFleetRetained`/`WeightFleetSelected`: computed from
  selectivity, retention, and the stock's weight-at-length.

### Pass-Through Access from an OM

When `Name` is an
[om](https://msetool.openmse.com/reference/om-class.md) object, or a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object (using
its embedded `OM`), `Fleet()` acts as an accessor rather than a
constructor:

- `Fleet(om)` returns the full fleet list (`om@Fleet`).

- `Fleet(om, st)` returns all fleets for stock index `st`
  (`om@Fleet[[st]]`), where `st` is passed via the `Effort` argument.

- `Fleet(om, st, fl)` returns fleet `fl` for stock `st`
  (`om@Fleet[[st]][[fl]]`), where `fl` is passed via the `Catchability`
  argument.

`Closure()`, `WeightFleetRetained()`, and `WeightFleetSelected()` accept
a [fleet](https://msetool.openmse.com/reference/fleet-class.md) object,
or an [om](https://msetool.openmse.com/reference/om-class.md),
[hist](https://msetool.openmse.com/reference/hist-class.md), or
[mse](https://msetool.openmse.com/reference/mse-class.md) object or a
list of fleets, for which they return a list with the slot of each
fleet. Their replacement forms follow the rules for fleet components
described in
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
under *Pass-Through Access*; `Closure<-` also accepts an
[advice](https://msetool.openmse.com/reference/advice-class.md) object.

### Assigning Fleets to an OM

[`Stock()`](https://msetool.openmse.com/reference/Stock.md) objects must
be added to the OM before fleets. A single
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object
assigned with `Fleet(om) <- MyFleet` is applied to all stocks using the
fleet name. A list must be structured as a stock-indexed list of fleet
lists.

### Bookkeeping Slots

The slots `nYear`, `pYear`, `nSim`, `CurrentYear`, `Years`, and
`Seasons` are inherited from the paired
[stock](https://msetool.openmse.com/reference/stock-class.md) object
automatically when
[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
is called and do not need to be set manually.

### Closure Array

`Closure` has dimensions `Sim x Year x Area`. The `Sim` and `Year`
dimensions may be length 1 (replicated internally by
[`PopulateClosure()`](https://msetool.openmse.com/reference/PopulateClosure.md)).
If the array is empty or `NULL`, all areas are set to open (1) across
all simulations and years. Dimension names for `Sim`, `Year`, and `Area`
are added automatically if missing.

Individual slots may be accessed or modified using
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
`Closure()`, `WeightFleetRetained()`, `WeightFleetSelected()`, and
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

## See also

- [fleet](https://msetool.openmse.com/reference/fleet-class.md) for the
  class definition and slot-level documentation.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [`Effort()`](https://msetool.openmse.com/reference/Effort.md),
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md),
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  for sub-object constructors.

- [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
  for how fleet components are expanded across simulations and years.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html), [Fleet
Schedules](https://docs.openmse.com/tech-fleet-schedules.html)

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)

## Examples

``` r
## ---- Minimal Fleet object ----
# Effort and Selectivity are required. All other components use defaults:
# Catchability = 1, Retention = full, DiscardMortality = 0,
# Closure = all open, WeightFleet = stock weight-at-age.
eff <- Effort(Effort = data.frame(
  Year  = c(2000, 2010, 2024),
  Lower = c(0,    0.5,  1),
  Upper = c(0,    0.7,  1),
  CV    = c(0.1,  0.1,  0.1)
))
sel <- Selectivity(Pars = list(L5 = 20, LFS = 35, Vmaxlen = 1))

f <- Fleet(Name = "Trawl", Effort = eff, Selectivity = sel)
f
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified

## ---- Fleet with all components specified ----
f_full <- Fleet(
  Name             = "Trawl",
  Effort           = eff,
  Catchability     = Catchability(Efficiency = 0.01),
  Selectivity      = sel,
  Retention        = Retention(Pars = list(LR5 = 15, LFR = 28, Rmaxlen = 1)),
  DiscardMortality = DiscardMortality(MeanAtAge = 0.2)
)
f_full
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: a `?MSEtool::Catchability()` Object
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: a `?MSEtool::DiscardMortality()` Object
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified

## ---- Closure: partial spatio-temporal closure ----
# Closure has dimensions Sim x Year x Area (Sim/Year may be length 1 and are
# replicated internally). 1 = open, 0 = closed.
# Here area 3 is closed from 2010 onwards; areas 1 and 2 are always open.
years <- 2000:2024
closure_array <- array(1, dim = c(1, length(years), 3),
                       dimnames = list(Sim = 1, Year = years, Area = 1:3))
closure_array[1, as.character(2010:2024), 3] <- 0

f_closure <- Fleet(Name = "Trawl", Effort = eff, Selectivity = sel,
                    Closure = closure_array)
Closure(f_closure)
#> , , Area = 1
#> 
#>    Year
#> Sim 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014
#>   1    1    1    1    1    1    1    1    1    1    1    1    1    1    1    1
#>    Year
#> Sim 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024
#>   1    1    1    1    1    1    1    1    1    1    1
#> 
#> , , Area = 2
#> 
#>    Year
#> Sim 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014
#>   1    1    1    1    1    1    1    1    1    1    1    1    1    1    1    1
#>    Year
#> Sim 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024
#>   1    1    1    1    1    1    1    1    1    1    1
#> 
#> , , Area = 3
#> 
#>    Year
#> Sim 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014
#>   1    1    1    1    1    1    1    1    1    1    1    0    0    0    0    0
#>    Year
#> Sim 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024
#>   1    0    0    0    0    0    0    0    0    0    0
#> 

## ---- Slot accessors and replacement ----
Effort(f_full)
#> 
#> ── A  `?MSEtool::effort-class()` Object ──
#> 
#> `Effort` data.frame
#> • Year: 2000, 2010, and 2024
#> • Lower: 0, 0.5, and 1
#> • Upper: 0, 0.7, and 1
#> • CV: 0.1, 0.1, and 0.1
#> `Units`: not specified
#> `Distribution`: not specified
#> `Targeting`: not specified
#> `ReleaseValue`: not specified
#> `Maximum`: not specified
#> `Mode`: "Density"
#> `TripsScalar`: not specified
#> `AnglerPerTrip`: not specified
#> `Theta`: not specified
#> `StockTargetingLambda`: not specified
Catchability(f_full)
#> 
#> ── A  `?MSEtool::catchability-class()` Object ──
#> 
#> `Efficiency`: 0.01
#> `qCV`: not specified
#> `qInc`: not specified
Selectivity(f_full)
#> 
#> ── A  `?MSEtool::selectivity-class()` Object ──
#> 
#> `Pars`:
#> → "L5": 20
#> → "LFS": 35
#> → "Vmaxlen": 1
#> `Model`: `?MSEtool::DoubleNormal()`
#> 
#> `isRel`: FALSE
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `isAtLength`: TRUE
Retention(f_full)
#> 
#> ── A  `?MSEtool::retention-class()` Object ──
#> 
#> `Pars`:
#> → "LR5": 15
#> → "LFR": 28
#> → "Rmaxlen": 1
#> `Model`: `?MSEtool::DoubleNormalRetention()`
#> 
#> `isRel`: FALSE
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Classes`: not specified
#> `isAtLength`: TRUE
DiscardMortality(f_full)
#> 
#> ── A  `?MSEtool::discardmortality-class()` Object ──
#> 
#> `MeanAtAge`: 0.2
#> `MeanAtLength`: not specified
#> `Classes`: not specified
WeightFleetRetained(f_full)
#> [1] NA
WeightFleetSelected(f_full)
#> [1] NA

Selectivity(f_full)   <- Selectivity(Pars = list(L5 = 25, LFS = 40, Vmaxlen = 0.8))
Catchability(f_full)  <- Catchability(Efficiency = 0.02)

## ---- Assigning fleets to an OM ----
# Stock objects must be added to the OM before fleets.
stock1 <- Stock(Name = "Snapper")
stock2 <- Stock(Name = "Grouper")
om <- OM()
Stock(om) <- list(Snapper = stock1, Grouper = stock2)

# A single Fleet applied to all stocks by name
Fleet(om) <- f
Fleet(om)
#> $Snapper
#> $Snapper$Trawl
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 
#> $Grouper
#> $Grouper$Trawl
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 

# A stock-indexed list of fleets: stock -> fleet -> Fleet object
longline <- Fleet(Name = "Longline", Effort = eff,
                   Selectivity = Selectivity(Pars = list(SA50 = 4, SA50_95 = 2)))
Fleet(om) <- list(Snapper = list(Trawl = f), Grouper = list(Longline = longline))
Fleet(om)
#> $Snapper
#> $Snapper$Trawl
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 
#> $Grouper
#> $Grouper$Longline
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Longline"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 

## ---- Pass-through access from an OM ----
Fleet(om)        # full fleet list
#> $Snapper
#> $Snapper$Trawl
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 
#> $Grouper
#> $Grouper$Longline
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Longline"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 
Fleet(om, 1)     # all fleets for stock index 1 (Snapper)
#> $Trawl
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Trawl"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
Fleet(om, 2, 1)  # fleet index 1 for stock index 2 (Grouper -> Longline)
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "Longline"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
```
