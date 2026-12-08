# Stock Constructor and Accessors

Construct a
[stock](https://msetool.openmse.com/reference/stock-class.md) object
defining the biological and population-dynamics properties of a stock,
or access and replace the `Stock` slot of an enclosing S4 object (e.g.,
an [om](https://msetool.openmse.com/reference/om-class.md) object).

## Usage

``` r
Stock(
  Name = "New Stock Object",
  CommonName = NULL,
  Species = NULL,
  Ages = NULL,
  Length = NULL,
  Weight = NULL,
  NaturalMortality = NULL,
  Maturity = NULL,
  Fecundity = NULL,
  SRR = NULL,
  Spatial = NULL,
  Depletion = NULL,
  ProcessError = NULL,
  Seasons = 1,
  Misc = list()
)

Stock(x) <- value
```

## Arguments

- Name:

  `character(1)`. Unique stock identifier used throughout model output.
  Alternatively, an S4 object that contains a `Stock` slot (e.g., an
  [om](https://msetool.openmse.com/reference/om-class.md) object), or a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, in
  which case `Stock()` acts as a pass-through accessor — see
  *Pass-Through Access*. Default `"New Stock Object"`.

- CommonName:

  `character(1)`. Common name of the species (e.g., `"Atlantic cod"`).
  When `Name` is an S4 object and `CommonName` is `numeric`, it is
  treated as a list index for multi-stock `Stock` slots — see
  *Pass-Through Access*. Default `NULL`.

- Species:

  `character(1)`. Scientific name of the species (e.g.,
  `"Gadus morhua"`). Default `NULL`.

- Ages:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object
  defining the age structure and plus-group age. If `NULL` (default), an
  empty [ages](https://msetool.openmse.com/reference/ages-class.md) is
  created via [`Ages()`](https://msetool.openmse.com/reference/Ages.md).

- Length:

  A [length](https://msetool.openmse.com/reference/length-class.md)
  object specifying the length-at-age growth schedule. If `NULL`
  (default), created via
  [`Length()`](https://msetool.openmse.com/reference/Length.md).

- Weight:

  A [weight](https://msetool.openmse.com/reference/weight-class.md)
  object specifying the weight-at-age and weight-at-length schedules. If
  `NULL` (default), created via
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md).

- NaturalMortality:

  A
  [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  object specifying natural mortality rate(s), optionally age- or
  length-varying. If `NULL` (default), created via
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md).

- Maturity:

  A [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  object specifying the maturity schedule as a function of age, length,
  or weight. If `NULL` (default), created via
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md).

- Fecundity:

  A
  [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  object specifying egg production as a function of age or length.
  Optional. When `NULL` (default), spawning production (`SProduction`)
  equals spawning biomass (`SBiomass`, i.e. mature weight-at-age). When
  populated, `SProduction` is in the units of the `Fecundity` object
  (e.g. eggs). If `NULL` (default), created via
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md).

- SRR:

  A [srr](https://msetool.openmse.com/reference/srr-class.md) object
  specifying the stock-recruitment relationship and recruitment
  variability. Created via
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md)

- Spatial:

  A [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object specifying spatial structure and movement dynamics. Optional —
  leave empty for single-area (non-spatial) models. If `NULL` (default),
  created via
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md).

- Depletion:

  A
  [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  object specifying depletion assumptions at the start (`Initial`)
  and/or end (`Final`) of the historical period, relative to a reference
  biomass (default `"B0"`). When `Final` is specified, `Efficiency` in
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  is optimised to achieve the target terminal depletion, overwriting any
  existing values. If `NULL` (default), created via
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md).

- ProcessError:

  A
  [processerror](https://msetool.openmse.com/reference/processerror-class.md)
  object specifying process error in the numbers-at-age. If `NULL`
  (default), created via
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  (no process error).

- Seasons:

  `integer(1)`. Number of seasons per calendar year. Use values greater
  than `1` for within-year dynamics (e.g., `4` for quarterly seasons).
  Default `1`. Must match the time units set in
  [`Ages()`](https://msetool.openmse.com/reference/Ages.md).

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [stock](https://msetool.openmse.com/reference/stock-class.md)
  object, or an S4 object with a `Stock` slot, for use with accessor and
  replacement functions.

- value:

  For `Stock<-`: a
  [stock](https://msetool.openmse.com/reference/stock-class.md) object,
  or a list of
  [stock](https://msetool.openmse.com/reference/stock-class.md) objects
  for multi-stock operating models.

## Value

- `Stock()` returns a
  [stock](https://msetool.openmse.com/reference/stock-class.md) object.
  If `Name` is an S4 object with a `Stock` slot, returns that slot (or
  an indexed element for list-valued slots).

- `Stock<-` returns `x` with the `Stock` slot replaced by `value`.

`Name`, `CommonName`, and `Species` are accessed with the
[Metadata](https://msetool.openmse.com/reference/Metadata.md) accessors.

## Details

### Object Structure

A [stock](https://msetool.openmse.com/reference/stock-class.md) object
aggregates all biological components needed to simulate stock dynamics:

- age structure
  ([`Ages()`](https://msetool.openmse.com/reference/Ages.md));

- somatic growth
  ([`Length()`](https://msetool.openmse.com/reference/Length.md),
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md));

- survival
  ([`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md));

- reproduction
  ([`Maturity()`](https://msetool.openmse.com/reference/Maturity.md),
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md),
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md));

- initial conditions
  ([`Depletion()`](https://msetool.openmse.com/reference/Depletion.md));

- and optional spatial structure
  ([`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)).

### Required vs Optional Components

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md),
[`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md),
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md), and
[`SRR()`](https://msetool.openmse.com/reference/SRR.md) are required. If
any are omitted, empty objects with default slots are created
automatically, but the model will not run until the required parameters
within each sub-object are populated.

[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md) and
[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) are
optional. Omitting
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
causes `SProduction` to equal `SBiomass`. Omitting
[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) implies
a single well-mixed area.

[`Depletion()`](https://msetool.openmse.com/reference/Depletion.md) is
also optional. Omitting it (or leaving both `Initial` and `Final` as
`NULL`) means the stock starts unfished and terminal depletion is
determined by the
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) and
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
parameters.

### Pass-Through Access from an Enclosing Object

When `Name` is an S4 object with a `Stock` slot (e.g., an
[om](https://msetool.openmse.com/reference/om-class.md)), or a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object (using
its embedded `OM`), `Stock()` returns the slot rather than constructing
a new object:

- `Stock(om)` returns `om@Stock`.

- `Stock(om, i)` returns `om@Stock[[i]]` when `om@Stock` is a list
  (multi-stock model), or `om@Stock` when it is a single
  [stock](https://msetool.openmse.com/reference/stock-class.md).

The index `i` is passed via the `CommonName` argument.

### Bookkeeping Slots

The slots `nYear`, `pYear`, `nSim`, `CurrentYear`, and `Years` are
initialised to working defaults (`20`, `30`, `48`, the current calendar
year, and the corresponding year vector). These are set from the
[`OM()`](https://msetool.openmse.com/reference/OM.md) by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md), so
they need not be set manually.

## See also

- [stock](https://msetool.openmse.com/reference/stock-class.md) for the
  class definition and slot-level documentation.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [`Ages()`](https://msetool.openmse.com/reference/Ages.md),
  [`Length()`](https://msetool.openmse.com/reference/Length.md),
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md),
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md),
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md),
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md),
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md),
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md),
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  for the sub-object constructors.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for how
  `Pars`, `Model`, and `MeanAt*` arrays are specified across
  sub-objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html), [Life
History Schedules](https://docs.openmse.com/tech-life-history.html)

Other stock:
[`stock-class`](https://msetool.openmse.com/reference/stock-class.md)

## Examples

``` r
# ---- Minimal stock (required sub-objects only) ----

## Sub-objects with empty Pars are created automatically.
## The model will not run until each sub-object is fully specified.
## Nominally Gadus morhua but with made-up paramater values!!
stk <- Stock(Name = "Atlantic cod", CommonName = "Atlantic cod",
             Species = "Gadus morhua")
stk
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Atlantic cod"
#> `CommonName`: "Atlantic cod"
#> `Species`: "Gadus morhua"
#> 
#> `Ages`: not specified
#> `Length`: not specified
#> `Weight`: not specified
#> `NaturalMortality`: not specified
#> `Maturity`: not specified
#> `Fecundity`: not specified
#> `SRR`: not specified
#> `Spatial`: not specified
#> `Depletion`: not specified
#> `ProcessError`: not specified

# ---- Fully specified stock ----

stk <- Stock(
  Name             = "Atlantic cod",
  CommonName       = "Atlantic cod",
  Species          = "Gadus morhua",
  Ages             = Ages(MaxAge = 20),
  Length           = Length(Pars = list(Linf = 120, K = 0.2, t0 = -0.1)),
  Weight           = Weight(Pars = list(a = 0.008, b = 3.0)),
  NaturalMortality = NaturalMortality(Pars = list(M = 0.2)),
  Maturity         = Maturity(Pars = list(L50 = 50, L50_95 = 10)),
  SRR              = SRR(Pars = list(h = 0.7), R0 = 1000, SD = 0.4),
  Depletion        = Depletion(Final = 0.4)
)
stk
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Atlantic cod"
#> `CommonName`: "Atlantic cod"
#> `Species`: "Gadus morhua"
#> 
#> `Ages`: an `?MSEtool::Ages()` Object
#> `Length`: a `?MSEtool::Length()` Object
#> `Weight`: a `?MSEtool::Weight()` Object
#> `NaturalMortality`: a `?MSEtool::NaturalMortality()` Object
#> `Maturity`: a `?MSEtool::Maturity()` Object
#> `Fecundity`: not specified
#> `SRR`: a `?MSEtool::SRR()` Object
#> `Spatial`: not specified
#> `Depletion`: a `?MSEtool::Depletion()` Object
#> `ProcessError`: not specified

# ---- Accessing sub-objects ----

Ages(stk)
#> 
#> ── An `?MSEtool::ages-class()` Object ──
#> 
#> `MinAge`: 0
#> `MaxAge`: 20
#> `Units`: "year"
#> `PlusGroup`: TRUE
#> `Classes`: "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12",
#> "13", "14", "15", "16", "17", …, "19", and "20+"
Length(stk)
#> 
#> ── A  `?MSEtool::length-class()` Object ──
#> 
#> `Pars`:
#> → "Linf": 120
#> → "K": 0.2
#> → "t0": -0.1
#> `Model`: `?MSEtool::vonBert()`
#> 
#> `Units`: "mm"
#> `MeanAtAge`: not specified
#> `CVatAge`: 0.1
#> `Dist`: "normal"
#> `TruncSD`: 2
#> 
#> `Timing`: 0
#> `Random`: not specified
#> `ALK`: not specified
#> `Classes`: not specified
NaturalMortality(stk)
#> 
#> ── A  `?MSEtool::naturalmortality-class()` Object ──
#> 
#> `Pars`:
#> → "M": 0.2
#> `Model`: `?MSEtool::MortalityAtAge()`
#> 
#> `Units`: "year"
#> `MeanAtAge`: not specified
#> `MeanAtLength`: not specified
#> `MeanAtWeight`: not specified
#> `Random`: not specified
#> `Classes`: not specified
SRR(stk)
#> 
#> ── A  `?MSEtool::srr-class()` Object ──
#> 
#> `Pars`:
#> → "h": 0.7
#> `Model`: `?MSEtool::BevertonHolt()`
#> 
#> `R0`: 1000
#> `SD`: 0.4
#> `AC`: not specified
#> `SPFrom`: not specified
#> `ShareSPFrom`: TRUE
#> `TruncSD`: 3
#> 
#> `RecDevInit`: not specified
#> `RecDevHist`: not specified
#> `RecDevProj`: not specified
#> `SpawnTimeFrac`: 0
#> `SpawnLag`: not specified
#> `RelRecFun`: not specified
#> `Units`: 1
Depletion(stk)
#> 
#> ── A  `?MSEtool::depletion-class()` Object ──
#> 
#> `Initial`: not specified
#> `Final`: 0.4
#> `Reference`: "B0"

# ---- Replacing sub-objects ----

Length(stk) <- Length(Pars = list(Linf = c(100, 140), K = 0.2, t0 = -0.1))
Maturity(stk) <- Maturity(Pars = list(A50 = 4, A50_95 = 2))

# ---- Species name accessors ----

CommonName(stk)
#> [1] "Atlantic cod"
Species(stk)
#> [1] "Gadus morhua"
CommonName(stk) <- "Cod"
Species(stk)    <- "Gadus morhua"

# ---- Seasonal model ----

## Seasons = 4 creates quarterly time steps within each calendar year.
stk_seasonal <- Stock(
  Name    = "Seasonal stock",
  Ages    = Ages(MaxAge = 40, Units = "quarter"),
  Seasons = 4
)

Years(stk_seasonal, 'H')
#>  [1] 2007.000 2007.247 2007.496 2007.748 2008.000 2008.249 2008.497 2008.749
#>  [9] 2009.000 2009.247 2009.496 2009.748 2010.000 2010.247 2010.496 2010.748
#> [17] 2011.000 2011.247 2011.496 2011.748 2012.000 2012.249 2012.497 2012.749
#> [25] 2013.000 2013.247 2013.496 2013.748 2014.000 2014.247 2014.496 2014.748
#> [33] 2015.000 2015.247 2015.496 2015.748 2016.000 2016.249 2016.497 2016.749
#> [41] 2017.000 2017.247 2017.496 2017.748 2018.000 2018.247 2018.496 2018.748
#> [49] 2019.000 2019.247 2019.496 2019.748 2020.000 2020.249 2020.497 2020.749
#> [57] 2021.000 2021.247 2021.496 2021.748 2022.000 2022.247 2022.496 2022.748
#> [65] 2023.000 2023.247 2023.496 2023.748 2024.000 2024.249 2024.497 2024.749
#> [73] 2025.000 2025.247 2025.496 2025.748 2026.000 2026.247 2026.496 2026.748

# ---- Multi-stock pass-through access ----

## When Name is an OM or other S4 object with a Stock slot, Stock() is an
## accessor. For a list-valued Stock slot, pass an integer via CommonName.
## om <- OM(Stock = list(stk1, stk2))
## Stock(om)      # returns om@Stock (the list)
## Stock(om, 1)   # returns om@Stock[[1]]

# ---- Attaching to an OM ----

## om <- OM()
## Stock(om) <- stk
## Stock(om)
```
