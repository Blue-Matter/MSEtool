# Depletion Constructor and Accessors

Construct a
[depletion](https://msetool.openmse.com/reference/depletion-class.md)
object defining the initial and/or final depletion assumptions for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Depletion` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. `Depletion` is optional — see *Default Behaviour*
below.

## Usage

``` r
Depletion(Initial = NULL, Final = NULL, Reference = "B0")

Initial(x)

Initial(x) <- value

Final(x)

Final(x) <- value

Depletion(x) <- value
```

## Arguments

- Initial:

  `numeric` or `NULL`. Depletion relative to `Reference` at the start of
  the historical period. Accepted formats:

  - `NULL` (default): stock is assumed unfished at the start of the
    historical period. No adjustment to recruitment deviations.

  - Scalar: same depletion for all simulations.

  - Length-2 bounds vector: depletion sampled from
    `Uniform(lower, upper)` independently for each simulation. When
    `nSim = 2`, a length-2 vector is one value per simulation.

  - Length-`nSim` vector: one value per simulation. When provided, the
    historical period starts from a fished equilibrium with biomass
    relative to `Reference` in the first time step equal to the
    specified value (see *Initial Depletion*). An object that contains
    `Depletion` objects returns them; see *Pass-Through Access*.

- Final:

  `numeric` or `NULL`. Target depletion relative to `Reference` in the
  terminal historical time step. Accepts the same formats as `Initial`.
  When populated, the `Efficiency` parameter in
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  is optimised to achieve this depletion level, overwriting any existing
  `Efficiency` values. When `NULL` (default), no optimisation occurs and
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  must be populated directly with valid values.

- Reference:

  `character(1)`. Reference biomass used to scale depletion. One of:

  - `"B0"` (default): total unfished equilibrium biomass.

  - `"SB0"`: spawning biomass at unfished equilibrium. For stocks linked
    by `SRR@SPFrom`, see *Stocks Linked by SPFrom*.

- x:

  A
  [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  object for slot accessors, or an object that contains `Depletion`
  objects for `Depletion<-` (see *Pass-Through Access*).

- value:

  For `Depletion<-`: a
  [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).
  For `Initial<-` and `Final<-`: a numeric scalar, length-2 bounds
  vector, or length-`nSim` vector.

## Value

- `Depletion()` returns a
  [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  object. If `Initial` contains `Depletion` objects, returns them (see
  *Pass-Through Access*).

- `Depletion<-` returns `x` with the `Depletion` slot replaced and the
  object re-validated.

- `Initial()` and `Final()` return the value of the corresponding slot
  from `x` (a `nSim`-length array after
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md), or
  `NULL`).

- `Initial<-` and `Final<-` return `x` with the named slot updated and
  the object re-validated.

## Details

### Default Behaviour When Omitted

`Depletion` is optional. When both `Initial` and `Final` are `NULL` (the
default), the object has no effect on model behaviour:

- The stock is assumed unfished at the start of the historical period.

- Depletion in the terminal year is determined by the interaction
  between [`Stock()`](https://msetool.openmse.com/reference/Stock.md)
  and [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)
  parameters;
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  must be populated directly in this case.

### Initial Depletion

When `Initial` is supplied, the historical period starts from the
equilibrium age structure, spatial distribution and recruitment produced
by constant fishing with the first historical year's biology,
selectivity, retention, discard mortality, and fleet and seasonal effort
pattern (`Effort x Efficiency`). If no fleet has effort in the first
year, the effort pattern of the first year with effort is used.
Equilibrium recruitment follows the stock-recruit relationship. The
fishing mortality is scaled so that biomass (`Reference = "B0"`) or
spawning biomass (`"SB0"`) in the first time step, after applying the
initial recruitment deviations, equals `Initial` times the unfished
equilibrium value in that time step. The solved multiplier on the
fishing pattern is stored in `Depletion@Misc$InitialEffortScale`. Values
must be in (0, 1\]:

    # Fixed initial depletion across all simulations
    dep <- Depletion(Initial = 0.8)

    # Stochastic initial depletion — sampled from Uniform(0.6, 0.9)
    dep <- Depletion(Initial = c(0.6, 0.9))

    # One value per simulation
    dep <- Depletion(Initial = runif(48, 0.6, 0.9))

### Final Depletion

When `Final` is supplied, the operating model optimises `Efficiency` in
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
so that depletion in the terminal historical year matches the target.
Any existing `Efficiency` values are overwritten. When `Final` is
`NULL`, `Efficiency` is used as supplied:

    # Force terminal depletion to 0.4 relative to B0
    dep <- Depletion(Final = 0.4)

    # Stochastic terminal depletion
    dep <- Depletion(Final = c(0.3, 0.5))

    # Both initial and final depletion specified
    dep <- Depletion(Initial = 0.9, Final = 0.4)

    # Relative to spawning biomass at unfished equilibrium
    dep <- Depletion(Final = 0.4, Reference = "SB0")

### Stocks Linked by SPFrom

Stocks linked by `SRR@SPFrom` (e.g., the sexes of a hermaphroditic or
two-sex population, where recruitment of one stock comes from the
spawning biomass of another) form a group, and `Final` applies to the
group:

- The target is set by `Final` and `Reference` of the source stock, the
  stock that produces the recruits. When a group has more than one
  source stock, their targets must agree.

- With `Reference = "B0"`, depletion is the total biomass of all stocks
  in the group relative to their total unfished equilibrium biomass.

- With `Reference = "SB0"`, depletion is the spawning biomass of the
  source stock(s) relative to their unfished equilibrium spawning
  biomass.

- `Final` and `Reference` of a dependent stock (one whose `SRR@SPFrom`
  names another stock) are ignored.

`Initial` applies to each stock individually, relative to the stock's
own `Reference`.

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    Initial(dep)   <- 0.8
    Final(dep)     <- 0.4

## Pass-Through Access

When `Initial` is an object that contains `Depletion` objects,
`Depletion()` returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Depletion` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Depletion` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Depletion` slot of the life-history
  information.

`Depletion(x) <- value` replaces the slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md),
[om](https://msetool.openmse.com/reference/om-class.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md),
[lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md),
or
[lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
object, or of each object in a list of them. When `x` has more than one
stock, `value` must be a list named by stock (see
[`StockNames()`](https://msetool.openmse.com/reference/Names.md)). The
slot cannot be replaced in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
because it was used to simulate the historical dynamics.

## See also

- [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  for the class definition and slot-level documentation.

- [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  for the fleet catchability object whose `Efficiency` parameter is
  optimised when `Final` is populated.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

openMSE Technical Manual: [Initial
Conditions](https://docs.openmse.com/tech-historical.html#sec-tech-historical-init),
[Depletion and Stock
Status](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-depletion)

Other depletion:
[`depletion-class`](https://msetool.openmse.com/reference/depletion-class.md)

## Examples

``` r
# Default (Depletion omitted): stock starts unfished, terminal depletion
# determined by Fleet and Catchability parameters.
dep <- Depletion()

# Fixed initial depletion — same value for every simulation
dep <- Depletion(Initial = 0.8)

# Stochastic initial depletion — sampled from Uniform(0.6, 0.9) per simulation
dep <- Depletion(Initial = c(0.6, 0.9))

# Force terminal-year depletion to 0.4 relative to B0.
# Catchability Efficiency is optimised to achieve this.
dep <- Depletion(Final = 0.4)

# Both initial and final, relative to spawning biomass at unfished
# equilibrium (SB0) instead of the default total biomass (B0)
dep <- Depletion(Initial = 0.9, Final = 0.4, Reference = "SB0")

# Slot accessors
Initial(dep)                 # 0.9
#> [1] 0.9
Initial(dep) <- c(0.7, 0.9)   # now stochastic
Final(dep)   <- 0.3

# Attaching to a Stock (pass-through access)
stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 20))
Depletion(stk) <- dep
Initial(Depletion(stk))
#> [1] 0.7 0.9

# After Populate(), Initial and Final become nSim-length arrays
pop_dep <- Populate(dep, nSim = 48)
Initial(pop_dep)
#> Sim
#>         1         2         3         4         5         6         7         8 
#> 0.7217762 0.8394774 0.7477979 0.8008597 0.7153944 0.8145436 0.7186627 0.7844722 
#>         9        10        11        12        13        14        15        16 
#> 0.7486976 0.8029837 0.8384207 0.8229286 0.7474634 0.7308145 0.8371825 0.8881521 
#>        17        18        19        20        21        22        23        24 
#> 0.8544013 0.7224900 0.8845340 0.8164187 0.7797237 0.7651934 0.7268963 0.8214609 
#>        25        26        27        28        29        30        31        32 
#> 0.8927386 0.8503906 0.8799415 0.7470923 0.7631401 0.8556298 0.8189673 0.8465350 
#>        33        34        35        36        37        38        39        40 
#> 0.7067933 0.8683643 0.8678705 0.8354105 0.7610756 0.8793022 0.7193104 0.8694882 
#>        41        42        43        44        45        46        47        48 
#> 0.8954243 0.7282537 0.8292622 0.7204377 0.8191394 0.8484236 0.7359722 0.7487863 
```
