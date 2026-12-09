# Spatial Constructor and Accessors

Construct a
[spatial](https://msetool.openmse.com/reference/spatial-class.md) object
defining the spatial structure and movement dynamics for a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `Spatial` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. `Spatial` is optional — leave it empty for non-spatial
(single-area) models.

## Usage

``` r
Spatial(
  UnfishedDist = NULL,
  ProbStaying = NULL,
  RelativeSize = NULL,
  Movement = NULL,
  FracOther = NULL,
  Arrangement = NULL,
  CVDist = 0.1,
  CVStay = 1,
  Misc = list()
)

UnfishedDist(x)

UnfishedDist(x) <- value

ProbStaying(x)

ProbStaying(x) <- value

RelativeSize(x)

RelativeSize(x) <- value

Movement(x)

Movement(x) <- value

FracOther(x)

FracOther(x) <- value

Arrangement(x)

Arrangement(x) <- value

CVDist(x)

CVDist(x) <- value

CVStay(x)

CVStay(x) <- value

Spatial(x) <- value
```

## Arguments

- UnfishedDist:

  `numeric`, `array`, or `NULL`. Relative unfished biomass distribution
  across areas. For two-area models, a single value giving the fraction
  in Area 1 (Area 2 is derived as `1 - UnfishedDist`). For multi-area
  models, must sum to 1 across areas. Accepted formats:

  - Scalar: constant across all simulations, ages, and years.

  - Length-2 bounds vector: sampled from `Uniform(lower, upper)` once
    per simulation (two-area models only).

  - Named array `Sim × Area × Age` or `Sim × Area × Age × Year`: full
    age- and time-varying specification. An object that contains
    `Spatial` objects returns them; see *Pass-Through Access*. Default
    `NULL`.

- ProbStaying:

  `numeric` or `array`. Probability of remaining in an area between time
  steps. For two-area models, specifies Area 1 only; the Area 2 value is
  solved internally. Accepts the same formats as `UnfishedDist`. Default
  `NULL`.

- RelativeSize:

  `numeric`, `array`, `character(1)`, or `NULL`. Relative size of each
  area. For fleets with `Effort@Mode = "Density"`, fishing mortality in
  an area is proportional to effort per unit area, so a fleet that
  spreads its effort in proportion to `RelativeSize` fishes every area
  at the same rate; it is also used to convert biomass to density when
  allocating effort (see
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md)). For
  two-area models, a single value gives the fraction of Area 1 (Area 2 =
  `1 - RelativeSize`). For multi-area models, a vector of length `nArea`
  summing to 1, or a `Sim × Area` array. The special value
  `"EqualDensity"` sets `RelativeSize` equal to the mean `UnfishedDist`
  across ages and years, producing constant density across areas
  regardless of their relative size. When `NULL` (default), all areas
  are assumed equal in size.

- Movement:

  `array` or `NULL`. Movement probability matrix with dimensions
  `Sim × FromArea × ToArea`, optionally extended to
  `Sim × FromArea × ToArea × Age × Year`. Row `[i, ]` gives the
  probabilities of moving from area `i` to each area; rows must sum
  to 1. When supplied, `Movement` takes precedence and
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  updates everything that can be derived from it, replacing any existing
  values: `UnfishedDist` is set to the equilibrium distribution under
  `Movement` (see
  [`CalcUnfishedDist()`](https://msetool.openmse.com/reference/CalcUnfishedDist.md))
  and `ProbStaying` to the diagonal of `Movement`. The only supplied
  value still used is an `UnfishedDist` with the same number of areas,
  which sets the age-0 distribution when `Movement` varies by age.
  `FracOther`, `CVDist`, and `CVStay` are not used. When `NULL`
  (default), the movement matrix is fitted during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) from
  `UnfishedDist`, `ProbStaying`, and `FracOther`.

- FracOther:

  `array` or `NULL`. Required for models with more than two areas. Array
  with dimensions `Sim × Area × Area`, optionally extended to include
  `Age` and `Year` dimensions. Diagonal elements must be `NA` (staying
  probabilities are taken from `ProbStaying`). Off-diagonal element
  `[i, j]` gives the relative probability of moving from area `i` to
  area `j`; values need not sum to 1 as they are normalised internally.
  Default `NULL`.

- Arrangement:

  `array` or `NULL`. Not used. Default `NULL`.

- CVDist:

  `numeric(1)`. Standard deviation of the log-scale penalty on the
  difference between the optimised asymptotic distribution and the
  target `UnfishedDist` during multi-area movement optimisation. Larger
  values allow the fitted movement matrix to deviate further from the
  target distribution. Has no effect for two-area models. Default `0.1`.

- CVStay:

  `numeric(1)`. Standard deviation of the logit-scale penalty on the
  difference between the optimised diagonal (staying probability) and
  the target `ProbStaying` during multi-area movement optimisation.
  Larger values allow more deviation from the target staying
  probability. Has no effect for two-area models. Default `1`.

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object for slot accessors, or an object that contains `Spatial`
  objects for `Spatial<-` (see *Pass-Through Access*).

- value:

  For `Spatial<-`: a
  [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object, or a list of them named by stock (see *Pass-Through Access*).
  For slot replacement functions: the replacement value for the
  corresponding slot.

## Value

- `Spatial()` returns a
  [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object. If `UnfishedDist` contains `Spatial` objects, returns them
  (see *Pass-Through Access*).

- `Spatial<-` returns `x` with the `Spatial` slot replaced and the
  object re-validated.

- `UnfishedDist()`, `ProbStaying()`, `RelativeSize()`, `Movement()`,
  `FracOther()`, `Arrangement()`, `CVDist()`, `CVStay()` return the
  value of the corresponding slot from `x`.

- All replacement variants return `x` with the named slot updated and
  the object re-validated.

## Details

### Default Behaviour for Non-Spatial Models

`Spatial` is optional. When the `Spatial` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) is empty,
[`Populate()`](https://msetool.openmse.com/reference/Populate.md)
creates a default single-area structure automatically — no `Spatial`
object needs to be specified for non-spatial models.

### Two-Area Models

Specify `UnfishedDist` as the unfished fraction in Area 1 and
`ProbStaying` as the probability of remaining in Area 1.
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) solves
for the Area 2 movement probabilities numerically so that the asymptotic
distribution matches `UnfishedDist` and the Area 1 staying probability
matches `ProbStaying`:

    # Fixed parameters across all simulations
    sp <- Spatial(UnfishedDist = 0.3,   # 30% of unfished biomass in Area 1
                  ProbStaying  = 0.6,   # 60% probability of staying in Area 1
                  RelativeSize = 0.4)   # Area 1 is 40% of total area

    # Stochastic across simulations
    sp <- Spatial(UnfishedDist = c(0.2, 0.4),
                  ProbStaying  = c(0.5, 0.8),
                  RelativeSize = c(0.3, 0.5))

### Age-Varying Movement (Two-Area)

Supply `UnfishedDist` as a named `Sim × Area × Age` array. Age-specific
movement is fitted independently for each age class:

    nSim <- 1
    ages <- Ages(MaxAge = 5)
    nage <- nAge(ages)

    # Fish progressively move to Area 2 with age
    frac2 <- seq(0.1, 0.9, length.out = nage)
    ud <- array(
      c(1 - frac2, frac2),
      dim      = c(nSim, 2, nage),
      dimnames = list(Sim = 1, Area = 1:2, Age = ages@Classes)
    )
    sp <- Spatial(UnfishedDist = ud, ProbStaying = 0.95)

### Multi-Area Models (Three or More Areas)

`UnfishedDist` must be a `Sim × Area` (or higher-dimensional) array
summing to 1 across areas. `FracOther` is required and specifies the
relative probability of movement between each pair of areas. `CVDist`
and `CVStay` control the penalty weights in the movement optimisation:

    nArea <- 3

    ud <- matrix(c(0.5, 0.2, 0.3), nrow = 1, ncol = nArea)

    # Off-diagonal [i, j] = relative probability of moving from i to j
    # Diagonal must be NA (staying probability comes from ProbStaying)
    fo <- array(NA, dim = c(1, nArea, nArea))
    fo[1, 1, ] <- c(NA, 1,   0.1)
    fo[1, 2, ] <- c(1,  NA,  1  )
    fo[1, 3, ] <- c(0.1, 1,  NA )

    sp <- Spatial(UnfishedDist = ud,
                  ProbStaying  = c(0.9, 0.2, 0.9),
                  FracOther    = fo,
                  RelativeSize = c(0.1, 0.4, 0.5))

### Supplying a Movement Matrix Directly

When `Movement` is supplied, the asymptotic unfished distribution is
derived from it and assigned to `UnfishedDist`, overwriting any existing
values. The matrix must have dimensions `Sim × FromArea × ToArea`, with
rows summing to 1:

    mov <- array(
      c(0.7, 0.3,
        0.2, 0.8),
      dim      = c(1, 2, 2),
      dimnames = list(Sim = 1, FromArea = 1:2, ToArea = 1:2)
    )
    sp <- Spatial(Movement = mov)

### Equal Density Across Areas

Setting `RelativeSize = "EqualDensity"` assigns `RelativeSize` equal to
the mean `UnfishedDist` across ages and years, so that biomass density
is constant across areas regardless of their relative size. Useful when
areas are defined by biomass share rather than physical extent:

    sp <- Spatial(UnfishedDist = 0.3,
                  ProbStaying  = 0.7,
                  RelativeSize = "EqualDensity")

### Slot Accessors

Individual slots can be read or replaced using generic functions
matching their names. All replacement functions re-validate the object:

    UnfishedDist(sp)  <- 0.4
    ProbStaying(sp)   <- 0.7
    RelativeSize(sp)  <- 0.5
    Movement(sp)      <- my_mov
    FracOther(sp)     <- my_fo
    CVDist(sp)        <- 0.05
    CVStay(sp)        <- 0.5

## Pass-Through Access

When `UnfishedDist` is an object that contains `Spatial` objects,
`Spatial()` returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `Spatial` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `Spatial` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `Spatial` slot of the life-history
  information.

`Spatial(x) <- value` replaces the slot of a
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

- [spatial](https://msetool.openmse.com/reference/spatial-class.md) for
  the class definition and slot-level documentation.

- [`FitMovement()`](https://msetool.openmse.com/reference/FitMovement.md)
  for fitting movement matrix.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

openMSE Technical Manual: [Spatial
Structure](https://docs.openmse.com/concept-spatial.html), [Movement
Matrix
Derivation](https://docs.openmse.com/tech-historical.html#sec-tech-movement-derivation)

Other spatial:
[`spatial-class`](https://msetool.openmse.com/reference/spatial-class.md)

## Examples

``` r
# ---- Default behaviour (non-spatial models) ----

## For single-area models, leave Spatial empty.
## Populate() creates a default single-area structure automatically.
stk <- Stock(Name = "Example stock", Ages = Ages(MaxAge = 5))
Spatial(stk)   # empty spatial-class object
#> 
#> ── A  `?MSEtool::spatial-class()` Object ──
#> 
#> `UnfishedDist`: not specified
#> `ProbStaying`: not specified
#> `RelativeSize`: not specified
#> `Movement`: not specified
#> `FracOther`: not specified
#> `Arrangement`: not specified
#> `CVDist`: 0.1
#> `CVStay`: 1

# ---- Two-area model — fixed parameters ----

## UnfishedDist: fraction of unfished biomass in Area 1
## ProbStaying:  probability of remaining in Area 1
## RelativeSize: fraction of total area that is Area 1
## Area 2 values are derived automatically.
sp <- Spatial(UnfishedDist = 0.3,
              ProbStaying  = 0.6,
              RelativeSize = 0.4)
sp <- Populate(sp, Ages = Ages(MaxAge = 5), nSim = 1)
UnfishedDist(sp)   # asymptotic distribution: Sim x Area x Age x Year
#> , , Age = 0, Year = 1950
#> 
#>    Area
#> Sim         1         2
#>   1 0.2999999 0.7000001
#> 
Movement(sp)       # fitted movement matrix: Sim x FromArea x ToArea x Age x Year
#> , , ToArea = 1, Age = 0, Year = 1950
#> 
#>    FromArea
#> Sim         1         2
#>   1 0.5999998 0.1714286
#> 
#> , , ToArea = 2, Age = 0, Year = 1950
#> 
#>    FromArea
#> Sim         1         2
#>   1 0.4000002 0.8285714
#> 

# ---- Two-area model — stochastic across simulations ----

## Length-2 vectors are sampled from Uniform(lower, upper) once per simulation.
sp_stoch <- Spatial(UnfishedDist = c(0.2, 0.4),
                    ProbStaying  = c(0.5, 0.8),
                    RelativeSize = c(0.3, 0.5))
sp_stoch <- Populate(sp_stoch, Ages = Ages(MaxAge = 5), nSim = 48)
UnfishedDist(sp_stoch)   # nSim x 2 x Age x Year
#> , , Age = 0, Year = 1950
#> 
#>     Area
#> Sim          1         2
#>   1  0.2217762 0.7782238
#>   2  0.3394747 0.6605253
#>   3  0.2477981 0.7522019
#>   4  0.3008597 0.6991403
#>   5  0.2153944 0.7846056
#>   6  0.3145395 0.6854605
#>   7  0.2186627 0.7813373
#>   8  0.2844722 0.7155278
#>   9  0.2486976 0.7513024
#>   10 0.3029836 0.6970164
#>   11 0.3384208 0.6615792
#>   12 0.3229277 0.6770723
#>   13 0.2474634 0.7525366
#>   14 0.2308145 0.7691855
#>   15 0.3371825 0.6628175
#>   16 0.3881522 0.6118478
#>   17 0.3544012 0.6455988
#>   18 0.2224900 0.7775100
#>   19 0.3845340 0.6154660
#>   20 0.3164188 0.6835812
#>   21 0.2797237 0.7202763
#>   22 0.2651934 0.7348066
#>   23 0.2268964 0.7731036
#>   24 0.3214615 0.6785385
#>   25 0.3927387 0.6072613
#>   26 0.3503907 0.6496093
#>   27 0.3799417 0.6200583
#>   28 0.2470924 0.7529076
#>   29 0.2631402 0.7368598
#>   30 0.3556299 0.6443701
#>   31 0.3189677 0.6810323
#>   32 0.3465350 0.6534650
#>   33 0.2067933 0.7932067
#>   34 0.3683642 0.6316358
#>   35 0.3678705 0.6321295
#>   36 0.3354106 0.6645894
#>   37 0.2610756 0.7389244
#>   38 0.3793015 0.6206985
#>   39 0.2193104 0.7806896
#>   40 0.3694882 0.6305118
#>   41 0.3954243 0.6045757
#>   42 0.2282537 0.7717463
#>   43 0.3292622 0.6707378
#>   44 0.2204377 0.7795623
#>   45 0.3191395 0.6808605
#>   46 0.3484237 0.6515763
#>   47 0.2359723 0.7640277
#>   48 0.2487863 0.7512137
#> 

# ---- Three-area model — fixed parameters ----

## FracOther is required for 3+ areas.
## Diagonal elements must be NA; off-diagonal [i,j] is the relative
## probability of moving from area i to area j (normalised internally).
nArea <- 3
ud <- matrix(c(0.5, 0.2, 0.3), nrow = 1, ncol = nArea)

fo <- array(NA, dim = c(1, nArea, nArea))
fo[1, 1, ] <- c(NA,  1,   0.1)   # from Area 1: 10x more likely to go to Area 2 than 3
fo[1, 2, ] <- c(1,   NA,  1  )   # from Area 2: equal probability to Area 1 and 3
fo[1, 3, ] <- c(0.1, 1,   NA )   # from Area 3: 10x more likely to go to Area 2 than 1

sp3 <- Spatial(UnfishedDist = ud,
               ProbStaying  = c(0.9, 0.2, 0.9),
               FracOther    = fo,
               RelativeSize = c(0.1, 0.4, 0.5))
sp3 <- Populate(sp3, Ages = Ages(MaxAge = 5), nSim = 1)
UnfishedDist(sp3)[1, , , 1]
#>         1         2         3 
#> 0.5006096 0.1958779 0.3035125 
Movement(sp3)[1, , , 1, 1]
#>         ToArea
#> FromArea          1         2          3
#>        1 0.85238025 0.1341998 0.01341998
#>        2 0.34297747 0.3140451 0.34297747
#>        3 0.02213474 0.2213474 0.75651785

# ---- Age-varying movement (3-area) ----

## Supply a named Sim x Area x Age array for UnfishedDist; movement is
## fitted independently for each age class.
nage <- nAge(Ages(MaxAge = 5))
ud3 <- array(NA, dim = c(1, nArea, nage))
ud3[, , 1] <- c(0.95, 0.045, 0.005)
ud3[, , 2] <- c(0.75, 0.20,  0.05 )
ud3[, , 3] <- c(0.50, 0.40,  0.10 )
ud3[, , 4] <- c(0.30, 0.50,  0.20 )
ud3[, , 5] <- c(0.10, 0.50,  0.40 )
ud3[, , 6] <- c(0.01, 0.20,  0.79 )

sp3_age <- Spatial(UnfishedDist = ud3, ProbStaying = 0.05, FracOther = fo)
sp3_age <- Populate(sp3_age, Ages = Ages(MaxAge = 5), nSim = 1)
#> ! `RelativeSize` is not specified. Assuming all areas are equal size

## Asymptotic distribution and movement at youngest and oldest age class
UnfishedDist(sp3_age)[1, , , 1]
#>     Age
#> Area     0          1         2         3         4          5
#>    1 0.950 0.73182477 0.4849888 0.2811791 0.1265953 0.01140152
#>    2 0.045 0.22438391 0.3937527 0.4986528 0.5568034 0.19266094
#>    3 0.005 0.04379132 0.1212586 0.2201681 0.3166013 0.79593754
Movement(sp3_age)[1, , , 1,    1]   # youngest
#>         ToArea
#> FromArea          1           2            3
#>        1 0.99417792 0.005292802 0.0005292802
#>        2 0.11767063 0.764658748 0.1176706258
#>        3 0.08793542 0.879354222 0.0327103560
Movement(sp3_age)[1, , , nage, 1]   # oldest
#>         ToArea
#> FromArea           1          2          3
#>        1 0.033095480 0.87900411 0.08790041
#>        2 0.052018755 0.89596249 0.05201875
#>        3 0.001259142 0.01259142 0.98614944

# ---- Supplying a movement matrix directly ----

## When Movement is supplied, UnfishedDist is derived from it.
## Each row (FromArea) must sum to 1 across ToAreas.
mov <- array(NA, dim = c(1, 2, 2),
             dimnames = list(Sim = 1, FromArea = 1:2, ToArea = 1:2))
mov[1, 1, ] <- c(0.7, 0.3)   # from Area 1: 70% stay, 30% move to Area 2
mov[1, 2, ] <- c(0.2, 0.8)   # from Area 2: 20% move to Area 1, 80% stay
sp_mov <- Spatial(Movement = mov)
sp_mov <- Populate(sp_mov, Ages = Ages(MaxAge = 5), nSim = 1)
#> ! `RelativeSize` is not specified. Assuming all areas are equal size
UnfishedDist(sp_mov)   # derived from supplied Movement matrix
#> , , Age = 0, Year = 1950
#> 
#>    Area
#> Sim   1   2
#>   1 0.4 0.6
#> 

# ---- Equal density across areas ----

## RelativeSize = "EqualDensity" sets RelativeSize equal to mean
## UnfishedDist, producing constant density across areas.
sp_ed <- Spatial(UnfishedDist = 0.3,
                 ProbStaying  = 0.7,
                 RelativeSize = "EqualDensity")
sp_ed <- Populate(sp_ed, Ages = Ages(MaxAge = 5), nSim = 1)
RelativeSize(sp_ed)   # equals mean UnfishedDist
#>    Area
#> Sim         1         2
#>   1 0.2999977 0.7000023

# ---- Slot accessors ----

## Read slots
CVDist(sp)
#> [1] 0.1
CVStay(sp)
#> [1] 1

## Replace slots
UnfishedDist(sp) <- 0.4
ProbStaying(sp)  <- 0.7
CVDist(sp)       <- 0.05

# ---- Attaching to a Stock ----

Spatial(stk) <- Spatial(UnfishedDist = 0.3,
                        ProbStaying  = 0.6,
                        RelativeSize = 0.4)
Spatial(stk)
#> 
#> ── A  `?MSEtool::spatial-class()` Object ──
#> 
#> `UnfishedDist`: 0.3
#> `ProbStaying`: 0.6
#> `RelativeSize`: 0.4
#> `Movement`: not specified
#> `FracOther`: not specified
#> `Arrangement`: not specified
#> `CVDist`: 0.1
#> `CVStay`: 1
```
