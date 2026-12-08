# Constrain a TAC Change Between Management Cycles

Applies minimum/maximum fractional change limits to a proposed TAC
modifier, then clips the resulting TAC to an absolute range.

## Usage

``` r
ConstrainTAC(PrevTAC, Mod, DeltaDown, DeltaUp, TACRange)
```

## Arguments

- PrevTAC:

  Positive number. Previous TAC (see
  [`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md)).

- Mod:

  Positive number. Proposed modifier (e.g. `1.2` = 20% increase).

- DeltaDown, DeltaUp:

  Numeric vector, length 2 (`c(min, max)`). Minimum and maximum allowed
  fractional change, downward and upward respectively.

- TACRange:

  Numeric vector, length 2 (`c(min, max)`). Absolute bounds on the TAC.

## Value

A numeric TAC.

## See also

[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)

## Examples

``` r
# Proposed 50% increase, capped at the 20% max upward change
ConstrainTAC(PrevTAC = 100, Mod = 1.5,
             DeltaDown = c(0.01, 0.3), DeltaUp = c(0.01, 0.2),
             TACRange = c(0, 1000))
#> [1] 120

# Proposed 5% decrease, within the minimum-change band: TAC held constant
ConstrainTAC(PrevTAC = 100, Mod = 0.95,
             DeltaDown = c(0.1, 0.3), DeltaUp = c(0.1, 0.2),
             TACRange = c(0, 1000))
#> [1] 100

# Allowed change would exceed the absolute TAC range: clipped to the max
ConstrainTAC(PrevTAC = 100, Mod = 1.15,
             DeltaDown = c(0.01, 0.3), DeltaUp = c(0.01, 0.2),
             TACRange = c(0, 110))
#> [1] 110
```
