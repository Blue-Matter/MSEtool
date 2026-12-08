# Check if a Slot is NULL Across All Advice Objects

Checks whether a specified slot is `NULL` for all advice objects across
all simulations and stocks in an advice list. Typically used to
determine whether management advice (e.g. closures, catch limits) has
been set.

## Usage

``` r
.AllAdviceNull(AdviceSimList, slot_name = "Closure")
```

## Arguments

- AdviceSimList:

  A nested list of advice objects with structure `[[sim]][[stock]]`,
  where each element is an S4 object with the slot specified by
  `slot_name`.

- slot_name:

  Character; name of the slot to check. Default is `"Closure"`.

## Value

Logical; `TRUE` if the specified slot is `NULL` for all sim-stock
combinations, `FALSE` if any are non-`NULL`.
