# Update an S4 Object and Its Slots

Recursively updates an openMSE S4 object to ensure all slots are valid,
and optionally replaces specified slots with new values. `UpdateSlots()`
is called first to reset any inaccessible or corrupted slots to their
class defaults, recursing into nested S4 objects. Named arguments in
`...` are then used to replace slots by name.

## Usage

``` r
UpdateObject(object, ...)

UpdateSlots(object)
```

## Arguments

- object:

  An S4 object.

- ...:

  Named objects used to replace existing slots. Names must match slot
  names in `object`. Unrecognised names emit a warning and are ignored.

## Value

The updated S4 object with all slots valid and any supplied replacements
applied.

## Examples

``` r
om <- UpdateObject(SingleStockOM, Fleet = Fleet(TwoFleetOM))
```
