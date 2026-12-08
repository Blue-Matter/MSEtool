# Check and validate fleet allocation for a `hist` object

Validates the `FleetAllocation` slot in the operating model (OM) of a
`hist` object. If allocation is unspecified, falls back to `CatchFrac`
or derives allocation from the mean of the last five historical years.
Returns the updated `hist` object with a fully-specified, validated
`FleetAllocation` list.

## Usage

``` r
.CheckFleetAllocation(Hist)
```

## Arguments

- Hist:

  A `hist` object containing operating model data.

## Value

The input `hist` object with `hist@OM@FleetAllocation` populated and
validated for all complexes.

For each complex, allocation is resolved in this order:

1.  Use `OM@FleetAllocation` if specified.

2.  Fall back to `OM@CatchFrac` if it is set for every stock in the
    complex, weighting each stock's `CatchFrac` by its removals in the
    final historical year.

3.  Derive from the mean relative removals (landings + discards) of all
    stocks in the complex over the last five historical years, or the
    last five years with non-zero removals, or an equal split if there
    are none.

After resolution, each allocation matrix is validated:

- Dimensions must be `nSim` (or 1) × `nFleet`.

- All values must be finite and non-negative.

- Each row must sum to 1 (within a tolerance of
  `sqrt(.Machine$double.eps)`).
