# Copy Pre-Populated Slots from `OM@Misc` into a `hist` Object

Attempts to copy each recognised time-series slot from `Hist@OM@Misc`
into the corresponding slot of `Hist`. Slots not present in
`Hist@OM@Misc` are left unchanged. Returns `Hist` unchanged if
`Hist@OM@Misc` is empty.

## Usage

``` r
.FillFromMisc(Hist)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object
  with a populated `OM` slot.

## Value

`Hist` with any recognised slots overwritten by values found in
`Hist@OM@Misc`.

## Details

This allows users to pre-populate specific historical time-series arrays
(e.g. `Biomass`, `Landings`) via `OM@Misc` before running a simulation,
overriding the values that would otherwise be computed. Pre-populated
values are not overwritten by the model.
