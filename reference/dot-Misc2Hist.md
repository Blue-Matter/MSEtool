# Copy a Single Slot from `OM@Misc` into a `hist` Object

If `Hist@OM@Misc[[sl]]` is non-`NULL`, validates that it has the
required named dimensions (or columns, if a `data.frame`) and copies it
into `slot(Hist, sl)` via `ArrayFill`, extended to match `nSim`. Returns
`Hist` unchanged if `Hist@OM@Misc[[sl]]` is `NULL`.

## Usage

``` r
.Misc2Hist(Hist, sl = "Biomass")
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- sl:

  Character string. Name of the slot to populate. Must be a valid slot
  of both `Hist` and a key in `Hist@OM@Misc`.

## Value

`Hist` with `slot(Hist, sl)` overwritten if a matching entry was found
in `Hist@OM@Misc`, otherwise `Hist` unchanged.

## Details

Input may be supplied as either:

- A named array with dimension names matching those of `slot(Hist, sl)`,
  plus a `Value` column.

- A `data.frame` with columns matching the required dimension names of
  `slot(Hist, sl)`, converted to an array via
  [`DF2Array()`](https://msetool.openmse.com/reference/array_df_conversion.md).
