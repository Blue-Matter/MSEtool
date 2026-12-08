# Resolve the `Hist` Slots Passed to an MP via `Data@Misc$DataOM`

Combines `OM@Control$DataOM` with the MP's `DataOM` attribute. A per-MP
entry in `OM@Control$DataOM` (named by `MPName`) is used on its own;
otherwise the OM-wide default is unioned with the MP attribute. With
`MPName = NULL`, only the OM-wide default is returned. See
[OMControl](https://msetool.openmse.com/reference/OMControl.md).

## Usage

``` r
.ResolveDataOM(OMControlDataOM, MPName = NULL, MPfunction = NULL)
```

## Arguments

- OMControlDataOM:

  Value of `OM@Control$DataOM`.

- MPName:

  Character MP name, or `NULL`.

- MPfunction:

  MP function, or `NULL`.

## Value

`NULL` (nothing), `TRUE` (all slots), or a character vector of `hist`
slot names.
