# `referencedata` Class

Stores biological and management reference points by extending
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md).
Used in the `Reference` slot of a
[data](https://msetool.openmse.com/reference/data-class.md) object.

## Usage

``` r
ReferenceData()
```

## Value

`ReferenceData()` returns a `referencedata` object.

## Details

This class inherits all slots from
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
(e.g., `FMSY`, `BMSY`, `MSYLandings`) and appends a `Misc` slot for any
additional reference point data not covered by the parent class.

## Slots

- `Misc`:

  A named list for any additional reference point metadata not covered
  by the inherited
  [refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  slots.

  `ReferenceData()` creates a new `referencedata` object.

## See also

[data](https://msetool.openmse.com/reference/data-class.md),
[`Data()`](https://msetool.openmse.com/reference/Data.md),
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)

openMSE Technical Manual: [The Operating Model:
Data](https://docs.openmse.com/overview-objects.html#sec-primaryobjects-data)
