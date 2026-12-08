# Copy Slots Between S4 Objects

Internal utility to copy specified slots from one S4 object to another.
The input and output objects must share the named slots.

## Usage

``` r
.CopySlots(S4in, S4out, slots, ignore = "Misc", reduce = FALSE, ...)
```

## Arguments

- S4in:

  An S4 object providing source slot values.

- S4out:

  An S4 object receiving copied slot values.

- slots:

  A character vector of slot names to copy.

- ignore:

  slots to ignore

- reduce:

  logical. Use
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)?

- ...:

  Additional arguments passed to `ReduceDims`

## Value

The modified `S4out` object.
