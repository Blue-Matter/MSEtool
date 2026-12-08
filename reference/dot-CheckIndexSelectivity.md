# Validate an index selectivity specification against the stocks of a complex

Validate an index selectivity specification against the stocks of a
complex

## Usage

``` r
.CheckIndexSelectivity(spec, OM, stocks, Index)
```

## Arguments

- spec:

  An index `Selectivity` specification (see
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)).

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- stocks:

  Integer stock indices of the complex.

- Index:

  Index name, for error messages.

## Value

`spec`, invisibly.
