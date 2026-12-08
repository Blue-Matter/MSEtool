# Test Whether an Object is a Default-Constructed Instance

Returns `TRUE` if `object` is identical to a freshly constructed default
instance of its class — i.e. the object has not been modified since
construction. Used internally by
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md).

## Usage

``` r
isNewObject(object)
```

## Arguments

- object:

  An S4 object.

## Value

A length-1 logical. Returns `FALSE` for non-S4 objects.

## Details

' `isNewObject()` constructs a default instance of the same class as
`object` and compares the two with
[`identical()`](https://rdrr.io/r/base/identical.html). Before
comparing, the `Name` slot (if present) is set to `NULL` on `object` so
that a user- supplied name alone does not cause the object to be
considered non-default.

## See also

[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
