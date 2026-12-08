# Check That All MPs are of Class `"mp"`, `"mmp"`, `"MP"`, or `"MMP"`

Aborts with an informative error listing all invalid MPs if any is not
one of the native (`"mp"`/`"mmp"`) or legacy DLMtool/SAMtool
(`"MP"`/`"MMP"`) management-procedure classes. Legacy `"MP"` functions
are wrapped for the new pipeline by
[`.WrapLegacyMP()`](https://msetool.openmse.com/reference/dot-WrapLegacyMP.md)
inside
[`.AddMPFunctions()`](https://msetool.openmse.com/reference/dot-AddMPFunctions.md).

## Usage

``` r
.CheckMPClass(MPs)
```

## Arguments

- MPs:

  Named list of MP functions, or a character vector of MP function
  names.

## Value

`NULL` invisibly if all MPs are valid. Otherwise throws an error.
