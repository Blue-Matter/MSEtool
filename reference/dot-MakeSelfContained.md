# Make an MP Self-Contained by Capturing its Dependencies

Creates a new function environment for `MP`, parented to the MSEtool
namespace so that all MSEtool package functions are findable via normal
lexical scoping without being copied. Every free name of `MP` that
resolves to a user object (see
[`.ResolveUserObject()`](https://msetool.openmse.com/reference/dot-ResolveUserObject.md)),
including variables the MP modifies by replacement (`x$y <- value`, see
`.ReplacementTargets()`) - helper functions, global variables, variables
captured by a closure, and functions from non-default attached
packages - is copied into that environment. Copied user-defined helper
functions are scanned in turn from their original environment and then
re-homed into the same environment, so helpers calling other helpers
resolve. Names referenced only as strings (e.g. `do.call("f", ...)`) are
not detected.

## Usage

``` r
.MakeSelfContained(MP, MaxSize = 10 * 1024^2)
```

## Arguments

- MP:

  A function of class `"mp"`.

- MaxSize:

  Numeric. Total size (bytes) of copied non-function objects above which
  a warning is issued.

## Value

`MP` with its environment replaced by a self-contained environment
parented to the MSEtool namespace.

## Details

This ensures that an MP carries all of its dependencies when passed to a
parallel worker or saved to disk, without bundling the entire MSEtool
namespace.
