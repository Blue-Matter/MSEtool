## Note to CRAN Maintainers

Patch release following 4.0.0. It fixes bugs in the new simulation engine and
the assessment importers, and adds a small number of functions and example data
objects.

Fixed issues from the CRAN checks of 4.0.0
- NOTE on r-devel-linux-x86_64-fedora-clang and r-devel-linux-x86_64-fedora-gcc
  ("Please ensure forceSymbols = TRUE"): the package now calls
  `R_forceSymbols(dll, TRUE)` when it is loaded.
- Updated two URLs that had moved.

## Test environments

* local - Windows 11, R 4.6.1
* Github actions - windows-latest (release)
* Github actions - macOS-latest (release)
* Github actions - ubuntu-latest (release)
* Github actions - ubuntu-latest (devel)
* Github actions - ubuntu-latest (oldrel-1)
* win-builder (devel)

## R CMD check results

0 ERRORs | 0 WARNINGs | 1 NOTE

```
Suggests or Enhances not in mainstream repositories:
  spict
Availability using Additional_repositories specification:
  spict   yes   https://flr.r-universe.dev
  ?         ?   https://r4ss.r-universe.dev
```

* `spict` is not on CRAN. It is in Suggests, is available from
  https://flr.r-universe.dev (listed in Additional_repositories), and is only
  used conditionally: the optional SPiCT model checks for the package and stops
  with installation instructions if it is not installed.
* `r4ss` is on CRAN, but the package requires `r4ss (>= 1.52.1)` and CRAN
  currently has 1.44.1. The newer version is available from
  https://r4ss.r-universe.dev, which is why that repository is listed in
  Additional_repositories. `r4ss` is in Suggests and is only used conditionally
  by the Stock Synthesis importers.

## Check time

Most of the check time is installation (C++ compilation) and "checking R code
for possible problems". The code base is large because the legacy (v3)
simulation engine and objects are retained alongside the new engine. The legacy
code will be removed in future releases.

## Reverse Dependencies

We checked the 4 reverse dependencies (DLMtool, SAMtool, openMSE,
Slick) with R CMD check against this version. No problems were found.
