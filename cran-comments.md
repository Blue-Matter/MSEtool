## Note to CRAN Maintainers

Major release (4.0.0). 

- Adds a new simulation engine. 
- Legacy engine and objects remain supported 
- Legacy code and objects will be deprecated and removed in future releases


Fixed issues raised by pre-check
- Fixed Rd files without \usage (plot_schedule, show-methods)
- Reduced example run times
- Overall checktime NOTE on r-devel-windows-x86_64 (12 min > 10 min): the
  longest-running examples are now wrapped in \donttest{}. Total example time
  fell from 87s to 13s locally.

## Check time

Most of the remaining check time is installation (C++ compilation) and
"checking R code for possible problems". 

The code base is currently large because this release keeps
full backward compatibility: the legacy (v3) simulation engine and objects are
retained alongside the new engine so that users and the reverse dependencies
(DLMtool, SAMtool, openMSE) continue to work. The legacy code will be removed
in future releases, which will substantially reduce the size of the code base,
the compile time and the overall check time.

## Test environments
* local - Windows, R 4.6.1
* Github actions - windows-latest (release)
* Github actions - windows-latest (devel)
* Github actions - macOS-latest (release)
* Github actions - ubuntu-latest (release)
* Github actions - ubuntu-latest (devel)
* Github actions - ubuntu-latest (oldrel-1)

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

## Reverse Dependencies
We checked the 4 reverse dependencies (DLMtool, SAMtool, openMSE, Slick) with
R CMD check against this version. No new problems were found.

openMSE will be updated to version 2.0 once this version of MSEtool is on CRAN.
