# Import iSCAM Data into a Data Object

`ImportiSCAMData()` is not currently available. The iSCAM importer is
not yet implemented, and calling this function returns an error. Please
contact Blue Matter support (<office@bluematterscience.com>) for help
building an operating model from an iSCAM assessment.

## Usage

``` r
ImportiSCAMData(
  iSCAMdir,
  Name = "Imported by ImportiSCAMData",
  FleetName = "iSCAM Fleet",
  silent = FALSE
)
```

## Arguments

- iSCAMdir:

  Character string giving the path to a directory containing iSCAM
  output files, or a list already returned by
  [`load.iscam.files()`](https://msetool.openmse.com/reference/iSCAM.md).

- Name:

  Character; name for the `Data` object.

- FleetName:

  Character; name for the fleet.

- silent:

  Logical; suppress informational output. Default `FALSE`.

## Value

None. The function stops with an error.

## See also

[`ImportiSCAM()`](https://msetool.openmse.com/reference/ImportiSCAM.md)
