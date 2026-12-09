# Add a Fleet to an Operating Model

Adds a new fleet to an
[om](https://msetool.openmse.com/reference/om-class.md) object,
appending a
[fleet](https://msetool.openmse.com/reference/fleet-class.md), an
[obs](https://msetool.openmse.com/reference/obs-class.md), and an
[imp](https://msetool.openmse.com/reference/imp-class.md) object for
every stock in the OM.

## Usage

``` r
AddFleet(OM, FleetName, Fleet = NULL, Obs = NULL, Imp = NULL)
```

## Arguments

- OM:

  An object of class `om`.

- FleetName:

  A length-1 character string giving the name of the new fleet. Must not
  already exist in `OM`.

- Fleet:

  Optional. An object of class `fleet`. If `NULL` (default), an empty
  `fleet` object is created with `Name = FleetName`.

- Obs:

  Optional. An [obs](https://msetool.openmse.com/reference/obs-class.md)
  object. If `NULL` (default), an empty `obs` object is created with
  `Name = FleetName`.

- Imp:

  Optional. An [imp](https://msetool.openmse.com/reference/imp-class.md)
  object. If `NULL` (default), an empty `imp` object is created with
  `Name = FleetName`

## Value

The `om` object with the new fleet appended to `OM@Fleet`, `OM@Obs`, and
`OM@Imp` for every stock, and an `NA` column for the new fleet in the
`Effort`, `Landings`, and `Discards` series of `OM@Data`.

## Examples

``` r
# \donttest{
OM <- SingleStockOM
FleetNames(OM)
#> [1] "AsympExFleet"
OM2 <- AddFleet(OM, 'DummyFleet')
FleetNames(OM2)
#> [1] "AsympExFleet" "DummyFleet"  
# }
```
