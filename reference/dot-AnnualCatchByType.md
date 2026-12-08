# Annual Catch Summed Over Fleets

Annual Catch Summed Over Fleets

## Usage

``` r
.AnnualCatchByType(Data, TACType)
```

## Arguments

- Data:

  An annual [data](https://msetool.openmse.com/reference/data-class.md)
  object (see
  [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)).

- TACType:

  `'Removals'` (landings plus discards) or `'Landings'`.

## Value

Numeric vector, one value per `Data@Years`.
