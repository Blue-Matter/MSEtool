# Aggregate stock-level index arrays to a nominal index

Aggregate stock-level index arrays to a nominal index

## Usage

``` r
.AggregateNomIndex(SimulatedIndexList, Areas, sim = NULL)
```

## Arguments

- SimulatedIndexList:

  List of arrays (one per stock).

- Areas:

  Integer area indices to retain.

- sim:

  Optional simulation index (`NULL` returns an `nSim x nYear` matrix).

## Value

Numeric matrix (`sim = NULL`) or numeric vector (`sim` set).
