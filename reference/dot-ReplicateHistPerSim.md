# Fill in a shared single-replicate historical series for every requested sim

Some conditioned scenarios (e.g. a single stock assessment) leave the
historical portion of a series populated for only one simulation, even
when `nsim(object) > 1` (real-data years are often de-duplicated to a
single stored replicate). When displaying a sample of individual sims,
any requested sim missing its own historical rows borrows another sim's
(values are identical/shared anyway) so every displayed sim gets an
unbroken historical-to-projection line rather than a historical gap.

## Usage

``` r
.ReplicateHistPerSim(df, simIDs)
```
