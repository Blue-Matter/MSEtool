# Summarise S4 Object Memory Usage by Slot

Recursively inspects all slots of an S4 object, including nested S4
objects and lists containing S4 objects, and reports their memory
footprint. Useful for identifying which slots dominate memory usage in
complex S4 objects.

## Usage

``` r
S4SlotSizes(obj, n = 5, verbose = TRUE)
```

## Arguments

- obj:

  An S4 object.

- n:

  Integer. Number of largest slots to display in the printed summary.
  Default is `5`.

- verbose:

  Logical. If `TRUE` (default), prints a summary table of the top `n`
  slots. If `FALSE`, returns the full results silently.

## Value

A `data.frame` with columns:

- `path`: Full slot path using `@` notation for S4 slots and
  `[["name"]]` or `[[i]]` notation for list elements.

- `mb`: Size of the slot or element in megabytes.

Returned invisibly, sorted descending by size.

## Details

Slot paths reflect the access pattern needed to reach each element. For
example, a nested S4 slot would appear as `obj@SlotA@SlotB`, and a named
list element inside a slot as `obj@SlotA[["item"]]`.

Note that sizes are **not additive** — parent slots include the memory
of their children, so a slot containing a large nested S4 object will
itself appear large.

## Examples

``` r
# \donttest{
# Inspect the top 10 slots of a hist object
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [717ms]
#> ✔ Initialized hist object [555ms]
#> ✔ Calculated equilibrium unfished conditions [498ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [61ms]
#> ✔ Calculated MSY reference points [141ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [524ms]
#> ✔ Generated historical data [44ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
S4SlotSizes(Hist, n = 10)
#> 
#> Object size: 1.014 MB
#> Top 10 slots by size:
#> 
#> Slot                                                          Size (MB)
#> ------------------------------------------------------------------------ 
#> OM                                                              0.592 MB
#> OM@Stock                                                        0.295 MB
#> OM@Stock[["Example Albacore Stock"]]                            0.294 MB
#> OM@Fleet                                                        0.192 MB
#> OM@Fleet[["Example Albacore Stock"]]                            0.191 MB
#> OM@Fleet[["Example Albacore Stock"]][["AsympExFleet"]]          0.191 MB
#> Data                                                            0.155 MB
#> Data[["1"]]                                                     0.077 MB
#> Data[["2"]]                                                     0.077 MB
#> Data[["1"]][["Example Albacore Stock"]]                         0.077 MB
#> 

# Retrieve full results without printing
sizes <- S4SlotSizes(Hist, verbose = FALSE)
sizes[sizes$mb > 1, ]  # slots larger than 1 MB
#> [1] path mb  
#> <0 rows> (or 0-length row.names)
# }
```
