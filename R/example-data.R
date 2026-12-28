#' Example Data Objects
#'
#' Example [data-class] objects with 40 years of simulated fishery data (1986 to
#' 2025) from one area. They can be used to try management procedures, and to
#' condition an operating model with `Condition()` in the SAMtool package.
#'
#' @format [data-class] objects with the `Years`, `LifeHistory`, and `Landings`
#'   slots populated, and:
#'
#' ## `DataRichExData`
#' - `Landings`: one fleet, `"Trawl"` (`CV = 0.05`).
#' - `Survey`: `"Trawl Survey"`, an index of total biomass from 1996
#'   (`CV = 0.15`).
#' - `LandingsAtAge`: 200 fish in each year from 2001.
#'
#' ## `TwoFleetExData`
#' - `Landings`: two fleets, `"Longline"` and `"Trawl"` (`CV = 0.1`).
#' - `CPUE`: the catch rate of `"Longline"` from 1996 (`CV = 0.2`).
#' - `Survey`: `"Trawl Survey"`, an index of total biomass in every second year
#'   from 1999 (`CV = 0.2`).
#' - `LandingsAtSize`: 300 fish from `"Longline"` in each year from 2004, except
#'   2013 and 2014. There are no samples from `"Trawl"`.
#' - `Exploitation`: the selectivity of `"Trawl"`.
#'
#' ## `DataLimitedExData`
#' - `Landings`: one fleet, `"Handline"` (`CV = 0.1`).
#' - `Survey`: `"Survey"`, an index of total biomass from 2001 (`CV = 0.25`).
#' - `Exploitation`: the selectivity of `"Handline"`.
#'
#' @details
#' Landings are in tonnes, lengths in cm, and weights in kg. Years without
#' observations are `NA`.
#'
#' Each object was generated from an operating model with one simulation. The
#' stock was unfished at the start of 1986. The life history and selectivity in
#' the data are those of the operating model, without error. The other values of
#' the operating model are:
#'
#' | | `DataRichExData` | `TwoFleetExData` | `DataLimitedExData` |
#' |---|---|---|---|
#' | Unfished recruitment (thousands) | 5000 | 2000 | 8000 |
#' | `SB0` (t) | 31900 | 16800 | 2790 |
#' | `SB/SB0` in 2025 | 0.35 | 0.30 | 0.30 |
#' | `SB/SBMSY` in 2025 | 1.28 | 0.98 | 1.01 |
#' | `F/FMSY` in 2025 | 0.48 | 1.05 | 0.95 |
#' | `FMSY` | 0.235 | 0.135 | 0.517 |
#' | `MSY` (t) | 2850 | 749 | 412 |
#'
#' The stocks and fisheries are for illustration only and do not represent real
#' populations.
#'
#' @seealso [Data()] and [data-class] for the structure of the objects,
#'   [PlotData()], [ReadDataCSV()], [IndexRate()], [IndexTarget()], and
#'   [SurplusProduction()].
#'
#' @family data
#'
#' @examples
#' DataRichExData
#' FleetNames(TwoFleetExData)
#'
#' # advice from management procedures
#' IndexRate(DataRichExData)
#' IndexTarget(DataLimitedExData)
#'
#' \donttest{
#' PlotData(TwoFleetExData)
#' SurplusProduction(DataRichExData)
#' }
#'
#' @seealso openMSE Technical Manual: [The Data Object](https://docs.openmse.com/mp-data-object.html)
#' @name ExampleData
#' @aliases DataRichExData TwoFleetExData DataLimitedExData
NULL

#' @rdname ExampleData
"DataRichExData"

#' @rdname ExampleData
"TwoFleetExData"

#' @rdname ExampleData
"DataLimitedExData"
