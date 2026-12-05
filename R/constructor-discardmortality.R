#' Discard Mortality
#'
#' Construct and manipulate a [discardmortality-class] object defining the
#' proportion of discarded catch that dies, for use in a [Fleet()] object.
#' Discard mortality is optional; if not specified, all discarded fish are
#' assumed to survive.
#'
#' @param MeanAtAge Numeric, numeric vector, or array, or `NULL`. Mean discard
#'   mortality at age. Values must be between 0 (all discards survive) and 1
#'   (all discards die). Accepted forms:
#'   - `NULL` (default): creates an empty [discardmortality-class] object.
#'     [PopulateDiscardMortality()] sets discard mortality to 0 for all age
#'     and length classes.
#'   - Scalar: constant mortality applied to all ages. Wrapped internally to a
#'     `1 x nAge x 1` array.
#'   - Numeric vector of length `nAge`: mortality specified per age class.
#'     Wrapped internally to a `1 x nAge x 1` array.
#'   - Numeric array with dimensions `Sim x Age x Year` and named dimnames.
#'
#'   An object that contains `DiscardMortality` objects returns them; see
#'   *Pass-Through Access*.
#'
#'   Unlike [Selectivity()] and [Retention()], `DiscardMortality` does not
#'   support model-based population via `Pars` and `Model`. Values must be
#'   supplied directly as arrays or derived from `MeanAtLength`.
#'
#' @param MeanAtLength Numeric array or `NULL`. Mean discard mortality at
#'   length with dimensions `Sim x Class x Year`. If provided and `MeanAtAge`
#'   is not supplied, `MeanAtAge` is derived from it via the age-length key
#'   during [PopulateDiscardMortality()]. A numeric vector is
#'   also accepted and converted to a `1 x nClass x 1` array automatically,
#'   using `Classes` if supplied or the [length-class] object's own `Classes`
#'   otherwise; if `Classes` differs from the [length-class] object's, the
#'   `ALK` is recalculated on `Classes`.
#' @param Classes Numeric vector or `NULL`. Lower bounds of the length bins
#'   corresponding to the second dimension of `MeanAtLength`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.
#'   Default `NULL`.
#' @param Misc List. Miscellaneous additional inputs. Default `list()`.
#' @param x A [discardmortality-class] object, or an object that contains
#'   `DiscardMortality` objects for `DiscardMortality<-` (see
#'   *Pass-Through Access*).
#' @param value For `DiscardMortality<-`: a [discardmortality-class] object,
#'   or a list of them named by fleet or by stock and fleet (see
#'   *Pass-Through Access*).
#'
#' @details
#' Discard mortality defines the proportion of discarded catch that dies.
#' Fish that are selected but not retained (as defined by [Retention()]) are
#' treated as discards; `DiscardMortality` determines how many of those fish
#' die as a result of the capture-and-release process.
#'
#' Unlike [Selectivity()] and [Retention()], discard mortality does not
#' support model-based population via `Pars` and `Model`. Values must be
#' supplied directly as `MeanAtAge` or `MeanAtLength` arrays. If neither is
#' supplied, [PopulateDiscardMortality()] defaults to 0 (all discards survive)
#' for all age and length classes.
#'
#' ## Array Format
#'
#' `MeanAtAge` may be a scalar, a vector of length `nAge`, or a full
#' `Sim x Age x Year` array. Scalars and vectors are wrapped internally to
#' arrays with a single simulation and year, then extended to cover all
#' simulations and years during population. If `MeanAtAge` is not supplied,
#' it is derived from `MeanAtLength` using the age-length key. Values
#' calculated by [Populate()] (rather than supplied) are recalculated when the
#' object is populated again.
#'
#' ## Attaching to a Fleet
#'
#' A [discardmortality-class] object can be attached to a [Fleet()] with
#' `DiscardMortality(Fleet) <- MyDiscardMortality` and retrieved with
#' `DiscardMortality(Fleet)`.
#'
#' Individual slots may be accessed or modified using [MeanAtAge()],
#' [MeanAtLength()], and [Classes()].
#'
#' @template passthrough-fleet
#' @templateVar slot DiscardMortality
#' @templateVar arg MeanAtAge
#' @templateVar containers yes
#' @templateVar extra an [advice-class] object: the discard mortality set by an MP. The slot of these objects can also be replaced.
#'
#' @return
#' - `DiscardMortality()` returns a [discardmortality-class] object. If
#'   `MeanAtAge` contains `DiscardMortality` objects, returns them (see
#'   *Pass-Through Access*).
#' - `DiscardMortality<-` returns `x` with the `DiscardMortality` slot
#'   replaced by `value`.
#'
#' @seealso
#' - [discardmortality-class] for the class definition and slot-level
#'   documentation.
#' - [Fleet()] for the enclosing fleet constructor.
#' - [Selectivity()], [Retention()] for related fleet components.
#' - [PopulateDiscardMortality()] for population details.
#'
#' @family fleet
#'
#' @example man-examples/class-DiscardMortality.R
#'
#' @export
#' @seealso openMSE Technical Manual: [Discard Mortality](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-discard-mortality)
DiscardMortality <- function(MeanAtAge    = NULL,
                             MeanAtLength = NULL,
                             Classes      = NULL,
                             Misc         = list()) {
  
  if (.IsFleetComponentSource(MeanAtAge, Extra = 'advice'))
    return(.GetFleetSlot(MeanAtAge, 'DiscardMortality'))
  .CheckScheduleNotList('DiscardMortality', MeanAtAge, MeanAtLength)

  methods::new(
    "discardmortality",
    MeanAtAge    = MeanAtAge,
    MeanAtLength = MeanAtLength,
    Classes      = Classes,
    Misc         = Misc
  )
}


#' @rdname DiscardMortality
#' @export
`DiscardMortality<-` <- function(x, value) {
  .AssignFleetSlot(x, value, 'DiscardMortality', Extra = 'advice')
}

# per-fleet schedules are a list of objects, not a list inside one object's slot
.CheckScheduleNotList <- function(Type, MeanAtAge = NULL, MeanAtLength = NULL, MeanAtWeight = NULL) {
  Vals <- list(MeanAtAge = MeanAtAge, MeanAtLength = MeanAtLength, MeanAtWeight = MeanAtWeight)
  Bad  <- names(Vals)[vapply(Vals, \(v) is.list(v) && !is.data.frame(v), logical(1))]
  if (!length(Bad)) return(invisible(NULL))
  cli::cli_abort(c(
    "x" = "{.arg {Bad[1]}} must be a numeric vector or array, not a list.",
    "i" = "For a different schedule for each fleet, use a list of {.fn {Type}} objects, one per fleet:",
    " " = "{.code list(Fleet1 = {Type}({Bad[1]} = ...), Fleet2 = {Type}({Bad[1]} = ...))}"
  ), call = NULL)
}
