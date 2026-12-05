#' Selectivity
#'
#' Construct and manipulate a [selectivity-class] object defining
#' selectivity-at-age, selectivity-at-length, or selectivity-at-weight for a
#' [Fleet()] object. Selectivity is required for all fleets.
#'
#' @param Pars Named list of selectivity parameters passed to the selectivity
#'   model function. Parameter names must match the arguments of the chosen
#'   model (see [SelectivityModels()]). Arguments with a default value (e.g.
#'   `Vmaxlen = 1`) are optional and take their default when omitted. Each
#'   element may be a scalar, vector,
#'   or array; see [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for accepted formats. Default `list()`
#'   (empty).
#'
#'   If `Pars` and `Model` are both provided, `MeanAtAge` is computed from the
#'   model and any values already in `MeanAtAge` are overwritten. To preserve
#'   a user-specified `MeanAtAge`, leave `Pars = list()` (the default).
#'
#'   An object that contains `Selectivity` objects returns them; see
#'   *Pass-Through Access*.
#'
#' @param Model Character or function or `NULL`. Selectivity model identifier.
#'   If `NULL` (default), the model is inferred automatically from the names
#'   in `Pars`. May also be supplied as a custom R function
#'   with arguments matching those in `Pars`. See [SelectivityModels()] for
#'   built-in options.
#'   A custom function takes the size argument `Ages`, `Length`, or `Weight`
#'   (the basis it is evaluated on) and one argument for each parameter in
#'   `Pars`. Arguments with a default value are optional.
#' @param MeanAtAge Numeric array or `NULL`. Mean selectivity-at-age with
#'   dimensions `Sim x Age x Year` (area dimension added during population).
#'   Used directly when `Pars` is empty.
#'   See [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for
#'   accepted array formats. **Note:** if `Pars` holds a resolvable model,
#'   any values supplied here are overwritten during population.
#' @param MeanAtLength Numeric array or `NULL`. Mean selectivity-at-length
#'   with dimensions `Sim x Class x Year`. If provided, `Pars` is empty, and
#'   `MeanAtAge` is not supplied, `MeanAtAge` is derived from it via the
#'   age-length key. A numeric vector is also accepted and converted to a
#'   `1 x nClass x 1` array automatically, using `Classes` if supplied or the
#'   [length-class] object's own `Classes` otherwise; if `Classes` differs
#'   from the [length-class] object's, the `ALK` is recalculated on `Classes`.
#' @param MeanAtWeight Numeric array or `NULL`. Mean selectivity-at-weight
#'   with dimensions `Sim x Class x Year`. A numeric vector is also accepted
#'   and converted the same way as `MeanAtLength`, using the [weight-class]
#'   object's `AWK`. Default `NULL`.
#' @param Classes Numeric vector or `NULL`. Lower bounds of the length or
#'   weight bins corresponding to the second dimension of `MeanAtLength` or
#'   `MeanAtWeight`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is open-ended. Default `NULL`.
#' @param isRel Logical. If `TRUE`, the length parameters of an at-length
#'   model (`L5`, `LFS`, `SL50`, `SL50_95`, `SL`) are interpreted as multiples of the length-at-50%-maturity
#'   (`L50`) of the paired stock rather than absolute length values. A
#'   [Maturity()] object must be available to [PopulateSelectivity()] for
#'   scaling to occur. Default `FALSE`.
#' @param isAtLength Logical. Whether `MeanAtLength`/`MeanAtWeight` (or an
#'   at-length/at-weight `Model`) reflect a genuinely length- or weight-
#'   selectivity schedule. Set `FALSE` when selectivity is only meaningfully
#'   defined at age (e.g. imported from an age-structured assessment) so that
#'   fleet weight-at-age calculations skip weighting by this object's at-length
#'   schedule and use the stock's plain weight-at-age
#'   instead. Default `TRUE`.
#' @param Misc List. Miscellaneous additional inputs. Default `list()`.
#' @param x A [selectivity-class] object, or an object that contains
#'   `Selectivity` objects for `Selectivity<-` (see *Pass-Through Access*).
#' @param value For `Selectivity<-`: a [selectivity-class] object, or a list of them named by
#'   fleet or by stock and fleet (see *Pass-Through Access*). For
#'   `isRel<-` and `isAtLength<-`: a logical value.
#'
#' @details
#' Selectivity is required for all [fleet-class] objects. It defines the
#' probability that a fish of a given age, length, or weight is caught by the
#' gear, on a scale from 0 to 1.
#'
#' ## Specifying Selectivity
#'
#' There are two ways to specify selectivity:
#'
#' **Model-based** (recommended): supply `Pars` as a named list whose element
#' names match the arguments of a built-in or custom model function. The model
#' is resolved automatically unless `Model` is specified explicitly. See
#' [SelectivityModels()] for available models and their required parameters,
#' and [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for
#' how parameter values are structured across simulations and years.
#'
#' Available model families are: logistic (at-age, at-length, at-weight),
#' knife-edge (at-age, at-length), and double-normal (at-length, at-weight).
#' At-length and at-weight schedules are converted to at-age internally using
#' the age-length or age-weight key.
#'
#' **Direct array**: leave `Pars = list()` and supply `MeanAtAge`,
#' `MeanAtLength`, or `MeanAtWeight` directly. A supplied `MeanAtAge` is used
#' as is; otherwise `MeanAtAge` is derived from `MeanAtLength`, then
#' `MeanAtWeight`. `MeanAtLength` is calculated from `MeanAtAge` when it is
#' not supplied.
#'
#' These two approaches are mutually exclusive: if `Pars` is non-empty and
#' `Model` can be resolved, any values in `MeanAtAge`, `MeanAtLength`, and
#' `MeanAtWeight` are overwritten. Values calculated by [Populate()] (rather
#' than supplied) are recalculated when the object is populated again, e.g.
#' after `Pars` or the [length-class] object change.
#'
#' ## Relative Parameters
#'
#' When `isRel = TRUE`, the length parameters of an at-length model (`L5`,
#' `LFS`, `SL50`, `SL50_95`, `SL`) are multiplied by the maturity `L50` of the
#' paired stock before the selectivity curve is computed, and `isRel` is then
#' set to `FALSE`. A custom model function is scaled the same way when its
#' parameters use these names. `isRel = TRUE` with an at-age or at-weight
#' model is an error. This allows selectivity to be expressed as a fraction of
#' the length at 50% maturity rather than an absolute length, which is useful
#' when the same fleet configuration is applied across stocks with different
#' growth characteristics. `L50` is the maturity `L50` parameter, or is
#' interpolated from maturity-at-length (calculated from maturity-at-age with
#' the age-length key when maturity is supplied at age). The relative values
#' are kept, so selectivity is re-scaled when the object is populated again
#' after maturity changes.
#'
#' ## Attaching to a Fleet
#'
#' A [selectivity-class] object can be attached to a [Fleet()] with
#' `Selectivity(Fleet) <- MySelectivity` and retrieved with
#' `Selectivity(Fleet)`.
#'
#' Individual slots may be accessed or modified using [Pars()], [Model()],
#' [MeanAtAge()], [MeanAtLength()], [MeanAtWeight()], [Classes()], and
#' [isRel()].
#'
#' @template passthrough-fleet
#' @templateVar slot Selectivity
#' @templateVar arg Pars
#' @templateVar containers yes
#' @templateVar extra an [advice-class] object: the selectivity set by an MP, and an [indicesobs-class] object: the selectivity of the index (see also [IndexSelectivity()]). The slot of these objects can also be replaced.
#'
#' @return
#' - `Selectivity()` returns a [selectivity-class] object. If `Pars` contains `Selectivity`
#'   objects, returns them (see *Pass-Through Access*).
#' - `Selectivity<-` returns `x` with the `Selectivity` slot replaced by
#'   `value`.
#' - `isRel()` and `isAtLength()` return the `isRel` and `isAtLength` slots
#'   of a [selectivity-class] or [retention-class] object `x`.
#' - `isRel<-` and `isAtLength<-` return `x` with the slot updated.
#'
#' @seealso
#' - [selectivity-class] for the class definition and slot-level
#'   documentation.
#' - [SelectivityModels()] for available model functions and their parameters.
#' - [Fleet()] for the enclosing fleet constructor.
#' - [Retention()], [DiscardMortality()] for related fleet components.
#' - [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for how
#'   `Pars`, `Model`, and `MeanAt*` arrays are structured.
#' - [PopulateSelectivity()] for population details.
#'
#' @family fleet
#'
#' @example man-examples/class-Selectivity.R
#'
#' @export
#' @seealso openMSE Technical Manual: [Selectivity](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-selectivity)
Selectivity <- function(Pars         = list(),
                        Model        = NULL,
                        MeanAtAge    = NULL,
                        MeanAtLength = NULL,
                        MeanAtWeight = NULL,
                        Classes      = NULL,
                        isRel        = FALSE,
                        isAtLength   = TRUE,
                        Misc         = list()) {

  if (.IsFleetComponentSource(Pars, Extra = c('advice', 'indicesobs')))
    return(.GetFleetSlot(Pars, 'Selectivity'))

  if (!inherits(Pars, 'list'))
    cli::cli_abort(c(
      'x' = '`Pars` must be a list',
      'i' = 'Currently as {.cls {class(Pars)}} object'
    ))
  .CheckScheduleNotList('Selectivity', MeanAtAge, MeanAtLength, MeanAtWeight)

  methods::new(
    "selectivity",
    Pars         = Pars,
    Model        = Model,
    isRel        = isRel,
    isAtLength   = isAtLength,
    MeanAtAge    = MeanAtAge,
    MeanAtLength = MeanAtLength,
    MeanAtWeight = MeanAtWeight,
    Classes      = Classes,
    Misc         = Misc
  )
}


#' @rdname Selectivity
#' @export
isRel <- function(x) {
  .CheckClass(x, c("selectivity", "retention"), "x")
  x@isRel
}

#' @rdname Selectivity
#' @export
`isRel<-` <- function(x, value) {
  .CheckClass(x, c("selectivity", "retention"), "x")
  x@isRel <- value
  methods::validObject(x)
  x
}

#' @rdname Selectivity
#' @export
`Selectivity<-`<- function(x,value) {
  .AssignFleetSlot(x, value, 'Selectivity', Extra = c('advice', 'indicesobs'))
}

#' @rdname Selectivity
#' @export
isAtLength <- function(x) {
  .CheckClass(x, c("selectivity", "retention"), "x")
  x@isAtLength
}

#' @rdname Selectivity
#' @export
`isAtLength<-` <- function(x, value) {
  .CheckClass(x, c("selectivity", "retention"), "x")
  x@isAtLength <- value
  methods::validObject(x)
  x
}
