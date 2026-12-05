#' Retention
#'
#' Construct and manipulate a [retention-class] object defining
#' retention-at-age, retention-at-length, or retention-at-weight for a
#' [Fleet()] object. Retention is optional; if not specified, all age and
#' length classes are assumed fully retained.
#'
#' @param Pars Named list of retention parameters passed to the retention
#'   model function. Parameter names must match the arguments of the chosen
#'   model (see [RetentionModels()]). Arguments with a default value (e.g.
#'   `MaxRet = 1`, `Rmaxlen = 1`) are optional and take their default when
#'   omitted. Each element may be a scalar, vector, or
#'   array; see [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for accepted formats. Default `list()`
#'   (empty).
#'
#'   If `Pars` and `Model` are both provided, `MeanAtAge` is computed from the
#'   model and any values already in `MeanAtAge` are overwritten. To preserve
#'   a user-specified `MeanAtAge`, leave `Pars = list()` (the default).
#'
#'   An object that contains `Retention` objects returns them; see
#'   *Pass-Through Access*.
#'
#' @param Model Character or function or `NULL`. Retention model identifier.
#'   If `NULL` (default), the model is inferred automatically from the names
#'   in `Pars`. May also be supplied as a custom R function
#'   with arguments matching those in `Pars`. See [RetentionModels()] for
#'   built-in options.
#'   A custom function takes the size argument `Ages`, `Length`, or `Weight`
#'   (the basis it is evaluated on) and one argument for each parameter in
#'   `Pars`. Arguments with a default value are optional.
#' @param MeanAtAge Numeric array or `NULL`. Mean retention-at-age with
#'   dimensions `Sim x Age x Year` (area dimension added during population).
#'   Used directly when `Pars` is empty.
#'   See [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for
#'   accepted array formats. **Note:** if `Pars` holds a resolvable model,
#'   any values supplied here are overwritten during population.
#' @param MeanAtLength Numeric array or `NULL`. Mean retention-at-length with
#'   dimensions `Sim x Class x Year`. If provided, `Pars` is empty, and
#'   `MeanAtAge` is not supplied, `MeanAtAge` is derived from it via the
#'   age-length key. A numeric vector is also accepted and converted to a
#'   `1 x nClass x 1` array automatically, using `Classes` if supplied or the
#'   [length-class] object's own `Classes` otherwise; if `Classes` differs
#'   from the [length-class] object's, the `ALK` is recalculated on `Classes`.
#' @param MeanAtWeight Numeric array or `NULL`. Mean retention-at-weight with
#'   dimensions `Sim x Class x Year`. A numeric vector is also accepted and
#'   converted the same way as `MeanAtLength`, using the [weight-class]
#'   object's `AWK`. Default `NULL`.
#' @param Classes Numeric vector or `NULL`. Lower bounds of the length or
#'   weight bins corresponding to the second dimension of `MeanAtLength` or
#'   `MeanAtWeight`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is open-ended. Default `NULL`.
#' @param isRel Logical. If `TRUE`, the length parameters of an at-length
#'   model (`LR5`, `LFR`, `RL50`, `RL50_95`, `RL`) are interpreted as multiples of the length-at-50%-maturity
#'   (`L50`) of the paired stock rather than absolute length values. A
#'   [Maturity()] object must be available to [PopulateRetention()] for
#'   scaling to occur. Default `FALSE`.
#' @param isAtLength Logical. Whether `MeanAtLength`/`MeanAtWeight` (or an
#'   at-length/at-weight `Model`) reflect a genuinely length- or weight-
#'   retention schedule. Set `FALSE` when retention is only meaningfully
#'   defined at age (e.g. imported from an age-structured assessment); fleet
#'   retained weight-at-age then equals the selected weight-at-age. Set to
#'   `FALSE` automatically when retention is supplied only as `MeanAtAge` or
#'   `MeanAtWeight`.
#'   Default `TRUE`.
#' @param Misc List. Miscellaneous additional inputs. Default `list()`.
#' @param x A [retention-class] object, or an object that contains
#'   `Retention` objects for `Retention<-` (see *Pass-Through Access*).
#' @param value For `Retention<-`: a [retention-class] object, or a list of them named by
#'   fleet or by stock and fleet (see *Pass-Through Access*).
#'
#' @details
#' Retention is optional for all [fleet-class] objects. It defines the
#' probability that a selected fish is retained, on a scale from 0 to 1.
#' Fish that are selected but not retained are treated as discards, and their
#' fate is determined by [DiscardMortality()].
#'
#' When no [retention-class] object is supplied, [PopulateRetention()] sets
#' full retention (1) for all age and length classes.
#'
#' ## Specifying Retention
#'
#' There are two ways to specify retention:
#'
#' **Model-based** (recommended): supply `Pars` as a named list whose element
#' names match the arguments of a built-in or custom model function. The model
#' is resolved automatically unless `Model` is specified explicitly. See
#' [RetentionModels()] for available models and their required parameters, and
#' [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for how
#' parameter values are structured across simulations and years.
#'
#' Available model families are: logistic (at-age, at-length, at-weight, with
#' optional `MaxRet` asymptote), knife-edge (at-age, at-length), and
#' double-normal (at-length, at-weight). At-length and at-weight schedules are
#' converted to at-age internally using the age-length or age-weight key.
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
#' When `isRel = TRUE`, the length parameters of an at-length model (`LR5`,
#' `LFR`, `RL50`, `RL50_95`, `RL`) are multiplied by the maturity `L50` of the
#' paired stock before the retention curve is computed, and `isRel` is then
#' set to `FALSE`. A custom model function is scaled the same way when its
#' parameters use these names. `isRel = TRUE` with an at-age or at-weight
#' model is an error. `L50` is found as for [Selectivity()], and retention is
#' re-scaled when the object is populated again after maturity changes.
#'
#' ## Attaching to a Fleet
#'
#' A [retention-class] object can be attached to a [Fleet()] with
#' `Retention(Fleet) <- MyRetention` and retrieved with `Retention(Fleet)`.
#'
#' Individual slots may be accessed or modified using [Pars()], [Model()],
#' [MeanAtAge()], [MeanAtLength()], [MeanAtWeight()], and [Classes()].
#'
#' The `isRel` and `isAtLength` slots are accessed with [isRel()] and
#' [isAtLength()].
#'
#' @template passthrough-fleet
#' @templateVar slot Retention
#' @templateVar arg Pars
#' @templateVar containers yes
#' @templateVar extra an [advice-class] object: the retention set by an MP. The slot of these objects can also be replaced.
#'
#' @return
#' - `Retention()` returns a [retention-class] object. If `Pars` contains `Retention`
#'   objects, returns them (see *Pass-Through Access*).
#' - `Retention<-` returns `x` with the `Retention` slot replaced by `value`.
#'
#' @seealso
#' - [retention-class] for the class definition and slot-level documentation.
#' - [RetentionModels()] for available model functions and their parameters.
#' - [Fleet()] for the enclosing fleet constructor.
#' - [Selectivity()], [DiscardMortality()] for related fleet components.
#' - [Specifying Biological and Fleet Schedules](https://docs.openmse.com/concept-schedules.html) for how
#'   `Pars`, `Model`, and `MeanAt*` arrays are structured.
#' - [PopulateRetention()] for population details.
#'
#' @family fleet
#'
#' @example man-examples/class-Retention.R
#'
#' @export
#' @seealso openMSE Technical Manual: [Retention](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-retention)
Retention <- function(Pars         = list(),
                      Model        = NULL,
                      MeanAtAge    = NULL,
                      MeanAtLength = NULL,
                      MeanAtWeight = NULL,
                      Classes      = NULL,
                      isRel        = FALSE,
                      isAtLength   = TRUE,
                      Misc         = list()) {

  if (.IsFleetComponentSource(Pars, Extra = 'advice'))
    return(.GetFleetSlot(Pars, 'Retention'))

  if (!inherits(Pars, 'list'))
    cli::cli_abort(c(
      'x' = '`Pars` must be a list',
      'i' = 'Currently as {.cls {class(Pars)}} object'
    ))
  .CheckScheduleNotList('Retention', MeanAtAge, MeanAtLength, MeanAtWeight)

  object <- methods::new(
    "retention",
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
  object
}

#' @rdname Retention
#' @export
`Retention<-` <- function(x,value) {
  .AssignFleetSlot(x, value, 'Retention', Extra = 'advice')
}


