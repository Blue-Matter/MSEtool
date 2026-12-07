#' ImpSlot Constructor and Accessors
#'
#' Construct an [impslot-class] object representing implementation uncertainty
#' for a single management control, or access and replace individual slots.
#'
#' @param Mean Numeric array or list of arrays, or `NULL` (default). Mean
#'   implemented fraction of the management recommendation (e.g. `1` = perfect
#'   compliance with the TAC). When `NULL`, the slot is left at its class
#'   default.
#' @param SD Numeric array or list of arrays, or `NULL` (default). Standard
#'   deviation of implementation error around `Mean`. When `NULL`, the slot is
#'   left at its class default.
#' @param Compliance Scalar, length-2 uniform bounds `c(lower, upper)` (one
#'   draw per simulation, used in every year), a `[Sim x Year]` array, or
#'   `NULL` (default). Meaning depends on which
#'   control (`TAC`, `Effort`, or `Size`) this `impslot` is attached to (see
#'   Details). Values should be in \eqn{[0, 1]}. 
#' @param Error Numeric array or list of arrays, or `NULL` (default). Realised
#'   implementation error, a per simulation/year multiplicative factor
#'   applied to the advised TAC or effort before effort-solving. When
#'   supplied directly, `Mean` and `SD` are stored but `Error` is not
#'   re-derived from them during simulation. When `NULL`, `Error` is 
#'   stochastically generated from
#'   `Mean` and `SD` at simulation time (see [PopulateImpSlot()]).
#' @param Misc List. Miscellaneous additional objects. Default `list()`.
#' @param x An [impslot-class] object.
#' @param value The value to assign to the slot.
#'
#' @details
#' ## Mean, SD, and Error
#' `Mean` and `SD` together parameterise a lognormal distribution for
#' `Error`, a general implementation-error multiplier applied to the
#' advised TAC/effort regardless of how many stocks are in the OM (e.g.
#' `Mean = 0.9` models a fleet that implements 90% of the recommended TAC
#' on average). See [PopulateImpSlot()] for exactly how `Mean`/`SD` expand
#' to `Error`.
#'
#' ## Compliance
#'
#' For `TAC` and `Effort`, `Compliance` applies to multi-complex OMs, where it
#' governs how a fleet combines the controls set by different complexes. A
#' fleet's effort is the lowest of
#' \eqn{\kappa_c E_c + (1 - \kappa_c) E_{max}} across the complexes that set a
#' control, where \eqn{E_c} is the effort implied by complex `c` (the advised
#' effort, or the effort at which its TAC is reached), \eqn{\kappa_c} is this
#' `Compliance` and \eqn{E_{max}} is the largest \eqn{E_c}. `1` makes the
#' complex a hard limit, `0` removes its influence, and unset is treated as
#' `1`. See [Imp()].
#'
#' For `Size`, it is not applied: size-based regulations are always adopted in
#' full.
#' 
#' @return
#' - `ImpSlot()` returns a new [impslot-class] object.
#' - `Compliance()` returns the `Compliance` slot of an [impslot-class]
#'   object `x`, and `Compliance<-` returns `x` with the slot replaced. The
#'   `Mean`, `SD`, and `Error` slots are accessed with [Mean()], [SD()], and
#'   [Error()].
#'
#' @seealso
#' - [impslot-class] for the class definition.
#' - [Imp()] for the enclosing constructor and accessor.
#' - [TACImp()], [Effort()], [Size()] for slot-level accessors on
#'   [imp-class] objects.
#'
#' @family imp
#'
#' @examples
#' # Empty impslot
#' sl <- ImpSlot()
#'
#' # With Mean and SD specified
#' sl <- ImpSlot(Mean = 1, SD = 0.1, Compliance = 0.9)
#'
#' # Supplying Error directly (bypasses stochastic generation)
#' sl <- ImpSlot(Error = array(rnorm(100, 1, 0.05), dim = c(10, 10)))
#'
#' @name ImpSlot
#' @export
#' @seealso openMSE Technical Manual: [Implementing Management Advice](https://docs.openmse.com/concept-advice-implementation.html), [Resolving TAC and Effort Values](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-resolve)
ImpSlot <- function(Mean       = NULL,
                    SD         = NULL,
                    Compliance = NULL,
                    Error      = NULL,
                    Misc       = list()) {
  .Object <- methods::new("impslot")
  if (!is.null(Mean))       .Object@Mean       <- Mean
  if (!is.null(SD))         .Object@SD         <- SD
  if (!is.null(Compliance)) .Object@Compliance <- Compliance
  if (!is.null(Error))      .Object@Error      <- Error
  .Object@Misc <- Misc
  methods::validObject(.Object)
  .Object
}

#' @rdname ImpSlot
#' @export
Compliance <- function(x) {
  .AccessSlot(x, 'Compliance')
}

#' @rdname ImpSlot
#' @export
`Compliance<-` <- function(x, value) {
  .AssignSlot(x, value, 'Compliance')
}
