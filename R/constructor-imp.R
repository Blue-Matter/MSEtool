#' Imp Constructor and Accessor
#'
#' Construct an [imp-class] object defining implementation error for TAC,
#' effort, and size-based management controls, or extract the `Imp` slot from
#' an enclosing object.
#'
#' @param Name `character(1)` or an S4 object. Unique identifier for this
#'   implementation error model. Default `NULL`.
#'
#'   If `Name` is an [om-class] object, or a [hist-class] or [mse-class]
#'   object (using its embedded `OM`), `Imp()` returns its `Imp` slot rather
#'   than constructing a new object. See *Pass-Through Access* in Details.
#' @param TAC An [impslot-class] object, or `NULL` (default). Implementation
#'   error for total allowable catch recommendations. When `NULL`, an empty
#'   [impslot-class] is created via [ImpSlot()].
#' @param Effort An [impslot-class] object, or `NULL` (default). Implementation
#'   error for effort-based controls. When `NULL`, an empty [impslot-class] is
#'   created via [ImpSlot()].
#' @param Size An [impslot-class] object, or `NULL` (default). Implementation
#'   of size-based regulations (e.g. minimum landing size). Size-based
#'   regulations are always applied in full (see Details). When
#'   `NULL`, an empty [impslot-class] is created via [ImpSlot()].
#' @param Misc List. Miscellaneous additional objects. Default `list()`.
#'
#' @details
#' ## Pass-Through Access
#' When `Name` is an [om-class] object, or a [hist-class] or [mse-class]
#' object (using its embedded `OM`), `Imp()` acts as an accessor and returns
#' its `Imp` slot directly. This allows a consistent interface for both
#' construction and retrieval:
#'
#' ```r
#' imp_obj <- Imp(om)          # extract from OM
#' Imp(om) <- Imp("MyImp")    # assign to OM
#' ```
#'
#' ## Sub-object initialisation
#' When any of `TAC`, `Effort`, or `Size` is `NULL`, an empty [impslot-class]
#' object is created automatically so that the returned [imp-class] object is
#' always fully populated and valid.
#'
#' ## What is consumed during simulation
#' `TAC@Mean`/`SD`/`Error` and `Effort@Mean`/`SD`/`Error` are applied as a
#' multiplicative implementation-error factor to the advised TAC/effort
#' before effort-solving (`Error` is generated from `Mean`/`SD` if not
#' supplied directly -- see [PopulateImpSlot()]).
#'
#' `TAC@Compliance` and `Effort@Compliance` (`[Sim x Year]` within each
#' fleet/complex's `impslot`, in `[0, 1]`) govern how a fleet combines the
#' controls set by several complexes. They apply to OMs with more than one
#' complex, and are not consulted for a fleet that only one complex controls.
#'
#' For each fleet, a complex `c` that sets a control implies an effort
#' \eqn{E_c}: the advised effort, or the effort at which the fleet's catch of
#' that complex reaches its TAC. With compliance \eqn{\kappa_c} and
#' \eqn{E_{max}} the largest \eqn{E_c}, the fleet fishes at
#'
#' \deqn{E = \min_c \left[ \kappa_c E_c + (1 - \kappa_c) E_{max} \right]}
#'
#' - `1` for every complex: the fleet fishes at the lowest \eqn{E_c}, so it
#'   stops when the first control is reached.
#' - `0` for a complex: that complex does not restrain the fleet. If it is
#'   `0` for every complex the fleet fishes at the highest \eqn{E_c}.
#' - Values between `0` and `1` restrain the fleet partially.
#'
#' Unset compliance is treated as `1`. A complex that sets no control for a
#' fleet is not included.
#'
#' `Size@Compliance` is not applied: size-based regulations
#' (`Advice@Retention` and `Advice@Selectivity`) are always adopted in full by
#' the whole fleet in the year they change. A value other than `1` is ignored
#' and recorded in the log. `Size@Mean`/`SD`/`Error` are not used.
#'
#' @param x An [om-class] object, for `Imp<-`; an [imp-class] object, for
#'   `TACImp()`/`TACImp<-` and `Size()`/`Size<-`.
#' @param value For `Imp<-`: a single [imp-class] object (replicated across
#'   every complex/fleet), a flat list of [imp-class] objects of length
#'   `nFleet` (replicated across every complex), or a nested list
#'   `[[complex]][[fleet]]` of [imp-class] objects. For `TACImp<-`: an
#'   [impslot-class] object to assign to the `TAC` slot. For `Size<-`: an
#'   [impslot-class] object to assign to the `Size` slot.
#'
#' @return
#' - `Imp()` returns a new [imp-class] object when `Name` is `NULL` or a
#'   character string.
#' - `Imp()` returns the `Imp` slot when `Name` is an [om-class],
#'   [hist-class], or [mse-class] object.
#' - `Imp<-` returns `x` with the `Imp` slot replaced.
#' - `TACImp()`, `Effort()`, `Size()` return the corresponding
#'   [impslot-class] slot from an [imp-class] object `x`. (`TAC()` is not
#'   used for this purpose because it is already defined elsewhere in the
#'   package as a function for running MPs against a [data-class] object.)
#' - `TACImp<-`, `Effort<-`, `Size<-` return `x` with the named slot
#'   replaced.
#'
#' @seealso
#' - [imp-class] for the class definition.
#' - [impslot-class] and [ImpSlot()] for the sub-object constructor and
#'   slot-level accessors.
#' - [TACImp()], [Effort()], [Size()] for extracting the `TAC`, `Effort`,
#'   and `Size` sub-objects from an [imp-class] object.
#' - [OM()] for the operating model constructor.
#' - [Advice()] for the advice object connected to implementation.
#' - [ConvertImp()] for converting legacy implementation objects.
#'
#' @family imp
#'
#'
#' @name Imp
#' @export
#' @seealso openMSE Technical Manual: [The Operating Model: Classes and Components](https://docs.openmse.com/overview-objects.html), [Implementing Management Advice](https://docs.openmse.com/concept-advice-implementation.html), [Resolving TAC and Effort Values](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-resolve)
Imp <- function(Name   = NULL,
                TAC    = NULL,
                Effort = NULL,
                Size   = NULL,
                Misc   = list()) {
  if (inherits(Name, c("hist", "mse")))
    Name <- Name@OM
  if (inherits(Name, "om"))
    return(Name@Imp)
  
  .Object <- methods::new("imp")
  if (!is.null(Name))   .Object@Name   <- Name
  .Object@TAC    <- if (!is.null(TAC))    TAC    else ImpSlot()
  .Object@Effort <- if (!is.null(Effort)) Effort else ImpSlot()
  .Object@Size   <- if (!is.null(Size))   Size   else ImpSlot()
  .Object@Misc   <- Misc

  methods::validObject(.Object)
  .Object
}

#' @rdname Imp
#' @export
`Imp<-` <- function(x, value) {
  .CheckClass(x, "om", "x")

  OM  <- x
  Imp <- value

  Complexes    <- Complexes(OM)
  nComplex     <- length(Complexes)
  ComplexNames <- names(Complexes)

  if (is.null(ComplexNames) || nComplex < 1) {
    Complexes    <- MakeNamedList(StockNames(OM))
    for (i in seq_along(Complexes))
      Complexes[[i]] <- i
    ComplexNames <- StockNames(OM)
    nComplex     <- length(Complexes)
  }

  if (is.null(ComplexNames) || nComplex < 1)
    cli::cli_abort("Add `Stock` object(s) to `OM` first")

  FleetNames <- FleetNames(OM)
  nFleet     <- length(FleetNames)

  # validate and name a flat list of imp objects, one per fleet
  check_and_name_imp <- function(imp_list) {
    cls <- purrr::map_chr(imp_list, class)
    if (any(cls != "imp"))
      cli::cli_abort(c(
        'x' = 'All elements of `value` must be a {.help MSEtool::Imp} object',
        'i' = 'Current classes of `value` are: {.val {cls}}'
      ))

    if (length(imp_list) != nFleet)
      cli::cli_abort(c(
        'x' = 'Each complex must have exactly one `Imp` object per fleet',
        'i' = 'Expected {.val {nFleet}} fleet{?s}, got {.val {length(imp_list)}}'
      ))

    names(imp_list) <- FleetNames
    imp_list
  }

  # Case 1: single imp object — replicate across all complexes and fleets
  if (inherits(Imp, "imp")) {
    OM@Imp <- MakeNamedList(ComplexNames, MakeNamedList(FleetNames, Imp))
    return(OM)
  }

  if (inherits(Imp, "list")) {
    is_nested <- purrr::every(Imp, is.list)

    # Case 2: nested list [complex][fleet]
    if (is_nested) {
      if (length(Imp) != nComplex)
        cli::cli_abort(c(
          'x' = 'Nested `value` must have one element per complex',
          'i' = 'Expected {.val {nComplex}} complex{?es}, got {.val {length(Imp)}}'
        ))

      Imp <- purrr::map(Imp, check_and_name_imp)
      names(Imp) <- ComplexNames
      OM@Imp <- Imp
      return(OM)
    }

    # Case 3: flat list of imp objects — replicate across all complexes
    named_imp <- check_and_name_imp(Imp)
    OM@Imp <- MakeNamedList(ComplexNames, named_imp)
    return(OM)
  }

  .AssignSlot(OM, Imp, 'Imp')
}

#' @rdname Imp
#' @export
TACImp <- function(x) {
  .AccessSlot(x, 'TAC')
}

#' @rdname Imp
#' @export
`TACImp<-` <- function(x, value) {
  .AssignSlot(x, value, 'TAC')
}

#' @rdname Imp
#' @export
Size <- function(x) {
  .AccessSlot(x, 'Size')
}

#' @rdname Imp
#' @export
`Size<-` <- function(x, value) {
  .AssignSlot(x, value, 'Size')
}
