#' Reorder Stocks and Fleets in an OM
#'
#' Reorders stocks and/or fleets throughout an operating model (OM) object,
#' updating all list elements and array dimension orders recursively across S4
#' slots.
#'
#' @param object An object of class `om`.
#' @param Stocks Optional character vector of all stock names in the desired
#'   order. Must contain exactly the same names as currently in `OM`. If
#'   `NULL`, stock order is unchanged.
#' @param Fleets Optional character vector of all fleet names in the desired
#'   order. Must contain exactly the same names as currently in `OM`. If
#'   `NULL`, fleet order is unchanged.
#'
#' @return The input `om` object with stocks and/or fleets reordered
#'   throughout.
#'
#' @details
#' Reordering is applied recursively: list element names, S4 slot names, and
#' the `Stock` and `Fleet` dimensions of arrays are all reordered wherever a
#' match is found. The full set of names must be provided — partial reordering
#' is not supported.
#'
#' The values generated for each stock and fleet when the OM is populated do
#' not depend on their order.
#'
#' @examples
#' OM <- AddFleet(SingleStockOM, 'DummyFleet')
#' FleetNames(OM)
#' 
#' OM2 <- Reorder(OM, Fleets = rev(FleetNames(OM)))
#' FleetNames(OM2)
#' 
#' @seealso [Rename()]
#' @export
Reorder <- function(object, Stocks=NULL, Fleets=NULL) {
  
  .CheckClass(object, 'om', 'OM')
  object <- UpdateObject(object)
  
  if (!is.null(Stocks))
    object <- .ReorderStock(object, Stocks)
  
  if (!is.null(Fleets))
    object <- .ReorderFleet(object, Fleets)
  
  object
}

.ReorderCheck <- function(provided, current, label) {
  missing  <- setdiff(provided, current)
  extra    <- setdiff(current, provided)
  
  if (length(missing))
    cli::cli_abort(c('x'='{label} names not found in OM: {.val {missing}}'))
  if (length(extra))
    cli::cli_abort(c('x'='All {label} names must be provided. Missing from input: {.val {extra}}'))
}

.ReorderRecursive <- function(object, order, dim_name) {
  
  if (isS4(object)) {
    if (dim_name == 'Fleet' && class(object) %in% c('catchdata', 'effortdata', 'indicesdata', 'compdata'))
      return(.ReorderDataColumns(object, order))
    for (s in slotNames(object)) {
      val <- slot(object, s)
      if (!is.null(val))
        slot(object, s) <- .ReorderRecursive(val, order, dim_name)
    }
    return(object)
  }
  
  if (is.list(object)) {
    if (!length(object))
      return(object)
    if (!is.null(names(object)) && all(order %in% names(object))) {
      # reorder matching elements; preserve any others (e.g. non-stock/fleet slots)
      other <- setdiff(names(object), order)
      object <- object[c(order, other)]
    }
    for (i in seq_along(object)) {
      if (!is.null(object[[i]]))
        object[[i]] <- .ReorderRecursive(object[[i]], order, dim_name)
    }
    return(object)
  }
  
  if (is.array(object)) {
    dnames <- dimnames(object)
    if (dim_name %in% names(dnames)) {
      current  <- dnames[[dim_name]]
      if (any(order %in% current)) {
        order <- order[order %in% current]
        new_order <- c(order, setdiff(current, order))
        object <- abind::asub(object, idx=match(new_order, current), dims=which(names(dnames) == dim_name), drop=FALSE)
        dnames[[dim_name]] <- new_order
        dimnames(object)   <- dnames
      }
    }
    return(object)
  }
  
  if (is.character(object)) {
    if (any(order %in% object)) {
      other  <- setdiff(object, order[order%in% object])
      object <- c(order[order%in% object], other)
    }
  }
  
  object
}

# the columns of a data object, and its slots with one value per column (e.g. Units)
.ReorderDataColumns <- function(object, Fleets) {
  Names <- object@Name %||% colnames(object@Value)
  if (is.null(Names)) return(object)
  ind <- match(.ReorderRecursive(as.character(Names), Fleets, 'Fleet'), Names)
  n   <- length(Names)
  for (s in setdiff(slotNames(object), c('Misc', 'Log'))) {
    val <- slot(object, s)
    if (length(dim(val)) > 1) {
      if (ncol(val) == n) slot(object, s) <- abind::asub(val, ind, 2, drop = FALSE)
    } else if (length(val) == n && (s != 'Classes' || is.list(val))) {
      slot(object, s) <- val[ind]
    }
  }
  object
}

.ReorderStock <- function(object, Stocks) {
  Current <- StockNames(object)
  .ReorderCheck(Stocks, Current, 'Stock')
  object <- .RecordSeeds(object)
  object@Herm <- .NameHermStocks(object@Herm, Current)
  object <- .UpdateSPFrom(object)
  object <- .ReorderRecursive(object, Stocks, "Stock")
  object@Complexes <- purrr::map(object@Complexes, \(x) sort(match(Current[x], Stocks)))
  object
}

.ReorderFleet <- function(object, Fleets) {
  .ReorderCheck(Fleets, FleetNames(object), 'Fleet')
  object <- .RecordSeeds(object)
  .ReorderRecursive(object, Fleets, "Fleet")
}
