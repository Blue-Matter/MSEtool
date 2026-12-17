# Seed records: `Stock`, `Complex` and `Fleet` of `OM@Misc$Seeds` are lists
# by name of c(Seed, Index), so generated values follow a stock, complex or fleet
# when it changes position. `Seed` is NA (use `OM@Seed`) until the OM is populated.

.RecordSeeds <- function(OM, Seed = NA_real_) {
  Stocks    <- StockNames(OM)
  Complexes <- names(OM@Complexes)
  OM@Misc$Seeds$Stock <- .SeedRecords(OM@Misc$Seeds$Stock, Stocks, Seed)
  OM@Misc$Seeds$Fleet <- .SeedRecords(OM@Misc$Seeds$Fleet, FleetNames(OM), Seed)
  if (length(Complexes)) {
    Old <- OM@Misc$Seeds$Complex
    # a complex of one stock and of the same name follows the stock
    for (nm in setdiff(intersect(Complexes, Stocks), names(Old)))
      if (length(OM@Complexes[[nm]]) == 1 && length(OM@Complexes) == length(Stocks))
        Old[[nm]] <- OM@Misc$Seeds$Stock[[nm]]
    OM@Misc$Seeds$Complex <- .SeedRecords(Old, Complexes, Seed)
  }
  OM
}

# names without a record use their position, or the next index that is not used
.SeedRecords <- function(Records, Names, Seed = NA_real_) {
  Records <- Records[intersect(Names, names(Records))]
  Records <- lapply(Records, \(x) c(Seed = if (is.na(x[['Seed']])) Seed else x[['Seed']], Index = x[['Index']]))
  Used    <- vapply(Records, \(x) x[['Index']], numeric(1))
  for (i in which(!Names %in% names(Records))) {
    Index <- setdiff(c(i, seq_len(length(Names) + length(Used))), Used)[1]
    Used  <- c(Used, Index)
    Records[[Names[i]]] <- c(Seed = Seed, Index = Index)
  }
  Records[Names]
}

.SeedOf <- function(OM, Type, i) {
  Record <- OM@Misc$Seeds[[Type]]
  Record <- if (length(Record) >= i) Record[[i]] else c(Seed = NA_real_, Index = i)
  if (is.na(Record[['Seed']])) Record[['Seed']] <- OM@Seed %||% 101
  as.list(Record)
}

.StockSeed <- function(OM, st) {
  x <- .SeedOf(OM, 'Stock', st)
  paste(x$Seed, 'Stock', x$Index, sep = '_')
}

.FleetSeed <- function(OM, st, fl)
  paste(.SeedOf(OM, 'Stock', st)$Seed, 'Fleet', .SeedOf(OM, 'Stock', st)$Index,
        .SeedOf(OM, 'Fleet', fl)$Index, sep = '_')

# shared across stocks, so one effort specification gives the same effort for every stock
.FleetEffortSeed <- function(OM, fl)
  .SubSeed(paste(OM@Seed %||% 101, 'Fleet', .SeedOf(OM, 'Fleet', fl)$Index, sep = '_'), 'Effort')

# `Type`: Obs or Imp; surveys follow the fleets
.ComplexFleetSeed <- function(OM, Type, cx, fl) {
  x     <- .SeedOf(OM, 'Complex', cx)
  Fleet <- if (fl <= nFleet(OM)) .SeedOf(OM, 'Fleet', fl)$Index else fl
  paste(x$Seed, Type, x$Index, Fleet, sep = '_')
}

# seed of the data generated for complex `cx`; the first has no index
.ComplexDataSeed <- function(OM, cx, ...) {
  x <- .SeedOf(OM, 'Complex', cx)
  paste(c(x$Seed, ..., if (x$Index != 1) paste0('Complex', x$Index)), collapse = '_')
}

# Values drawn from a range (e.g. `Linf = c(90, 100)`) are replaced by the draws.
# `Misc$Ranges` keeps the range, so they can be drawn again with another seed.

.RangeSlots <- function(object) {
  Generated <- setdiff(.PopulateDerivableSlots, c('UnfishedDist', 'ProbStaying', 'FracOther', 'RelativeSize', 'SD', 'AC'))
  setdiff(methods::slotNames(object), c(Generated, 'Misc', 'Years', 'Error'))
}

.IsRange <- function(x, slot) {
  if (is.list(x))
    return(any(paste0(names(x), 'SD') %in% names(x)) || any(vapply(x, .IsRange, logical(1), slot = slot)))
  is.numeric(x) && is.null(dim(x)) &&
    (length(x) == 2 || (length(x) == 1 && slot %in% c('Bias', 'Ref', 'qCV')))
}

.RecordRanges <- function(object, Input, slots = .RangeSlots(object)) {
  for (s in slots) {
    In  <- methods::slot(Input, s)
    if (!.IsRange(In, s)) next
    Out <- methods::slot(object, s)
    if (!length(Out) || identical(In, Out)) next
    object@Misc$Ranges[[s]] <- list(Input = In, Value = Out)
  }
  object
}

.DrawsEdited <- function(x, Value) {
  if (!is.list(Value)) return(.ValuesEdited(x, Value))
  any(!names(Value) %in% names(x)) ||
    any(purrr::map_lgl(names(Value), \(nm) .ValuesEdited(x[[nm]], Value[[nm]])))
}

# generated deviations of a subset of simulations, which Populate() keeps
.ResetSubsetDraws <- function(object) {
  Derived <- object@Misc[['Derived']]
  for (s in Filter(\(s) .IsSubsetDraw(object, s), names(Derived)))
    methods::slot(object, s) <- Derived[[s]]$Input
  object
}

# ranges restored in a component, or a list or object that holds components;
# draws edited since population are kept
.RestoreRanges <- function(x) {
  if (is.list(x)) {
    x[] <- lapply(x, .RestoreRanges)
    return(x)
  }
  if (!isS4(x) || inherits(x, 'effort')) return(x)
  attributes(x)$digest <- NULL
  Ranges <- if (methods::.hasSlot(x, 'Misc')) x@Misc[['Ranges']]
  if (methods::.hasSlot(x, 'Misc')) x <- .ResetSubsetDraws(x)
  # so the multipliers of projection efficiency are calculated again
  if (inherits(x, 'catchability'))
    x@Misc$qAdjust <- lapply(x@Misc$qAdjust, \(q) utils::modifyList(q, list(Par = NA)))
  if (!length(Ranges)) {
    for (s in setdiff(methods::slotNames(x), 'Misc')) {
      val <- methods::slot(x, s)
      if (isS4(val) || (is.list(val) && any(vapply(val, isS4, logical(1)))))
        methods::slot(x, s) <- .RestoreRanges(val)
    }
    return(x)
  }
  Derived  <- x@Misc$Derived
  Restored <- Filter(\(s) !.DrawsEdited(methods::slot(x, s), Ranges[[s]]$Value), names(Ranges))
  for (s in Restored)
    methods::slot(x, s) <- Ranges[[s]]$Input
  if ('Pars' %in% Restored && isTRUE(Derived$isRel$Reset))
    x@isRel <- Derived$isRel$Input
  x@Misc$Ranges <- NULL
  x
}
