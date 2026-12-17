# Area-resolved data: catchdata/effortdata [Year x Fleet x Area], compdata [Year x Fleet x Class x Area]

.DataAreaSlots <- c("Effort", "Landings", "Discards", "LandingsAtAge", "DiscardsAtAge",
                    "LandingsAtSize", "DiscardsAtSize", "SurveyAtAge", "SurveyAtSize")

.ArrayHasArea <- function(x) !is.null(x) && "Area" %in% names(dimnames(x))

# TRUE if the object, or any element of a stock-specific slot, holds values by area
.HasDataArea <- function(x) {
  if (is.list(x)) return(any(vapply(x, .HasDataArea, logical(1))))
  .ArrayHasArea(x@Value)
}

.DataHasArea <- function(Data) {
  any(vapply(.DataAreaSlots, \(sl) methods::.hasSlot(Data, sl) && .HasDataArea(slot(Data, sl)),
             logical(1)))
}

.AreaArraySlots <- function(x) intersect(c("Value", "CV", "Ref", "RefCV"), methods::slotNames(x))

# `x` at area `a` without the Area dimension; a one-dimensional result is a vector named by its dimnames
.ArrayAreaSlice <- function(x, a) {
  if (!.ArrayHasArea(x)) return(x)
  Out <- DropDimension(abind::asub(x, a, match("Area", names(dimnames(x))), drop = FALSE),
                       "Area", warn = FALSE)
  if (length(dim(Out)) == 1) Out <- stats::setNames(as.vector(Out), dimnames(Out)[[1]])
  Out
}

.DataAreaSlice <- function(x, a) {
  if (is.list(x)) return(lapply(x, .DataAreaSlice, a = a))
  for (sl in .AreaArraySlots(x)) slot(x, sl) <- .ArrayAreaSlice(slot(x, sl), a)
  x
}

# list of arrays (NULL entries filled with NA) bound along a trailing Area dimension named by `names(x)`
.BindAreaArrays <- function(x) {
  Given <- !vapply(x, is.null, logical(1))
  if (!any(Given)) return(NULL)
  Template <- x[[which(Given)[1]]]
  x[!Given] <- list(Template * NA)
  List2Array(x, "Area")
}

# objects of one slot element, a list named by area, as one object with a trailing Area dimension
.BindDataAreas <- function(x) {
  Out <- x[[1]]
  for (sl in .AreaArraySlots(Out))
    slot(Out, sl) <- .BindAreaArrays(lapply(x, slot, sl))
  Out
}

# `x` [... x Area] summed over areas; NA where every area is NA
.SumArrayArea <- function(x, CV = NULL) {
  d    <- dim(x)
  nA   <- d[length(d)]
  Keep <- d[-length(d)]
  dn   <- dimnames(x)[-length(d)]
  Flat <- \(a) matrix(a, ncol = nA)
  Out  <- if (is.null(CV)) .SumOrNA(Flat(x)) else .SumCV(Flat(x), Flat(CV))
  array(Out, Keep, dn)
}

# catch, effort or composition object with values summed over areas
.SumDataArea <- function(x) {
  if (is.list(x)) return(lapply(x, .SumDataArea))
  if (!.HasDataArea(x)) return(x)
  if (methods::.hasSlot(x, "CV") && .ArrayHasArea(x@CV))
    x@CV <- .SumArrayArea(x@Value, x@CV)
  if (methods::.hasSlot(x, "Ref") && .ArrayHasArea(x@Ref)) {
    if (.ArrayHasArea(x@RefCV)) x@RefCV <- .SumArrayArea(x@Ref, x@RefCV)
    x@Ref <- .SumArrayArea(x@Ref)
  }
  x@Value <- .SumArrayArea(x@Value)
  x
}

# data object with every area-resolved slot summed over areas
.SumDataAreas <- function(Data) {
  if (!.DataHasArea(Data)) return(Data)
  for (sl in .DataAreaSlots)
    if (methods::.hasSlot(Data, sl)) slot(Data, sl) <- .SumDataArea(slot(Data, sl))
  Data
}

# Data passed to an MP: summed over areas unless the MP has attribute `ByArea = TRUE`
.MPDataAreas <- function(Data, MPfunction) {
  if (isTRUE(attr(MPfunction, "ByArea"))) return(Data)
  .SumDataAreas(Data)
}

# Area-resolved obs: catchobs/effortobs Bias, CV [Sim x Area], Error [Sim x Year x Area];
# compobs SampleSize, ESS, Theta [Sim x Year x Area], Shift [Sim x Year x Bin x Area]

.IsByAreaObs <- function(x) methods::.hasSlot(x, "ByArea") && isTRUE(x@ByArea)

.ObsAreaArraySlots <- function(x)
  intersect(c("CV", "Bias", "Error", "Ref", "SampleSize", "ESS", "Theta", "Shift"), methods::slotNames(x))

# obs object of area `a`: arrays without the Area dimension, `Misc` of that area
.ObsAreaSlice <- function(x, a) {
  if (is.list(x)) return(lapply(x, .ObsAreaSlice, a = a))
  if (!.IsByAreaObs(x)) return(x)
  for (sl in .ObsAreaArraySlots(x)) slot(x, sl) <- .ArrayAreaSlice(slot(x, sl), a)
  x@Misc <- x@Misc$Area[[a]] %||% x@Misc[setdiff(names(x@Misc), "Area")]
  x@ByArea <- FALSE
  x
}

# obs objects, a list named by area, as one area-resolved obs object
.BindObsAreas <- function(x) {
  Out <- x[[1]]
  for (sl in .ObsAreaArraySlots(Out))
    slot(Out, sl) <- .BindAreaArrays(lapply(x, slot, sl))
  Out@Years  <- sort(unique(unlist(lapply(x, slot, "Years"))))
  Out@Misc   <- list(Area = lapply(x, slot, "Misc"))
  Out@ByArea <- TRUE
  Out
}

# `Hist` (or Proj) restricted to area `a`: catch-at-age and at-size, catch biomass and effort of that area
.HistAreaView <- function(Hist, a) {
  KeepArea <- \(arr) if (is.null(arr)) arr else abind::asub(arr, a, match("Area", names(dimnames(arr))), drop = FALSE)
  Share <- .CatchAreaShare(Hist, a)
  for (sl in c("Landings", "Discards"))
    slot(Hist, sl) <- ArrayMultiply(Share[[sl]], slot(Hist, sl))
  for (sl in c("InteractAtAge", "LandingsAtAge", "DiscardsAtAge"))
    slot(Hist, sl) <- lapply(slot(Hist, sl), KeepArea)
  for (sl in c("LandingsAtSize", "DiscardsAtSize"))
    slot(Hist, sl) <- lapply(slot(Hist, sl), \(Fleets) lapply(Fleets, KeepArea))
  Dist <- abind::asub(Hist@Distribution, a, match("Area", names(dimnames(Hist@Distribution))), drop = FALSE)
  Hist@Effort <- ArrayMultiply(Hist@Effort, DropDimension(Dist, "Area", warn = FALSE))
  Hist
}

# share of each fleet's landed and discarded biomass taken in area `a` [Sim x Stock x Year x Fleet];
# the area weighting of inst/include/calc_catch.h
.CatchAreaShare <- function(Hist, a) {
  dn    <- c(list(Sim = dimnames(Hist@LandingsAtAge[[1]])$Sim), dimnames(Hist@Landings)[-1])
  Zero  <- array(0, lengths(dn), dn)
  Share <- list(Landings = Zero, Discards = Zero)
  for (st in seq_along(Hist@LandingsAtAge)) {
    LAA <- Hist@LandingsAtAge[[st]]
    if (is.null(LAA)) next
    Years <- dimnames(LAA)$Year
    for (fl in seq_len(dim(LAA)[4])) {
      Fleet <- Hist@OM@Fleet[[st]][[fl]]
      WRet  <- AddDimension(.ArraySubsetYear(Fleet@WeightFleetRetained, Years), "Area")
      WSel  <- AddDimension(.ArraySubsetYear(Fleet@WeightFleetSelected, Years), "Area")
      L <- abind::adrop(LAA[, , , fl, , drop = FALSE], 4)
      I <- abind::adrop(Hist@InteractAtAge[[st]][, , , fl, , drop = FALSE], 4)
      D <- abind::adrop(Hist@DiscardsAtAge[[st]][, , , fl, , drop = FALSE], 4)
      LW <- ArrayMultiply(L, WRet)
      Disc <- I - L
      DW <- ArrayDivide(ArrayMultiply(ArraySubtract(ArrayMultiply(I, WSel), LW), D), Disc)
      DW[Disc <= 1e-12] <- 0
      for (sl in c("Landings", "Discards")) {
        ByArea <- apply(if (sl == "Landings") LW else DW, c("Sim", "Year", "Area"), sum)
        Share[[sl]][, st, , fl] <- ArrayDivide(ByArea[, , a], apply(ByArea, c("Sim", "Year"), sum))
      }
    }
  }
  Share
}

# OM@Data: an extra trailing dimension of a catch, effort or fleet composition slot is the
# Area dimension, one entry per OM area; CV and Ref follow the shape of Value
.ProcessDataAreas <- function(OM) {
  if (is.null(OM@Data)) return(OM)
  nA <- nArea(OM)
  for (i in seq_along(OM@Data)) {
    Data <- OM@Data[[i]]
    if (!isS4(Data) || i > length(OM@Complexes)) next
    Complex <- names(OM@Complexes)[i]
    for (sl in .DataAreaSlots) {
      x <- slot(Data, sl)
      Els <- .SlotElements(x, Complex)
      for (el in names(Els)) {
        Where <- paste0("OM@Data[[", i, "]]@", sl, if (is.list(x)) paste0("[[\"", el, "\"]]"))
        Els[[el]] <- .ResolveDataArea(Els[[el]], nA, if (sl %in% c("Effort", "Landings", "Discards")) 2 else 3,
                                      startsWith(sl, "Survey"), Where)
      }
      Given <- Filter(\(o) !EmptyObject(o), Els)
      if (length(unique(vapply(Given, .HasDataArea, logical(1)))) > 1)
        cli::cli_abort(c(
          "x" = "The elements of {.code OM@Data[[{i}]]@{sl}} are not all held by area.",
          "i" = "Give every element of a slot a trailing {.code Area} dimension, or none."
        ), call = NULL)
      slot(Data, sl) <- if (is.list(x)) Els else Els[[1]]
    }
    OM@Data[[i]] <- Data
  }
  OM
}

.ResolveDataArea <- function(obj, nA, Base, IsSurvey, Where) {
  Value <- obj@Value
  Rank  <- length(dim(Value))
  if (is.null(Value) || Rank <= Base) return(obj)
  if (Rank > Base + 1)
    cli::cli_abort(c(
      "x" = "{.code {Where}@Value} has {Rank} dimensions.",
      "i" = "Expected {Base} dimensions, or {Base + 1} with a trailing {.code Area} dimension."
    ), call = NULL)
  if (IsSurvey)
    cli::cli_abort(c(
      "x" = "{.code {Where}} has an {.code Area} dimension.",
      "i" = "Survey compositions are not held by area: a survey of one area is its own survey, restricted with {.code Areas} in its {.fn IndicesObs}."
    ), call = NULL)
  if (dim(Value)[Rank] != nA)
    cli::cli_abort(c(
      "x" = "{.code {Where}@Value} has {dim(Value)[Rank]} area{?s} but the operating model has {nA}.",
      "i" = "The trailing {.code Area} dimension has one entry per operating model area."
    ), call = NULL)
  Areas <- as.character(seq_len(nA))
  Given <- dimnames(Value)[[Rank]]
  if (!is.null(Given) && !identical(as.character(Given), Areas))
    cli::cli_abort(c(
      "x" = "{.code {Where}@Value} has area names {.val {Given}}.",
      "i" = "Areas are numbered as in the operating model: {.val {Areas}}."
    ), call = NULL)
  for (sl in .AreaArraySlots(obj)) {
    arr <- slot(obj, sl)
    if (is.null(arr) || length(dim(arr)) != Rank) next
    if (sl == "CV" && !identical(dim(arr), dim(Value)))
      cli::cli_abort("{.code {Where}@CV} must have the dimensions of {.code {Where}@Value}: {.val {dim(Value)}}.", call = NULL)
    if (dim(arr)[Rank] != nA)
      cli::cli_abort("{.code {Where}@{sl}} has {dim(arr)[Rank]} area{?s} but the operating model has {nA}.", call = NULL)
    dn <- dimnames(arr) %||% vector("list", Rank)
    dnn <- names(dn) %||% rep("", Rank)
    dnn[Rank] <- "Area"
    dn[[Rank]] <- Areas
    names(dn) <- dnn
    dimnames(arr) <- dn
    slot(obj, sl) <- arr
  }
  obj
}

# ByArea of the catch, effort and fleet composition obs of a complex agrees across the fleets and
# stock elements of each slot
.CheckObsByArea <- function(ObsList, Complex, Where) {
  for (sl in c("Effort", "Landings", "Discards", "LandingsAtAge", "DiscardsAtAge",
               "LandingsAtSize", "DiscardsAtSize", "SurveyAtAge", "SurveyAtSize")) {
    Flags <- list()
    for (nm in names(ObsList)) {
      for (el in names(.SlotElements(slot(ObsList[[nm]], sl), Complex))) {
        o <- .SlotElements(slot(ObsList[[nm]], sl), Complex)[[el]]
        if (is.null(o) || isNewObject(o)) next
        if (startsWith(sl, "Survey") && .IsByAreaObs(o))
          cli::cli_abort(c(
            "x" = "{.code {Where}[[\"{nm}\"]]@{sl}} has {.code ByArea = TRUE}.",
            "i" = "Survey compositions are not simulated by area: a survey of one area is its own survey, restricted with {.code Areas} in its {.fn IndicesObs}."
          ), call = NULL)
        Flags <- c(Flags, stats::setNames(.IsByAreaObs(o), paste(nm, el)))
      }
    }
    if (length(unique(unlist(Flags))) > 1)
      cli::cli_abort(c(
        "x" = "{.code ByArea} of the {.field {sl}} observation objects of complex {.val {Complex}} differs between {.val {names(Flags)}}.",
        "i" = "The data of all fleets and stocks in one slot are either by area or not: set the same {.code ByArea} for every one."
      ), call = NULL)
  }
  invisible(TRUE)
}

# catch and effort obs with ByArea: Error [Sim x Year x Area]; area 1 keeps the populated
# errors, other areas are drawn with named keys so the draws of other obs are unchanged
.PopulateObsAreas <- function(Obs, nA, Complex) {
  for (sl in c("Effort", "Landings", "Discards")) {
    x <- slot(Obs, sl)
    Els <- .SlotElements(x, Complex)
    for (el in names(Els)) {
      o <- Els[[el]]
      if (!.IsByAreaObs(o) || is.null(o@Error) || .ArrayHasArea(o@Error)) next
      User <- .UserSupplied(o, "Error") || is.null(o@CV)
      ByArea <- lapply(seq_len(nA), \(a) {
        if (a == 1 || User) return(o@Error)
        CV <- .SimValues(o@CV, nrow(o@Error))
        Key <- .SubSeed(.RNGContext$Seed, paste(sl, el, "Area", a, sep = "_"))
        array(.SimDraws(\(i, n) stats::rlnorm(n, mconv(1, CV[i]), sdconv(1, CV[i])),
                        nrow(o@Error), ncol(o@Error), Key = Key),
              dim(o@Error), dimnames(o@Error))
      })
      o@Error <- List2Array(stats::setNames(ByArea, seq_len(nA)), "Area")
      Els[[el]] <- .RecordFilled(o)
    }
    slot(Obs, sl) <- if (is.list(x)) Els else Els[[1]]
  }
  Obs
}

# Wrappers: an area-resolved slot is generated or conditioned area by area with the
# per-object functions, on area views of Hist (or Proj), and the results are bound by area

.ObsSlotByArea <- function(x) {
  if (is.list(x)) return(any(vapply(x, .IsByAreaObs, logical(1))))
  .IsByAreaObs(x)
}

# TRUE if any catch, effort or composition obs of the OM generates data by area
.AnyObsByArea <- function(OM) {
  any(vapply(unlist(OM@Obs, recursive = FALSE), \(o)
    any(vapply(.DataAreaSlots, \(sl) .ObsSlotByArea(slot(o, sl)), logical(1))), logical(1)))
}

# TRUE if obs slot `type` of complex `i` generates data by area
.TypeObsByArea <- function(OM, i, type)
  any(vapply(OM@Obs[[i]], \(o) .ObsSlotByArea(slot(o, type)), logical(1)))

.HistAreaViews <- function(Hist) {
  Areas <- seq_len(nArea(Hist))
  stats::setNames(lapply(Areas, \(a) .HistAreaView(Hist, a)), Areas)
}

# area view `View` with the OM, data and log of `Hist`, and slot `type` of complex `i` at area `a`
.AreaObsView <- function(View, Hist, i, type, a) {
  View@OM   <- Hist@OM
  View@Log  <- Hist@Log
  View@Data <- Hist@Data
  for (nm in names(View@OM@Obs[[i]]))
    slot(View@OM@Obs[[i]][[nm]], type) <- .ObsAreaSlice(slot(View@OM@Obs[[i]][[nm]], type), a)
  if (length(View@OM@Data) >= i && isS4(View@OM@Data[[i]]))
    slot(View@OM@Data[[i]], type) <- .DataAreaSlice(slot(View@OM@Data[[i]], type), a)
  for (x in seq_along(View@Data))
    if (length(View@Data[[x]]) >= i && isS4(View@Data[[x]][[i]]))
      slot(View@Data[[x]][[i]], type) <- .DataAreaSlice(slot(View@Data[[x]][[i]], type), a)
  View
}

# a slot (one object or a list of elements) of each area, a list named by area, bound by area
.BindSlotAreas <- function(x) {
  Lists <- vapply(x, is.list, logical(1))
  if (!any(Lists)) return(.BindFilled(x, .BindDataAreas))
  Names <- unique(unlist(lapply(x[Lists], names)))
  stats::setNames(lapply(Names, \(el) .BindFilled(lapply(x, \(s) if (is.list(s)) s[[el]] else s), .BindDataAreas)),
                  Names)
}

# `Bind` applied to a list named by area with NULL entries replaced by empty objects
.BindFilled <- function(x, Bind) {
  Template <- x[!vapply(x, is.null, logical(1))][[1]]
  x[vapply(x, is.null, logical(1))] <- list(methods::new(class(Template)[1]))
  if (EmptyObject(x[[1]])) x <- c(list(Template), x[-1])
  Bind(x)
}

.BindObsSlot <- function(x) {
  if (all(vapply(x, \(o) !is.list(o) && isNewObject(o), logical(1)))) return(x[[1]])
  Lists <- vapply(x, is.list, logical(1))
  if (!any(Lists)) return(.BindFilled(x, .BindObsAreas))
  Names <- unique(unlist(lapply(x[Lists], names)))
  stats::setNames(lapply(Names, \(el) .BindFilled(lapply(x, \(o) if (is.list(o)) o[[el]] else o), .BindObsAreas)),
                  Names)
}

# historical data of slot `type` of complex `i`: `Generate(H)` for each area when its obs are by
# area and there are no real data `Real`
.GenHistByArea <- function(Hist, AreaViews, i, type, Real, Generate, Key = NULL) {
  if (is.null(AreaViews) || !.EmptySlot(Real) || !.TypeObsByArea(Hist@OM, i, type)) return(Generate(Hist))
  Out <- lapply(seq_along(AreaViews), \(a) {
    View <- .AreaObsView(AreaViews[[a]], Hist, i, type, a)
    if (is.null(Key)) return(Generate(View))
    .WithSeedKey(paste(Key, "Area", a, sep = "_"), Generate(View))
  })
  .BindSlotAreas(stats::setNames(Out, names(AreaViews)))
}

# projection data of slot `type` of complex `i`, a list by simulation: `Generate(P, Area)` for
# each area when the data of simulation 1 are by area
.GenProjByArea <- function(Proj, AreaViews, i, type, Generate) {
  if (is.null(AreaViews) || !.HasDataArea(slot(Proj@Data[[1]][[i]], type)))
    return(Generate(Proj, NULL))
  ByArea <- lapply(seq_along(AreaViews), \(a)
    Generate(.AreaObsView(AreaViews[[a]], Proj, i, type, a), a))
  lapply(seq_along(ByArea[[1]]), \(x)
    .BindSlotAreas(stats::setNames(lapply(ByArea, `[[`, x), names(AreaViews))))
}

# `Condition(H, D)` for each area when slot `type` of `FisheryData` is by area; the obs of
# slot `type` of complex `i` are bound by area. Draws are keyed by area.
.ConditionByArea <- function(Hist, FisheryData, i, type, Condition, Label) {
  if (!.HasDataArea(slot(FisheryData, type))) {
    Hist <- Condition(Hist, FisheryData)
    if (.EmptySlot(slot(FisheryData, type))) return(Hist)
    # real data not by area: ByArea obs follow the data
    for (nm in names(Hist@OM@Obs[[i]]))
      slot(Hist@OM@Obs[[i]][[nm]], type) <- .ObsAreaSlice(slot(Hist@OM@Obs[[i]][[nm]], type), 1)
    return(Hist)
  }
  Views <- .HistAreaViews(Hist)
  Seed  <- .RNGContext$Seed
  CondArea <- function(View, D, a) {
    .SetSeed(paste(Seed, "Area", type, Label, a, sep = "_"))
    Condition(View, D)
  }
  Results <- list()
  for (a in seq_along(Views)) {
    D <- FisheryData
    slot(D, type) <- .DataAreaSlice(slot(D, type), a)
    Results[[a]] <- CondArea(.AreaObsView(Views[[a]], Hist, i, type, a), D, a)
    Hist@Log <- Results[[a]]@Log
  }
  for (nm in names(Hist@OM@Obs[[i]]))
    slot(Hist@OM@Obs[[i]][[nm]], type) <- .BindObsSlot(lapply(Results, \(H) slot(H@OM@Obs[[i]][[nm]], type)))
  Hist
}

# stock-specific elements combined with `Combine` area by area when every element is by area,
# otherwise after summing areas
.CombineElementsByArea <- function(x, Combine) {
  Els <- x[!vapply(x, EmptyObject, logical(1))]
  if (!all(vapply(Els, .HasDataArea, logical(1)))) return(Combine(.SumDataArea(x)))
  Areas <- dimnames(Els[[1]]@Value)$Area
  .BindDataAreas(stats::setNames(lapply(Areas, \(a) Combine(.DataAreaSlice(x, a))), Areas))
}

# data frame of a composition object with an Area column when it is by area and `byArea`,
# otherwise summed over areas
.CompDataToDFByArea <- function(compdata, slot_name, byFleet, byArea) {
  if (!.HasDataArea(compdata)) return(.CompDataToDF(compdata, slot_name, byFleet))
  if (!byArea) return(.CompDataToDF(.SumDataArea(compdata), slot_name, byFleet))
  Areas <- dimnames(compdata@Value)$Area
  lapply(Areas, \(a) .CompDataToDF(.DataAreaSlice(compdata, a), slot_name, byFleet) |>
           dplyr::mutate(Area = a)) |>
    dplyr::bind_rows()
}

.CatchDataByArea <- function(x, byArea) if (byArea) x else .SumDataArea(x)

# slot `Orig` rebuilt from its per-area results `Slots` (a list by area): elements that were by
# area are bound by area, the others are taken from area 1
.RebindAreaSlot <- function(Orig, Slots) {
  names(Slots) <- seq_along(Slots)
  if (!is.list(Orig)) return(.BindDataAreas(Slots))
  Out <- Slots[[1]]
  for (el in seq_along(Orig))
    if (.HasDataArea(Orig[[el]])) Out[[el]] <- .BindDataAreas(lapply(Slots, `[[`, el))
  Out
}

# `Apply(D)` on a data object, area by area for the slots `types` held by area
.ApplyDataByArea <- function(Data, types, Apply) {
  types <- types[vapply(types, \(sl) .HasDataArea(slot(Data, sl)), logical(1))]
  if (!length(types)) return(Apply(Data))
  ByArea <- lapply(seq_len(max(vapply(types, \(sl) .DataAreaCount(slot(Data, sl)), numeric(1)))), \(a) {
    for (sl in types) slot(Data, sl) <- .DataAreaSlice(slot(Data, sl), a)
    Apply(Data)
  })
  Out <- ByArea[[1]]
  for (sl in types) slot(Out, sl) <- .RebindAreaSlot(slot(Data, sl), lapply(ByArea, slot, sl))
  Out
}

# `Apply(O, a)` on an operating model, area by area for the data slots `types` held by area;
# the log and messages of area 1 are kept
.ApplyOMDataByArea <- function(OM, types, Apply) {
  Has <- lapply(OM@Data, \(D) if (isS4(D)) types[vapply(types, \(sl) .HasDataArea(slot(D, sl)), logical(1))])
  if (!length(unlist(Has))) return(Apply(OM, 1))
  ByArea <- lapply(seq_len(nArea(OM)), \(a) {
    O <- OM
    for (st in seq_along(Has))
      for (sl in Has[[st]]) slot(O@Data[[st]], sl) <- .DataAreaSlice(slot(O@Data[[st]], sl), a)
    Apply(O, a)
  })
  Out <- ByArea[[1]]
  for (st in seq_along(Has))
    for (sl in Has[[st]])
      slot(Out@Data[[st]], sl) <- .RebindAreaSlot(slot(OM@Data[[st]], sl), lapply(ByArea, \(O) slot(O@Data[[st]], sl)))
  Out
}

.DataAreaCount <- function(x) {
  if (is.list(x)) return(max(vapply(x, .DataAreaCount, numeric(1))))
  if (!.ArrayHasArea(x@Value)) return(0)
  utils::tail(dim(x@Value), 1)
}

# elements (slot, element) of an obs object that are by area with Area-dimension arrays
.ObsAreaElements <- function(Obs) {
  Out <- list()
  for (sl in .DataAreaSlots) {
    x <- slot(Obs, sl)
    Els <- if (is.list(x)) x else list(x)
    for (el in seq_along(Els)) {
      o <- Els[[el]]
      if (.IsByAreaObs(o) && any(vapply(.ObsAreaArraySlots(o), \(s) .ArrayHasArea(slot(o, s)), logical(1))))
        Out[[length(Out) + 1]] <- list(Slot = sl, El = if (is.list(x)) el)
    }
  }
  Out
}

.ObsElement <- function(Obs, E) if (is.null(E$El)) slot(Obs, E$Slot) else slot(Obs, E$Slot)[[E$El]]

`.ObsElement<-` <- function(Obs, E, value) {
  if (is.null(E$El)) slot(Obs, E$Slot) <- value else slot(Obs, E$Slot)[[E$El]] <- value
  Obs
}

# `Populate(Obs)` for an obs object with conditioned area-resolved elements: each area is populated
# on its slice and those elements are bound by area; areas after the first draw from keys named by area
.PopulateObsByArea <- function(Obs, nA, Populate) {
  Els <- .ObsAreaElements(Obs)
  if (!length(Els)) return(Populate(Obs))
  Seed <- .RNGContext$Seed
  PopArea <- function(a) {
    if (a > 1) .SetSeed(paste(Seed, "Area", a, sep = "_"))
    O <- Obs
    for (E in Els) .ObsElement(O, E) <- .ObsAreaSlice(.ObsElement(O, E), a)
    Populate(O)
  }
  ByArea <- lapply(seq_len(nA), PopArea)
  Out <- ByArea[[1]]
  for (E in Els)
    .ObsElement(Out, E) <- .BindObsAreas(stats::setNames(lapply(ByArea, .ObsElement, E = E), seq_len(nA)))
  Out
}

# catch, effort or composition object with each fleet and area as its own fleet, named
# "<fleet> (Area <a>)", for plotting
.FlattenDataArea <- function(x) {
  if (is.list(x)) return(lapply(x, .FlattenDataArea))
  if (!.HasDataArea(x)) return(x)
  dn    <- dimnames(x@Value)
  Areas <- dn$Area
  nA    <- length(Areas)
  Fleets <- dn[[2]]
  Names  <- paste0(rep(Fleets, each = nA), " (Area ", rep(Areas, length(Fleets)), ")")
  Flatten <- function(arr) {
    if (!.ArrayHasArea(arr)) return(arr)
    d   <- dim(arr)
    adn <- dimnames(arr)
    R   <- length(d)
    Out <- aperm(arr, c(1, R, seq(2, R - 1)))
    Newdn <- c(adn[1], list(Names), adn[-c(1, 2, R)])
    names(Newdn)[2] <- names(adn)[2]
    array(Out, c(d[1], d[2] * nA, d[-c(1, 2, R)]), Newdn)
  }
  for (sl in .AreaArraySlots(x)) slot(x, sl) <- Flatten(slot(x, sl))
  x@Name <- Names
  if (length(x@Units) == length(Fleets)) x@Units <- rep(x@Units, each = nA)
  if (methods::.hasSlot(x, "Classes") && is.list(x@Classes))
    x@Classes <- stats::setNames(rep(x@Classes, each = nA), Names)
  if (methods::.hasSlot(x, "Joint")) x@Joint <- logical(0)
  x
}

.FlattenDataAreas <- function(Data) {
  if (!.DataHasArea(Data)) return(Data)
  for (sl in .DataAreaSlots)
    if (methods::.hasSlot(Data, sl)) slot(Data, sl) <- .FlattenDataArea(slot(Data, sl))
  Data
}

# operating model with the data and obs of every area-resolved slot at area `a`
.OMAreaSlice <- function(OM, a) {
  for (i in seq_along(OM@Obs))
    for (nm in names(OM@Obs[[i]]))
      for (sl in .DataAreaSlots)
        slot(OM@Obs[[i]][[nm]], sl) <- .ObsAreaSlice(slot(OM@Obs[[i]][[nm]], sl), a)
  OM@Data <- lapply(OM@Data, \(D) if (isS4(D)) .DataAreaSliceAll(D, a) else D)
  OM
}

.DataAreaSliceAll <- function(Data, a) {
  for (sl in .DataAreaSlots)
    if (methods::.hasSlot(Data, sl)) slot(Data, sl) <- .DataAreaSlice(slot(Data, sl), a)
  Data
}

# simulated data, a list by simulation and complex, at area `a`
.SimDataAreaSlice <- function(x, a)
  lapply(x, \(Sim) lapply(Sim, \(D) if (isS4(D)) .DataAreaSliceAll(D, a) else D))

# conditioning objects (`.CondObjects()`) restricted to area `a`; unchanged when `a` is NA
.CondAreaView <- function(Cond, a) {
  if (is.na(a)) return(Cond)
  H <- .HistAreaView(Cond$Hist, a)
  H@OM   <- .OMAreaSlice(H@OM, a)
  H@Data <- .SimDataAreaSlice(H@Data, a)
  Out <- list(Hist = H, MSE = NULL)
  if (!is.null(Cond$MSE)) {
    M <- Cond$MSE
    M@OM  <- .OMAreaSlice(M@OM, a)
    M@PPD <- lapply(M@PPD, .SimDataAreaSlice, a = a)
    Out$MSE  <- M
    Out$Proj <- lapply(.CondProjObjects(Cond$MSE), .CondAreaProj, OM = M@OM, a = a)
  }
  Out
}

.CondAreaProj <- function(P, OM, a) {
  P <- .HistAreaView(P, a)
  P@OM <- OM
  P
}
