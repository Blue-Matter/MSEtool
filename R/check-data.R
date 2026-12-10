# A data object describes one simulation: no Sim dimension, arrays of the documented shape,
# and one value per LifeHistory/Exploitation parameter

.DataSeriesSlots <- c("Landings", "Discards", "Effort", "CPUE", "Survey",
                      "LandingsAtAge", "DiscardsAtAge", "LandingsAtSize", "DiscardsAtSize",
                      "SurveyAtAge", "SurveyAtSize")

# array slots, maximum dimensions, whether the last allowed dimension is Area, and the shape
.DataSeriesShape <- function(Slot) {
  switch(Slot,
    Landings = , Discards = list(Arrays = c("Value", "CV", "Ref", "RefCV"), MaxDim = 3, Area = TRUE,
                                 Shape = "[Year x Fleet] or [Year x Fleet x Area]"),
    Effort = list(Arrays = c("Value", "CV"), MaxDim = 3, Area = TRUE,
                  Shape = "[Year x Fleet] or [Year x Fleet x Area]"),
    CPUE = , Survey = list(Arrays = c("Value", "CV", "RefCV"), MaxDim = 2, Area = FALSE,
                           Shape = "[Year x Index]"),
    SurveyAtAge = , SurveyAtSize = list(Arrays = "Value", MaxDim = 3, Area = FALSE,
                                        Shape = "[Year x Survey x Class]"),
    list(Arrays = "Value", MaxDim = 4, Area = TRUE,
         Shape = "[Year x Fleet x Class] or [Year x Fleet x Class x Area]")
  )
}

.ElementPath <- function(Names, k) {
  if (!is.null(Names) && nzchar(Names[k])) return(paste0("[[\"", Names[k], "\"]]"))
  paste0("[[", k, "]]")
}

.SimDimLength <- function(x) {
  i <- match("Sim", names(dimnames(x)))
  if (is.na(i)) return(0L)
  dim(x)[i]
}

.AbortSimDim <- function(Where) {
  cli::cli_abort(c(
    "x" = "{.code {Where}} has a {.field Sim} dimension.",
    "i" = "A {.cls data} object holds the data of one simulation."
  ), call = NULL)
}

.CheckDataArray <- function(x, Where, Spec) {
  if (is.null(x) || !length(x)) return(invisible(x))
  if (.SimDimLength(x) > 0) .AbortSimDim(Where)
  nDim <- max(length(dim(x)), 1L)
  if (nDim > Spec$MaxDim)
    cli::cli_abort(c(
      "x" = "{.code {Where}} has {nDim} dimensions.",
      "i" = "The dimensions are {.code {Spec$Shape}}. A {.cls data} object holds the data of one simulation."
    ), call = NULL)
  if (Spec$Area && nDim == Spec$MaxDim && !identical(names(dimnames(x))[nDim], "Area"))
    cli::cli_abort(c(
      "x" = "Dimension {nDim} of {.code {Where}} is not named {.val Area}.",
      "i" = "The dimensions are {.code {Spec$Shape}}. A {.cls data} object holds the data of one simulation."
    ), call = NULL)
  invisible(x)
}

.CheckDataSeries <- function(x, Where, Spec) {
  if (!isS4(x)) return(invisible(x))
  for (s in methods::slotNames(x)) {
    v <- methods::slot(x, s)
    if (s %in% Spec$Arrays) {
      .CheckDataArray(v, paste0(Where, "@", s), Spec)
    } else if (is.array(v) && .SimDimLength(v) > 0) {
      .AbortSimDim(paste0(Where, "@", s))
    }
  }
  invisible(x)
}

.CheckDataComponent <- function(x, Where) {
  for (s in methods::slotNames(x)) {
    v <- methods::slot(x, s)
    if (s == "Pars" && is.list(v)) {
      Nms  <- names(v) %||% rep("", length(v))
      Long <- lengths(v) > 1 & !.IsCVPar(Nms)
      if (any(Long))
        cli::cli_abort(c(
          "x" = "{.code {Where}@Pars} entr{?y/ies} {.val {Nms[Long]}} ha{?s/ve} more than one value.",
          "i" = "A {.cls data} object holds the data of one simulation: give one value per parameter."
        ), call = NULL)
    } else if (is.array(v) && .SimDimLength(v) > 1) {
      .AbortSimDim(paste0(Where, "@", s))
    }
  }
  invisible(x)
}

# lifehistorydata / exploitationdata, or (nested) lists of them
.CheckDataBiology <- function(x, Where) {
  if (is.list(x)) {
    for (k in seq_along(x))
      .CheckDataBiology(x[[k]], paste0(Where, .ElementPath(names(x), k)))
    return(invisible(x))
  }
  if (!isS4(x)) return(invisible(x))
  for (comp in setdiff(methods::slotNames(x), "Misc")) {
    obj <- methods::slot(x, comp)
    if (isS4(obj)) .CheckDataComponent(obj, paste0(Where, "@", comp))
  }
  invisible(x)
}

.CheckData <- function(Data, Where = "Data") {
  for (sl in .DataSeriesSlots) {
    x    <- methods::slot(Data, sl)
    Spec <- .DataSeriesShape(sl)
    if (!is.list(x)) {
      .CheckDataSeries(x, paste0(Where, "@", sl), Spec)
      next
    }
    for (k in seq_along(x))
      .CheckDataSeries(x[[k]], paste0(Where, "@", sl, .ElementPath(names(x), k)), Spec)
  }
  .CheckDataBiology(Data@LifeHistory, paste0(Where, "@LifeHistory"))
  .CheckDataBiology(Data@Exploitation, paste0(Where, "@Exploitation"))
  for (sl in c("Reference", "Advice")) {
    x <- methods::slot(Data, sl)
    for (s in methods::slotNames(x)) {
      v <- methods::slot(x, s)
      if (is.array(v) && .SimDimLength(v) > 0) .AbortSimDim(paste0(Where, "@", sl, "@", s))
    }
  }
  invisible(Data)
}
