#' Import BAM Assessment Data into an Operating Model
#'
#' Populates the `Data` and `Obs` slots of an [om-class] object with observed
#' time-series data extracted from a BAM stock assessment. Landings, discards,
#' fleet CPUE indices, and independent survey indices are imported and stored in
#' the appropriate [data-class] sub-objects. Survey selectivity schedules are
#' stored in the corresponding [obs-class] objects so that the data object holds
#' the observed values and the obs object records how those data were generated.
#'
#' @param OM An [om-class] object. 
#' @param BAMdata A named list returned by [GetBAMOutput()] or directly
#' from the `bamExtras` pacakge.

#' @param SurveyNames A character vector of user-facing names for the indices
#'   in `BAMdata` that do not match a fleet (i.e. `U.*` columns not matched to
#'   any fleet name, excluding discard indices). Must have the same length as
#'   the number of such indices. If `NULL`, names are derived from the BAM
#'   column names directly.
#' @param UnitsLandings Optional named character vector or list mapping fleet
#'   names to unit strings. Names must be a subset of [FleetNames()]. Supported
#'   unit strings:
#'   - `"1000 lb"`: converts from thousands of pounds to kg.
#'   - `"1000 n"`: multiplies by 1,000 (numbers in thousands).
#'   Fleets not named here (all fleets if `NULL`) have their units detected
#'   from `BAMdata` - see *Unit conversion*.
#' @param UnitsDiscards A named character vector or list following the same
#'   convention as `UnitsLandings`, applied to discard columns (`D.*`). When
#'   `DiscFleets` is supplied, names here must be the final (retained-fleet)
#'   names it maps to, not the raw BAM discard stub - see `DiscFleets`.
#' @param DiscFleets A named character vector mapping final fleet names (i.e.
#'   names appearing in [FleetNames()]) to raw BAM discard column stubs, in
#'   the form `FinalName = "F.RawStub.D"` (the middle component, `"RawStub"`,
#'   is extracted and matched against detected `D.*` columns). Used when a
#'   BAM assessment's discard columns use a different fleet code than the
#'   corresponding retained fleet (e.g. a discard-only code distinct from the
#'   landings code) - matching raw discard columns are remapped to their
#'   final fleet name before import, so `UnitsDiscards` and the resulting
#'   `@Discards` data are keyed by final fleet names throughout, consistently
#'   with `@Landings`. If `NULL` (default), discard columns are matched
#'   directly against [FleetNames()] with no remapping.
#'
#' @return The `OM` object with two slots updated:
#'   - `OM@Data[[1]]`: a [data-class] object containing:
#'     - `@CPUE`: an [indicesdata-class] object with the fishery CPUE
#'       indices and CVs.
#'     - `@Survey`: an [indicesdata-class] object with the survey indices
#'       and CVs.
#'     - `@Landings`: a [catchdata-class] object with landings by fleet,
#'       converted to metric units where specified.
#'     - `@Discards`: a [catchdata-class] object with discards by fleet,
#'       converted to metric units where specified.
#'   - `OM@Obs[[1]]`: the selectivity-at-age of each index, with a named
#'     [obs-class] entry added for each index that does not match a fleet.
#'
#' @details
#' 
#' ## Indices
#' The `U.*` columns of `BAMdata$t.series` that match [FleetNames()] are stored
#' in `@CPUE`, together with other fishery indices: those with a BAM name
#' starting with `c` (commercial) or `r` (recreational), e.g., a headboat index
#' `rHB` in a model with no headboat fleet. All other indices are stored in
#' `@Survey`. Discard indices (names containing `.D.`) are not imported.
#'
#' The units (biomass, number, or recruitment) and selectivity of each index are
#' those that reproduce the predicted index (`U.*.pr`) from the mid-year
#' numbers-at-age in `BAMdata`. If the predicted index is not reproduced, the
#' selectivity with the name of the index is used, or full selection of all age
#' classes if there is none, with a warning.
#'
#' The index of a fleet has the selectivity of the landings in BAM, which does
#' not include discards and does not change in the projections if an MP changes
#' the selectivity of the fleet. Set it to `NULL` with [IndexSelectivity()] to use
#' the selectivity and retention of the fleet in the OM. The index of a fleet in
#' weight uses the weight-at-age of the landings (see "Selectivity and Weight
#' Notes" in [IndicesObs()]).
#'
#' ## Unit conversion
#' Conversion is applied fleet-by-fleet. Units given in `UnitsLandings` and
#' `UnitsDiscards` are used as supplied. For all other fleets, the units are
#' detected from `BAMdata$LD.pr.tseries`: the fleet's predicted series
#' (`L.<fleet>.pr` or `D.<fleet>.pr` in `BAMdata$t.series`) is matched against
#' the predictions in thousands of pounds (`.klb`, `.gutklb`; `"1000 lb"`) and
#' thousands of fish (`.knum`; `"1000 n"`). If no match is found, the units
#' are taken from `BAMdata$info$units.landings` or
#' `BAMdata$info$units.discards`, with a warning. For discards, any raw BAM
#' column stub named in `DiscFleets` is remapped to its final fleet name before
#' units are matched (see `DiscFleets`).
#'
#' ## Age and length composition
#' Composition data are not imported.
#'
#' @seealso [GetBAMOutput()], [Data()], [CatchData()], [Obs()]
#'
#' @examples
#' \dontrun{
#' bam <- GetBAMOutput('Red Snapper')
#' OM  <- ImportBAM(bam, nSim = 2, incData = FALSE)
#'
#' # landings in 1000 lb, discards in 1000 fish; surveys are the chevron trap and video indices
#' OM <- ImportBAMData(
#'   OM            = OM,
#'   BAMdata       = bam,
#'   SurveyNames   = c("ChevronTrap", "Video"),
#'   UnitsLandings = c(cHL = "1000 lb", rHB = "1000 lb", rGN = "1000 lb"),
#'   UnitsDiscards = c(cHL = "1000 n", rHB = "1000 n", rGN = "1000 n")
#' )
#' }
#'
#' @export
#' @seealso openMSE Technical Manual: [Importing BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)
ImportBAMData <- function(OM,
                          BAMdata,
                          SurveyNames = NULL,
                          UnitsLandings = NULL,
                          UnitsDiscards = NULL,
                          DiscFleets    = NULL) {
  .WithImportError('ImportBAMData', {
    # create new data object 
    OM@Data <- MakeNamedList(StockNames(OM), Data(Name = OM@Stock[[1]]@Name))
    OM@Data[[1]]@Years <- Years(OM,'H')
    OM@Data[[1]]@YearLH <- max(OM@Data[[1]]@Years)

    # Landings & Discards
    OM <- .ImportBAMCatch(OM, BAMdata, Units = UnitsLandings, type = 'Landings')
    OM <- .ImportBAMCatch(OM, BAMdata, Units = UnitsDiscards, type = 'Discards', DiscFleets = DiscFleets)

    # CPUE & Surveys
    OM <- .ImportBAMIndices(OM, BAMdata, SurveyNames)

    # Composition
    # TODO: Age composition   — BAMdata$comp.mats$*age*
    # TODO: Length composition — BAMdata$comp.mats$lcomp.*.ob
    #   `Classes` must be a named list, one vector per fleet (see
    #   compdata-class and .ImportSSDataAtSize() for a worked example) --
    #   fleets are not required to share a length-bin grid.

    OM
  })
}

.StripBetweenPeriods <- function(x) sub("^[^.]*\\.([^.]*)\\..*$", "\\1", x)

.ExtractCv <- function(t.series, obs.names) {
  cv.names <- gsub(".ob", "", paste0("cv.", obs.names))
  as.matrix(t.series[cv.names])
}

.ConvertBAMUnits <- function(value, units_arg, matched_names, fleet_names) {
  units_out <- setNames(rep(NA_character_, length(fleet_names)), fleet_names)
  
  units_arg <- trimws(unlist(units_arg))
  
  nms <- dimnames(value)$Fleet
  for (i in seq_len(ncol(value))) {
    unit <- units_arg[nms[i]]  # lookup by fleet name
    if (is.na(unit)) next()
    
    if (unit == '1000 lb') {
      value[, i]    <- lb2kg(value[, i, drop = FALSE] * 1000)
      units_out[nms[i]] <- 'Biomass'
    } else if (unit == '1000 n') {
      value[, i]    <- value[, i, drop = FALSE] * 1000
      units_out[nms[i]] <- 'Number'
    }
  }
  
  list(value = value, units = units_out)
}


# Units per fleet from the LD.pr.tseries column that reproduces the fleet's `.pr` series
.DetectBAMCatchUnits <- function(BAMdata, raw.names, final.names, type) {
  prefix   <- if (type == 'Landings') 'L' else 'D'
  t.series <- BAMdata$t.series
  ld       <- BAMdata$LD.pr.tseries
  suffix.units <- c(klb = '1000 lb', gutklb = '1000 lb', knum = '1000 n')

  units <- setNames(rep(NA_character_, length(raw.names)), final.names)
  if (!is.null(ld) && !is.null(ld$year)) {
    yr <- match(t.series$year, ld$year)
    for (i in seq_along(raw.names)) {
      stub <- paste0(prefix, '.', raw.names[i])
      pr   <- t.series[[paste0(stub, '.pr')]]
      if (is.null(pr)) next
      err <- vapply(names(suffix.units), \(sfx) {
        x <- ld[[paste0(stub, '.', sfx)]]
        if (is.null(x)) return(Inf)
        x  <- x[yr]
        ok <- !is.na(pr) & !is.na(x) & pr > 0
        if (!any(ok)) return(Inf)
        stats::median(abs(x[ok] / pr[ok] - 1))
      }, numeric(1))
      if (min(err) < 1e-3) units[i] <- suffix.units[[which.min(err)]]
    }
  }

  missing <- is.na(units)
  if (any(missing)) {
    info <- BAMdata$info[[paste0('units.', tolower(type))]]
    fallback <- if (!is.null(info) && grepl('fish|num', info, ignore.case = TRUE)) '1000 n' else '1000 lb'
    units[missing] <- fallback
    cli::cli_alert_warning(
      'Could not detect {tolower(type)} units for fleet{?s} {.val {final.names[missing]}} from `BAMdata$LD.pr.tseries`. Assuming {.val {fallback}}; set `{paste0("Units", type)}` to override.'
    )
  }
  units
}

.ImportBAMCatch <- function(OM, BAMdata, Units, type=c('Landings', 'Discards'), DiscFleets = NULL) {
  type <- match.arg(type)

  if (is.null(OM@Obs))
    OM@Obs <- MakeNamedList(StockNames(OM), MakeNamedList(FleetNames(OM), new('obs')))

  t.series <- BAMdata$t.series
  years    <- t.series$year
  years <- years[years %in% Years(OM,'H')]

  n.year   <- length(years)
  cnames   <- colnames(t.series)
  obs.names <- cnames[grepl("\\.ob", cnames)]

  fleet.names <- FleetNames(OM)
  n.fleet <- length(fleet.names)

  if (type=='Landings') {
    catch.names <- obs.names[grepl("^L\\.", obs.names)]
    catch.data.names <- gsub("^L\\.", "", gsub("\\.ob", "", catch.names))
    raw.names <- catch.data.names
  } else {
    catch.names <- obs.names[grepl("^D\\.", obs.names)]
    catch.data.names <- gsub("^D\\.", "", gsub("\\.ob", "", catch.names))
    raw.names <- catch.data.names

    # A BAM assessment's discard columns may use a different fleet code than
    # the corresponding retained fleet (e.g. Gray Triggerfish: `rHDs` discard
    # data belongs to the `rHBs` retained fleet). `DiscFleets` maps
    # FinalName = "F.RawStub.D"; remap any matching raw stub to its final
    # fleet name here, before matching against `FleetNames(OM)` below, so
    # `Units` and the resulting data are keyed by final fleet names
    # throughout - consistently with `Landings`.
    if (!is.null(DiscFleets)) {
      raw_to_final <- setNames(names(DiscFleets), .StripBetweenPeriods(.BAMDiscardSeries(DiscFleets)))
      ind <- catch.data.names %in% names(raw_to_final)
      catch.data.names[ind] <- raw_to_final[catch.data.names[ind]]
    }
  }

  fleet.ind <- which(catch.data.names %in% fleet.names)
  catch.names.matched <- catch.names[fleet.ind]
  catch.data.names.matched <- catch.data.names[fleet.ind]
  n.catch <- length(catch.names.matched)

  if (!n.catch) return(OM)

  if (!is.null(Units) && is.null(names(Units))) {
    cli::cli_abort(c(
      "x" = "`{paste0('Units', type)}` must be a named character vector.",
      "i" = "Names must be a subset of `FleetNames(OM)`: {.val {fleet.names}}."
    ))
  } else {
    invalid_names <- setdiff(names(Units), fleet.names)
    if (length(invalid_names))
      cli::cli_abort(c(
        "x" = "`{paste0('Units', type)}` contains name(s) not found in `FleetNames(OM)`.",
        "i" = "Invalid name(s): {.val {invalid_names}}.",
        "i" = "Valid fleet names: {.val {fleet.names}}."
      ))
  }

  Detected <- .DetectBAMCatchUnits(BAMdata, raw.names[fleet.ind], catch.data.names.matched, type)
  Units <- unlist(Units)
  Units <- c(Units, Detected[setdiff(names(Detected), names(Units))])

  catchData <- CatchData(Name = fleet.names)
  catchData@Value <- array(NA, c(n.year, n.fleet),
                           dimnames = list(Year  = years,
                                           Fleet = fleet.names))

  # Only fill in values for fleets that exist in BAM data
  catch.series <- as.matrix(t.series[seq_len(n.year), catch.names.matched])
  dimnames(catch.series) <- list(
    Year  = years,
    Fleet = catch.data.names.matched
  )

  conv <- .ConvertBAMUnits(value         = catch.series,
                            units_arg     = Units,
                            matched_names = catch.data.names.matched,
                            fleet_names   = fleet.names
  )

  
  ArrayFill(catchData@Value) <- conv$value
  catchData@Units <- conv$units

  slot(OM@Data[[1]],type) <- catchData  
  OM
}

# Indices (`U.*` columns, except discard indices): CPUE for the fleets and other fishery
# indices (BAM names starting with c or r), Survey for the rest
.ImportBAMIndices <- function(OM, BAMdata, SurveyNames = NULL) {
  Columns <- grep("^U[.].*[.]ob$", names(BAMdata$t.series), value = TRUE)
  Columns <- Columns[!grepl(".D.", Columns, fixed = TRUE)]
  Names   <- sub("^U[.](.*)[.]ob$", "\\1", Columns)
  Fleets  <- FleetNames(OM)
  isFleet <- Names %in% Fleets
  isCPUE  <- isFleet | grepl("^[cr][A-Z]", Names)

  if (!is.null(SurveyNames)) {
    if (length(SurveyNames) != sum(!isFleet))
      cli::cli_abort(c(
        "x" = "`length(SurveyNames)` must equal the number of indices that do not match a fleet.",
        "i" = "`SurveyNames` has length {length(SurveyNames)}.",
        "i" = "Detected {sum(!isFleet)} ind{?ex/ices}: {.val {Columns[!isFleet]}}."
      ))
    Names[!isFleet] <- SurveyNames
  }
  if (!length(Columns)) return(OM)

  HistYears <- intersect(BAMdata$t.series$year, Years(OM, "H"))
  Models    <- lapply(Columns, .BAMIndexModel, BAMdata = BAMdata, Years = HistYears)

  if (any(isCPUE))
    OM@Data[[1]]@CPUE <- .BAMIndicesData(BAMdata, Columns[isCPUE], Names[isCPUE], Models[isCPUE], HistYears,
                                         AllNames = union(if (any(isFleet)) Fleets, Names[isCPUE]))
  if (any(!isCPUE))
    OM@Data[[1]]@Survey <- .BAMIndicesData(BAMdata, Columns[!isCPUE], Names[!isCPUE], Models[!isCPUE], HistYears)

  for (i in seq_along(Names))
    OM <- .SetIndexObs(OM, Names[i], if (isCPUE[i]) "CPUE" else "Survey", 1, IndicesObs(), Models[[i]]$Selectivity)
  OM
}

.BAMIndicesData <- function(BAMdata, Columns, Names, Models, HistYears, AllNames = Names) {
  Rows  <- match(HistYears, BAMdata$t.series$year)
  Cols  <- match(Names, AllNames)
  Blank <- matrix(NA_real_, length(HistYears), length(AllNames), dimnames = list(Year = HistYears, Fleet = AllNames))

  Value <- Blank
  Value[, Cols] <- as.matrix(BAMdata$t.series[Rows, Columns])
  Value[Value <= -9999] <- NA
  CV <- Blank
  CV[, Cols] <- .ExtractCv(BAMdata$t.series, Columns)[Rows, ]

  Units  <- rep(NA_character_, length(AllNames))
  Timing <- rep(NA_real_, length(AllNames))
  Units[Cols]  <- vapply(Models, \(x) x$Units, character(1))
  Timing[Cols] <- vapply(Models, \(x) x$Timing, numeric(1))

  IndicesData(Name = AllNames, Value = Value, CV = CV, Units = Units, Timing = Timing)
}

# The selectivity, units and timing that reproduce the predicted index in the BAM output:
# catchability multiplied by the selected mid-year numbers or weight
.BAMIndexModel <- function(Column, BAMdata, Years, Tol = 1e-3) {
  Name   <- sub("^U[.](.*)[.]ob$", "\\1", Column)
  Series <- BAMdata$t.series
  Number <- BAMdata$N.age.mdyr
  Pred   <- Series[[sub("[.]ob$", ".pr", Column)]]
  q      <- Series[[paste0("q.", Name)]]
  if (!is.null(q)) Pred <- Pred / q

  Sel   <- .GetBAMSelectivity(BAMdata, Years, "^sel[.][mv][.](?!wgted)")
  Stubs <- sub("^sel[.][mv][.]", "", names(Sel))
  Sel   <- Sel[order(Stubs != Name, !startsWith(Stubs, Name))]
  Own   <- names(Sel)[grepl(Name, names(Sel), fixed = TRUE)][1]

  Use <- Years[Years %in% rownames(Number) & is.finite(Pred[match(Years, Series$year)])]
  Use <- Use[Pred[match(Use, Series$year)] > 0]
  Fit <- NULL
  if (length(Use) > 2) {
    Pred   <- Pred[match(Use, Series$year)]
    Number <- Number[as.character(Use), , drop = FALSE]
    Flat   <- Number^0
    Try    <- c(lapply(Sel, \(x) if (all(Use %in% rownames(x))) x[as.character(Use), , drop = FALSE]),
                list(All = Flat, First = Flat * (col(Flat) == 1)))
    Try    <- Try[vapply(Try, \(x) identical(dim(x), dim(Number)), logical(1))]
    Weight <- c(list(Number = Flat), .BAMWeights(BAMdata, Use, dim(Number)))
    Fit    <- expand.grid(Weight = names(Weight), Sel = names(Try), stringsAsFactors = FALSE)
    Fit$Error <- mapply(\(w, s) diff(range(log(Pred / rowSums(Number * Try[[s]] * Weight[[w]])))), Fit$Weight, Fit$Sel)
    Fit$Units <- ifelse(Fit$Weight == "Number", "Number", "Biomass")
  }

  Best <- Fit[which(Fit$Error < Tol)[1], ]
  if (is.null(Best) || is.na(Best$Sel)) {
    Near <- Fit[Fit$Sel == (if (is.na(Own)) "All" else Own), ]
    Best <- list(Sel = if (is.na(Own)) "All" else Own,
                 Units = if (length(Near$Error) && any(is.finite(Near$Error))) Near$Units[which.min(Near$Error)] else "Biomass",
                 Timing = NA_real_)
    cli::cli_alert_warning("The predicted index {.val {Name}} could not be reproduced from the BAM output. Assuming units {.val {Best$Units}} and {if (is.na(Own)) 'all age classes fully selected' else paste('selectivity', Own)}.")
  } else {
    Best$Timing <- 0.5
  }

  if (Best$Sel == "First")
    Best$Units <- "Recruitment"
  Selectivity <- if (Best$Sel %in% c("All", "First")) "Biomass" else {
    x <- t(Sel[[Best$Sel]])
    names(dimnames(x)) <- c("Age", "Year")
    AddDimension(x, "Sim", pos = 1)
  }
  list(Selectivity = Selectivity, Units = Best$Units, Timing = Best$Timing)
}

# Weight-at-age [Year, Age] of the fleets and the population in the BAM output
.BAMWeights <- function(BAMdata, Years, Dim) {
  Fishery <- BAMdata$size.age.fishery
  Fishery <- Fishery[grepl("wgt", names(Fishery))]
  Fishery <- lapply(Fishery, \(x) if (all(Years %in% rownames(x))) x[as.character(Years), , drop = FALSE])
  Stock   <- BAMdata$a.series$wgt.mt
  if (length(Stock) == Dim[2])
    Fishery$Stock <- matrix(Stock, Dim[1], Dim[2], byrow = TRUE)
  Fishery[vapply(Fishery, \(x) identical(dim(x), Dim), logical(1))]
}
