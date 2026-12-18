.UpdateMSEObject <- function(MSE, Proj, MPName, mp, YearsHist, YearsProj,
                            StockNames, FleetNames, Store = NULL) {

  YearsAll <- c(YearsHist, YearsProj)
  nStock   <- length(StockNames)
  nFleet   <- length(FleetNames)

  if (!is.null(Store)) {
    for (Key in names(Store$Keys))
      .AssignMPSlice(Store, Key, .GetSlotPath(Proj, Store$Keys[[Key]]) |> .SubsetYear(YearsProj), mp)
  }

  if (is.null(Store)) for (st in seq_len(nStock)) {
    MSE@Number[[st]][,,,,mp] <- Proj@Number[[st]] |> .SubsetYear(YearsProj)
  
    MSE@InteractAtAge[[st]][,,,,,mp] <- Proj@InteractAtAge[[st]] |> .SubsetYear(YearsProj)
    MSE@LandingsAtAge[[st]][,,,,,mp] <- Proj@LandingsAtAge[[st]] |> .SubsetYear(YearsProj)
    MSE@DiscardsAtAge[[st]][,,,,,mp] <- Proj@DiscardsAtAge[[st]] |> .SubsetYear(YearsProj)
    
    for (fl in seq_len(nFleet)) {
      MSE@LandingsAtSize[[st]][[fl]][,,,,mp] <- Proj@LandingsAtSize[[st]][[fl]] |> .SubsetYear(YearsProj)
      MSE@DiscardsAtSize[[st]][[fl]][,,,,mp] <- Proj@DiscardsAtSize[[st]][[fl]] |> .SubsetYear(YearsProj)
    }
    
    MSE@FInteractArea[[st]][,,,,,mp] <- Proj@FInteractArea[[st]] |> .SubsetYear(YearsProj)
    MSE@FDeadArea[[st]][,,,,,mp] <- Proj@FDeadArea[[st]] |> .SubsetYear(YearsProj)
    MSE@FRetainArea[[st]][,,,,,mp] <- Proj@FRetainArea[[st]] |> .SubsetYear(YearsProj)
    
  }
  
  if (is.null(Store)) {
    MSE@Biomass[,,,mp] <- Proj@Biomass |> .SubsetYear(YearsProj)
    MSE@SBiomass[,,,mp] <- Proj@SBiomass |> .SubsetYear(YearsProj)
    MSE@SProduction[,,,mp] <- Proj@SProduction |> .SubsetYear(YearsProj)

    MSE@Interactions[,,,,mp] <- Proj@Interactions |> .SubsetYear(YearsProj)
    MSE@Landings[,,,,mp] <- Proj@Landings |> .SubsetYear(YearsProj)
    MSE@Discards[,,,,mp] <- Proj@Discards |> .SubsetYear(YearsProj)

    MSE@Effort[,,,mp] <- Proj@Effort |> .SubsetYear(YearsProj)
    MSE@Distribution[,,,,mp] <- Proj@Distribution |> .SubsetYear(YearsProj)

    MSE@FInteract[,,,,mp] <- Proj@FInteract |> .SubsetYear(YearsProj)
    MSE@FDead[,,,,mp] <- Proj@FDead |> .SubsetYear(YearsProj)
    MSE@FRetain[,,,,mp] <- Proj@FRetain |> .SubsetYear(YearsProj)
  }

  # Misc 
  # keep MPAdvice 
  if (is.null(MSE@Misc$Advice)) 
    MSE@Misc$Advice <- list()
  
  MSE@Misc$Advice[[MPName]] <- Proj@Misc$MPAdvice

  if (is.null(MSE@Misc$TACAttainment))
    MSE@Misc$TACAttainment <- list()
  MSE@Misc$TACAttainment[[MPName]] <- Proj@Misc$TACAttainment

  if (is.null(MSE@Misc$BagLimit))
    MSE@Misc$BagLimit <- list()
  MSE@Misc$BagLimit[[MPName]] <- Proj@Misc$BagLimit

  if (is.null(MSE@Misc$MaxF))
    MSE@Misc$MaxF <- list()
  MSE@Misc$MaxF[MPName] <- list(Proj@Misc$MaxF)

  if (is.null(MSE@Misc$EffortAttainment))
    MSE@Misc$EffortAttainment <- list()
  MSE@Misc$EffortAttainment[MPName] <- list(Proj@Misc$EffortAttainment)

  
  # TODO 
  # MSE@Misc$Failed[[MPName]] <- lapply(SimList_MP, slot, 'Misc') |>   lapply("[[", "Failed") |> 
  #   unlist() |> 
  #   as.numeric()

  MSE <- .AddPPD(MSE, Proj, MPName, YearsHist, YearsProj, mp)    
  
  MSE <- .RecordSelRetDisc(MSE, Proj, MPName, YearsProj)
  
  MSE
}


#' Record Selectivity, Retention, and Discard Mortality
#' Records changes in selectivity, retention, and discard mortality
#'   for each fleet and MP relative to the original OM, storing only slots
#'   where values differ. Returns \code{MSE} unchanged for a given slot if all
#'   fleet/area comparisons are identical.
#' @param MSE An MSE object.
#' @param Proj A projection object containing updated fleet parameters.
#' @param MPName Character. Name of the management procedure.
#' @param YearsProj Integer vector of projection year indices to subset.
#' @return The `MSE` object with `MSE@Misc[["Selectivity"]]`,
#'    `MSE@Misc[["Retention"]]`, and `MSE@Misc[["DiscardMortality"]]`
#'   updated for ``MPName`.
#' @keywords internal
.RecordSelRetDisc <- function(MSE, Proj, MPName, YearsProj) {
  for (slotname in c('Selectivity', 'Retention', 'DiscardMortality')) {
    result <- purrr::map2(Proj@OM@Fleet, MSE@OM@Fleet, \(fleetlist, origfleetlist) {
      
      purrr::map2(fleetlist, origfleetlist,  \(fleet, origfleet) {
        
        obj      <- slot(fleet, slotname)
        obj_orig <- slot(origfleet, slotname)
        
        MeanAtAge    <- obj@MeanAtAge |> .SubsetYear(YearsProj) |> ExtendSims(nSim=MSE@OM@nSim)
        MeanAtLength <- obj@MeanAtLength |> .SubsetYear(YearsProj) |> ExtendSims(nSim=MSE@OM@nSim)
        MeanAtAge_orig    <- obj_orig@MeanAtAge |> .SubsetYear(YearsProj) |> ExtendSims(nSim=MSE@OM@nSim)
        MeanAtLength_orig <- obj_orig@MeanAtLength |> .SubsetYear(YearsProj) |> ExtendSims(nSim=MSE@OM@nSim)
        
        out <- list()
        if (!prod(MeanAtAge == MeanAtAge_orig)) out$MeanAtAge <- MeanAtAge
        
        if (all(dim(MeanAtLength) == dim(MeanAtLength_orig))) {
          if (!prod(MeanAtLength == MeanAtLength_orig)) out$MeanAtLength <- MeanAtLength  
        } else {
          # different number of classes 
          out$MeanAtLength <- MeanAtLength
        }
        if (!length(out)) return(NULL)
        out
      })
    })
    # Only record if at least one fleet/area has non-NULL differences
    all_null <- all(purrr::map_lgl(purrr::list_flatten(result), is.null))
    if (!all_null)
      MSE@Misc[[slotname]][[MPName]] <- result
  }
  .RecordFleetWeight(MSE, Proj, MPName, YearsProj)
}

# fleet weight-at-age changed by an MP, stored as for selectivity and retention
.RecordFleetWeight <- function(MSE, Proj, MPName, YearsProj) {
  result <- purrr::map2(Proj@OM@Fleet, MSE@OM@Fleet, \(fleetlist, origfleetlist) {
    purrr::map2(fleetlist, origfleetlist, \(fleet, origfleet) {
      out <- list()
      for (sl in c('WeightFleetSelected', 'WeightFleetRetained')) {
        Weight   <- slot(fleet, sl) |> .SubsetYear(YearsProj) |> ExtendSims(nSim = MSE@OM@nSim)
        Original <- slot(origfleet, sl) |> .SubsetYear(YearsProj) |> ExtendSims(nSim = MSE@OM@nSim)
        if (!isTRUE(all.equal(Weight, Original, check.attributes = FALSE))) out[[sl]] <- Weight
      }
      if (length(out)) out
    })
  })
  if (!all(purrr::map_lgl(purrr::list_flatten(result), is.null)))
    MSE@Misc$FleetWeight[[MPName]] <- result
  MSE
}

# OM with the selectivity, retention and fleet weight-at-age of the projections of one MP
.MPFleetOM <- function(MSE, MPName) {
  OM   <- MSE@OM
  Fill <- function(x, value) {
    if (is.null(value)) return(x)
    x <- Extend(x, nSim = OM@nSim, Years = as.numeric(dimnames(value)$Year))
    ArrayFill(x) <- value
    x
  }
  for (st in seq_along(OM@Fleet)) {
    for (fl in seq_along(OM@Fleet[[st]])) {
      fleet <- OM@Fleet[[st]][[fl]]
      for (sl in c('Selectivity', 'Retention'))
        slot(fleet, sl)@MeanAtAge <- Fill(slot(fleet, sl)@MeanAtAge,
                                          MSE@Misc[[sl]][[MPName]][[st]][[fl]]$MeanAtAge)
      for (sl in c('WeightFleetSelected', 'WeightFleetRetained'))
        slot(fleet, sl) <- Fill(slot(fleet, sl), MSE@Misc$FleetWeight[[MPName]][[st]][[fl]][[sl]])
      OM@Fleet[[st]][[fl]] <- fleet
    }
  }
  OM
}

.AddPPD <- function(MSE, Proj, MPName, YearsHist, YearsProj, mp) {
  
  PPD <- Proj@Data |> 
    .AddYearDimnames(Years=c(YearsHist, YearsProj)) |>
    .AddFleetDimnames(FleetNames = FleetNames(Proj))
  
  # the first stored PPD carries the historical years, even if earlier MPs failed
  if (length(MSE@PPD))
    PPD <- PPD |>
    .SubsetYear(Years=YearsProj)
  
  MSE@PPD[[MPName]] <- PPD
  MSE
}

.MPArrayPaths <- function(MSE) {
  Paths <- list()
  for (sl in setdiff(methods::slotNames('timeseries'), 'Misc')) {
    v <- methods::slot(MSE, sl)
    if (is.array(v)) {
      Paths[[sl]] <- list(sl)
    } else if (is.list(v)) {
      for (st in seq_along(v)) {
        if (is.array(v[[st]])) {
          Paths[[paste(sl, st, sep = '.')]] <- list(sl, st)
        } else if (is.list(v[[st]])) {
          for (fl in seq_along(v[[st]]))
            if (is.array(v[[st]][[fl]]))
              Paths[[paste(sl, st, fl, sep = '.')]] <- list(sl, st, fl)
        }
      }
    }
  }
  Paths
}

.GetSlotPath <- function(object, Path) {
  v <- methods::slot(object, Path[[1]])
  for (i in Path[-1]) v <- v[[i]]
  v
}

.DetachMPArrays <- function(MSE, Store) {
  Store$Keys <- .MPArrayPaths(MSE)
  for (Key in names(Store$Keys))
    Store[[Key]] <- .GetSlotPath(MSE, Store$Keys[[Key]])
  for (sl in unique(vapply(Store$Keys, `[[`, character(1), 1))) {
    v <- methods::slot(MSE, sl)
    methods::slot(MSE, sl, check = FALSE) <- if (is.array(v)) array(numeric(0)) else
      lapply(v, \(x) if (is.list(x)) lapply(x, \(y) NULL) else NULL)
  }
  MSE
}

.AttachMPArrays <- function(MSE, Store) {
  for (Key in names(Store$Keys)) {
    Path <- Store$Keys[[Key]]
    sl   <- Path[[1]]
    if (length(Path) == 1) {
      methods::slot(MSE, sl, check = FALSE) <- Store[[Key]]
    } else {
      v <- methods::slot(MSE, sl)
      if (length(Path) == 2) v[[Path[[2]]]] <- Store[[Key]] else v[[Path[[2]]]][[Path[[3]]]] <- Store[[Key]]
      methods::slot(MSE, sl, check = FALSE) <- v
    }
  }
  MSE
}

.AssignMPSlice <- function(Store, Key, Value, mp) {
  Idx <- rep(list(quote(expr = )), length(dim(Store[[Key]])))
  Idx[[length(Idx)]] <- mp
  Store$.Value <- Value
  on.exit(rm('.Value', envir = Store), add = TRUE)
  eval(as.call(list(as.name('<-'), as.call(c(list(as.name('['), as.name(Key)), Idx)), quote(.Value))),
       envir = Store)
  invisible(NULL)
}

# Simulations with a logged error
.FailedSims <- function(ErrorEntries) {
  Entries <- Filter(\(e) .IsLogEntry(e) && length(e$sim), ErrorEntries)
  sort(unique(vapply(Entries, \(e) as.integer(e$sim[1]), integer(1))))
}

# Set all projection values of the failed sims to NA
.MaskFailedSims <- function(Proj, Sims, YearsProj) {
  if (!length(Sims)) return(Proj)
  nSim <- Proj@OM@nSim
  Mask <- function(x) {
    if (is.list(x)) return(lapply(x, Mask))
    DN <- names(dimnames(x))
    if (!is.array(x) || !all(c('Sim', 'Year') %in% DN)) return(x)
    if (dim(x)[match('Sim', DN)] == 1 && nSim > 1) x <- ExtendSims(x, nSim)
    Idx <- rep(list(TRUE), length(DN))
    Idx[[match('Sim', DN)]]  <- which(dimnames(x)[['Sim']] %in% as.character(Sims))
    Idx[[match('Year', DN)]] <- which(as.numeric(dimnames(x)[['Year']]) %in% YearsProj)
    do.call(`[<-`, c(list(x), Idx, list(value = NA)))
  }
  for (sl in setdiff(methods::slotNames('timeseries'), 'Misc'))
    methods::slot(Proj, sl) <- Mask(methods::slot(Proj, sl))
  Proj@Misc$TACAttainment <- Mask(Proj@Misc$TACAttainment)
  Proj@Misc$BagLimit      <- Mask(Proj@Misc$BagLimit)
  Proj@Misc$MaxF          <- Mask(Proj@Misc$MaxF)
  Proj@Misc$EffortAttainment <- Mask(Proj@Misc$EffortAttainment)
  Proj
}
