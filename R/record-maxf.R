# Record of where the `OM@maxF` cap reduced fishing in the projection: the
# fraction of each fleet's requested effort it fished ([Sim, Year, Fleet], 1 =
# not capped). Kept only for MPs where the cap bound.

.InitMaxFRecord <- function(Proj, YearsProj) {
  DN <- list(Sim = seq_len(Proj@OM@nSim), Year = YearsProj, Fleet = FleetNames(Proj))
  array(1, unname(lengths(DN)), dimnames = DN)
}

# realised over requested effort after the engine has back-calculated the effort of capped fleets
.RecordMaxF <- function(Proj, ts, TSIndex, Requested) {
  Rec <- Proj@Misc$MaxF
  if (is.null(Rec) || is.na(TSIndex)) return(Proj)
  Realised <- Proj@Effort[, TSIndex, , drop = FALSE]
  Frac <- ifelse(is.finite(Requested) & Requested > 0, Realised / Requested, 1)
  Rec[, ts, ] <- pmin(Frac, 1)
  Proj@Misc$MaxF <- Rec
  Proj
}

.MaxFHit <- function(Rec) !is.na(Rec) & Rec < 1 - 1e-6

# A TAC solve left short where the cap bound every short fleet is the cap, not a solver failure
.DropMaxFConvergence <- function(Proj) {
  Rec <- Proj@Misc$MaxF
  if (is.null(Rec) || !length(Proj@Log$warning)) return(Proj)
  Hit   <- .MaxFHit(Rec)
  Years <- as.numeric(dimnames(Rec)$Year)
  Capped <- \(e) {
    if (!.IsLogEntry(e) || !identical(e$name, 'EffortConvergence')) return(FALSE)
    yr <- match(e$year, Years)
    if (is.null(e$sim) || is.na(yr)) return(FALSE)
    Fl <- if (identical(e$Level, 'Fleet'))
      e$Names[e$TAC - e$Catch > .TACShortfallTol(e$TAC)] else dimnames(Rec)$Fleet
    length(Fl) > 0 && all(Hit[e$sim, yr, Fl])
  }
  Proj@Log$warning <- Filter(Negate(Capped), Proj@Log$warning)
  Proj
}

# One log warning per MP; drops the record when the cap never bound
.LogMaxF <- function(Proj, Seasons = 1) {
  Rec <- Proj@Misc$MaxF
  if (is.null(Rec)) return(Proj)
  Hit <- .MaxFHit(Rec)
  if (!any(Hit)) {
    Proj@Misc$MaxF <- NULL
    return(Proj)
  }
  AnyStep <- \(x) apply(x, c(1, 2), any)
  nHit   <- sum(AnyStep(Hit))
  nTotal <- sum(AnyStep(!is.na(Rec)))
  Unit   <- if (Seasons > 1) 'sim-time steps' else 'sim-years'
  msg <- paste0("Fishing mortality reached `OM@maxF` (", Proj@OM@maxF, ") in ", nHit, " of ", nTotal,
                " ", Unit, ", reducing effort by up to ", round(100 * (1 - min(Rec[Hit]))),
                "%; see `MaxFEffect()`")
  .CaptureLog(Proj, msg, name = 'MaxF', type = 'warning')
}
