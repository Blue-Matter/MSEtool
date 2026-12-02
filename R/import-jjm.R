#' Import a JJM Assessment into an Operating Model
#'
#' `ImportJJM()` imports output from the Joint Jack Mackerel model
#' ([JJM](https://github.com/SPRFMO/jjm)) and converts it into an operating
#' model ([OM()]) with [ImportAssess()]. `ReadJJM()` reads the JJM R report
#' file (`<model>_R.rep` or `<model>_1_R.rep`) into a list.
#'
#' The numbers-at-age (`N`), fishing mortality-at-age by fleet (`F_age_*`),
#' natural mortality (`M`), population weight-at-age (`wt_a_pop`),
#' maturity-at-age (`mature_a`), fleet weight-at-age (`wt_fsh_*`) and predicted
#' catch-at-age (`C_fsh_*`) are taken from the report file. The
#' stock-recruitment relationship is the Beverton-Holt relationship fitted
#' exactly to the JJM stock-recruitment curve (`stock_Rec_Curve_1`).
#'
#' The age of recruitment and the fraction of the year elapsed at spawning are
#' not reported in the R report file. If not provided, they are inferred:
#'
#' - `RecAge`: from the lag between the recruitment year and the year of the
#'   spawning biomass in the `Stock_Rec` table.
#' - `SpawnTimeFrac`: by minimizing the difference between the JJM spawning
#'   biomass (`SSB`) and `sum(N * exp(-Z * SpawnTimeFrac) * wt_a_pop * mature_a)`.
#'
#' If `incData = TRUE`, the observed catch biomass by fleet (`Obs_catch_*`) and
#' the abundance indices (`Obs_Survey_*`, with CV = SE / observed value and the
#' index selectivity `sel_ind_*` and catchability power `Q_power_Survey_*`) are
#' added to `OM@Data`. Indices are biomass indices and index timing within the
#' year is not imported. Composition data are not imported.
#'
#' The JJM model must have a single stock and a Beverton-Holt
#' stock-recruitment relationship.
#'
#' @param x Path to the JJM R report file, or a list returned by `ReadJJM()`.
#' @param Name Character. Name of the OM. Defaults to the model name.
#' @param StockName Character. Name of the stock.
#' @param FleetNames,SurveyNames Optional character vectors overriding the
#'   fleet (`Fshry_names`) and index (`Index_names`) names in the report file.
#' @param RecAge Optional integer. Age of recruitment (the first age class).
#'   Inferred if `NULL`.
#' @param SpawnTimeFrac Optional numeric. Fraction of the year elapsed at
#'   spawning. Inferred if `NULL`.
#' @param RecSD,RecAC Optional numeric. Standard deviation and lag-1
#'   autocorrelation of log recruitment deviations for the projections. If
#'   `NULL`, calculated from the historical deviations in the years the JJM
#'   stock-recruitment curve was fitted (`SR_Curve_fit__in_styr_endyr_1`).
#' @param NumberUnits Numeric. Scale of the JJM numbers-at-age (`SRR@Units`).
#'   Default `1e6` (millions of fish, with weight in kg and catch in thousand
#'   tonnes). Used only for labels.
#' @param ProcError Character. See [ImportAssess()]. JJM numbers-at-age
#'   follow deterministic survival, so the default is `"none"`.
#' @param incData Logical. Include observed catch and indices in `OM@Data`?
#'   Default `TRUE`.
#' @param silent Logical. Suppress messages?
#' @param ... Additional arguments passed to [ImportAssess()], e.g., `nSim`,
#'   `pYear`, `Seed`, `MPStartYear`, `Interval`.
#'
#' @return `ImportJJM()` returns an [om-class] object. `ReadJJM()` returns a
#'   named list of class `JJMrep`.
#'
#' @seealso [Import()], [ImportAssess()], [CompareImport()]
#' @export
ImportJJM <- function(x,
                      Name = NULL,
                      StockName = 'Stock',
                      FleetNames = NULL,
                      SurveyNames = NULL,
                      RecAge = NULL,
                      SpawnTimeFrac = NULL,
                      RecSD = NULL,
                      RecAC = NULL,
                      NumberUnits = 1e6,
                      ProcError = 'none',
                      incData = TRUE,
                      silent = FALSE,
                      ...) {

  rep <- if (inherits(x, 'JJMrep')) x else ReadJJM(x)
  if (is.null(Name)) Name <- attr(rep, 'Model')
  if (is.null(Name)) Name <- 'Imported JJM Model'

  Assess <- .JJM2AssessOutput(rep, Name = Name, StockName = StockName, FleetNames = FleetNames,
                              SurveyNames = SurveyNames, RecAge = RecAge,
                              SpawnTimeFrac = SpawnTimeFrac, RecSD = RecSD, RecAC = RecAC,
                              NumberUnits = NumberUnits, incData = incData,
                              Source = if (is.character(x)) x else NULL, silent = silent)

  ImportAssess(Assess, ProcError = ProcError, silent = silent, ...)
}

# Assessment output from a JJM report
.JJM2AssessOutput <- function(rep, Name, StockName = 'Stock', FleetNames = NULL, SurveyNames = NULL,
                              RecAge = NULL, SpawnTimeFrac = NULL, RecSD = NULL, RecAC = NULL,
                              NumberUnits = 1e6, incData = TRUE, Source = NULL, silent = FALSE) {

  if (length(grep('^N_[0-9]', names(rep))) || length(grep('^SSB_[0-9]+$', names(rep))) > 1)
    cli::cli_abort('Multi-stock JJM models are not currently supported.', call = NULL)

  Years <- as.numeric(rep$Yr)

  ## ---- Numbers, F, catch ----
  N <- .JJMYearMatrix(rep$N, Years, 'N')
  nAge <- ncol(N)

  if (is.null(RecAge))
    RecAge <- .JJMRecAge(rep, Years)
  Ages <- seq(RecAge, by = 1, length.out = nAge)

  fleets <- sort(as.numeric(sub('F_age_', '', grep('^F_age_[0-9]+$', names(rep), value = TRUE))))
  nFleet <- length(fleets)
  if (is.null(FleetNames)) {
    FleetNames <- if (!is.null(rep$Fshry_names)) as.character(rep$Fshry_names) else paste0('Fleet', fleets)
    FleetNames <- trimws(FleetNames)[seq_len(nFleet)]
  }
  if (length(FleetNames) != nFleet)
    cli::cli_abort('{.arg FleetNames} must have length {nFleet}', call = NULL)

  AgeYear <- function(m) {
    m <- t(m)
    dimnames(m) <- list(Age = Ages, Year = Years)
    m
  }
  Fleets <- function(prefix) {
    out <- lapply(fleets, function(f) AgeYear(.JJMYearMatrix(rep[[paste0(prefix, f)]], Years, paste0(prefix, f))))
    simplify2array(out) |> `dimnames<-`(list(Age = Ages, Year = Years, Fleet = FleetNames))
  }

  NAA <- AgeYear(N)
  FAA <- Fleets('F_age_')
  CAA <- Fleets('C_fsh_')
  WAAFleet <- Fleets('wt_fsh_')

  MAA <- AgeYear(rep$M)
  WAA <- rep$wt_a_pop
  MatAA <- rep$mature_a

  ## ---- Spawning time ----
  SSB <- rep$SSB[match(Years, rep$SSB[, 1]), 2]
  if (is.null(SpawnTimeFrac))
    SpawnTimeFrac <- .JJMSpawnTimeFrac(NAA, FAA, MAA, WAA, MatAA, SSB)

  ## ---- SRR ----
  SRR <- .JJMSRR(rep)
  SRR$SD <- RecSD
  SRR$AC <- RecAC
  RecDevYears <- rep$SR_Curve_fit__in_styr_endyr_1
  RecDevYears <- if (length(RecDevYears) == 2) seq(RecDevYears[1], RecDevYears[2]) else NULL

  if (!silent)
    cli::cli_alert_info('JJM recruitment age: {.val {RecAge}}; spawning time fraction: {.val {round(SpawnTimeFrac, 4)}}')

  ## ---- Data ----
  Data <- if (incData) .JJMData(rep, Years, Ages, FleetNames, SurveyNames) else NULL

  .AssessFromMatrices(NAA = NAA, FAA = FAA, MAA = MAA, WAA = WAA, MatAA = MatAA,
                      WAAFleet = WAAFleet, CAA = CAA, SRR = SRR,
                      SpawnTimeFrac = SpawnTimeFrac, PlusGroup = TRUE,
                      NumberUnits = NumberUnits, RecDevYears = RecDevYears,
                      SBiomass = SSB, Recruits = NAA[1, ], Data = Data,
                      StockName = StockName, Framework = 'JJM', Source = Source, Name = Name)
}


#' @rdname ImportJJM
#' @param file Path to the JJM R report file (`*_R.rep`).
#' @export
ReadJJM <- function(file) {
  if (!file.exists(file))
    cli::cli_abort('File not found: {.file {file}}', call = NULL)
  lines <- trimws(readLines(file, warn = FALSE))
  hdr <- which(startsWith(lines, '$'))
  out <- list()
  for (i in seq_along(hdr)) {
    nm <- trimws(substring(lines[hdr[i]], 2))
    end <- if (i < length(hdr)) hdr[i + 1] - 1 else length(lines)
    body <- lines[seq_len(end - hdr[i]) + hdr[i]]
    body <- body[nzchar(body)]
    if (!length(body)) next
    num <- suppressWarnings(lapply(strsplit(body, '[[:space:]]+'), as.numeric))
    if (any(vapply(num, anyNA, logical(1)))) {
      out[[nm]] <- body
      next
    }
    len <- lengths(num)
    out[[nm]] <- if (length(num) == 1) {
      num[[1]]
    } else if (length(unique(len)) == 1) {
      do.call(rbind, num)
    } else {
      num
    }
  }
  attr(out, 'Model') <- sub('(_1)?_R\\.rep$', '', basename(file))
  class(out) <- c('JJMrep', 'list')
  out
}


# ---- Internal ----

# [Year, Age] matrix from a JJM table whose first column(s) are year (and
# fleet/index number)
.JJMYearMatrix <- function(x, Years, nm) {
  if (is.null(x))
    cli::cli_abort('{.val {nm}} not found in the JJM report file', call = NULL)
  x <- as.matrix(x)
  if (nrow(x) != length(Years))
    cli::cli_abort('{.val {nm}} has {nrow(x)} rows; expected {length(Years)} (one per year)', call = NULL)
  # drop leading year (and index) columns
  ycol <- which(apply(x, 2, function(v) all(v == Years)))
  if (length(ycol)) x <- x[, -seq_len(max(ycol)), drop = FALSE]
  x
}

# Recruitment age: lag between the recruitment year and the spawning biomass
# year in the Stock_Rec table
.JJMRecAge <- function(rep, Years) {
  SR <- rep$Stock_Rec
  SSB <- rep$SSB
  if (is.null(SR) || is.null(SSB))
    cli::cli_abort('Could not infer the recruitment age. Provide {.arg RecAge}.', call = NULL)
  ind <- which(SR[, 1] %in% Years)
  ind <- utils::tail(ind, 20)
  lag <- vapply(ind, function(i) {
    yr <- SSB[which.min(abs(SSB[, 2] - SR[i, 2])), 1]
    SR[i, 1] - yr
  }, numeric(1))
  RecAge <- as.numeric(names(which.max(table(lag))))
  if (mean(lag == RecAge) < 0.9)
    cli::cli_warn('Recruitment age inferred as {.val {RecAge}} but this is uncertain. Provide {.arg RecAge}.')
  RecAge
}

.JJMSpawnTimeFrac <- function(NAA, FAA, MAA, WAA, MatAA, SSB) {
  Z <- MAA + apply(FAA, 1:2, sum)
  Fec <- WAA * MatAA
  obj <- function(p) sum((log(colSums(NAA * exp(-Z * p) * Fec)) - log(SSB))^2)
  opt <- stats::optimize(obj, c(0, 1))
  Err <- max(abs(colSums(NAA * exp(-Z * opt$minimum) * Fec) / SSB - 1))
  if (Err > 1e-3)
    cli::cli_warn(c('!' = 'Could not reproduce the JJM spawning biomass (max relative error {.val {signif(Err, 3)}}).',
                    'i' = 'Check {.arg SpawnTimeFrac} and the weight and maturity-at-age.'))
  opt$minimum
}

# Beverton-Holt alpha and beta fitted to the JJM stock-recruitment curve
.JJMSRR <- function(rep) {
  Curve <- rep$stock_Rec_Curve_1
  if (is.null(Curve))
    cli::cli_abort('{.val stock_Rec_Curve_1} not found in the JJM report file', call = NULL)
  Curve <- Curve[Curve[, 1] > 0 & Curve[, 2] > 0, , drop = FALSE]
  S <- Curve[, 1]
  R <- Curve[, 2]
  fit <- stats::lm(I(S / R) ~ S)
  alpha <- 1 / stats::coef(fit)[[1]]
  beta <- stats::coef(fit)[[2]] * alpha
  Err <- max(abs(alpha * S / (1 + beta * S) / R - 1))
  if (Err > 1e-4)
    cli::cli_abort(c('x' = 'The JJM stock-recruitment curve is not a Beverton-Holt relationship (max relative error {.val {signif(Err, 3)}}).',
                     'i' = 'Only Beverton-Holt JJM models are currently supported.'),
                   call = NULL)
  list(Model = 'BevertonHolt', alpha = alpha, beta = beta)
}

.JJMData <- function(rep, Years, Ages, FleetNames, SurveyNames) {
  Data <- list()

  ## ---- Catch ----
  fleets <- seq_along(FleetNames)
  L <- vapply(fleets, function(f) {
    v <- rep[[paste0('Obs_catch_', f)]]
    if (is.null(v)) rep(NA_real_, length(Years)) else as.numeric(v)
  }, numeric(length(Years)))
  L <- matrix(L, length(Years), length(fleets), dimnames = list(Year = Years, Fleet = FleetNames))
  L[L <= 0] <- NA
  Data$Landings <- L

  ## ---- Indices ----
  inds <- sort(as.numeric(sub('Obs_Survey_', '', grep('^Obs_Survey_[0-9]+$', names(rep), value = TRUE))))
  if (length(inds)) {
    if (is.null(SurveyNames)) {
      SurveyNames <- if (!is.null(rep$Index_names)) trimws(as.character(rep$Index_names)) else paste0('Index', inds)
      SurveyNames <- SurveyNames[seq_along(inds)]
    }
    if (length(SurveyNames) != length(inds))
      cli::cli_abort('{.arg SurveyNames} must have length {length(inds)}', call = NULL)

    Value <- CV <- matrix(NA_real_, length(Years), length(inds),
                          dimnames = list(Year = Years, Index = SurveyNames))
    Obs <- list()
    for (i in seq_along(inds)) {
      d <- rep[[paste0('Obs_Survey_', inds[i])]]
      yr <- match(d[, 1], Years)
      Value[yr, i] <- d[, 2]
      CV[yr, i] <- d[, 4] / d[, 2] # column 4 is the observation SE

      Sel <- rep[[paste0('sel_ind_', inds[i])]]
      Sel <- .JJMYearMatrix(Sel, Years, paste0('sel_ind_', inds[i]))
      Sel <- t(Sel)
      dimnames(Sel) <- list(Age = Ages, Year = Years)

      Beta <- rep[[paste0('Q_power_Survey_', inds[i])]]
      Beta <- if (length(Beta) >= 2) Beta[2] else 1

      Obs[[SurveyNames[i]]] <- IndicesObs(Selectivity = AddDimension(Sel, 'Sim', pos = 1),
                                          Units = 'Biomass',
                                          Beta = if (abs(Beta - 1) > 1e-6) Beta else NULL)
    }
    Data$Survey <- list(Value = Value, CV = CV, Obs = Obs)
  }
  Data
}
