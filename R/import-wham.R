#' Import a WHAM Assessment into an Operating Model
#'
#' `ImportWHAM()` imports a stock assessment fitted with the Woods Hole
#' Assessment Model (`wham` R package, <https://github.com/timjmiller/wham>,
#' version 2.0 or later) and converts it into an operating model ([OM()]) with
#' [ImportAssess()]. The fitted model (the list returned by `wham::fit_wham()`)
#' is used directly; `wham` does not need to be installed.
#'
#' The numbers-at-age (`rep$NAA`), fishing mortality-at-age (`rep$FAA`),
#' natural mortality-at-age (`rep$MAA`), and predicted catch-at-age
#' (`rep$pred_CAA`) are taken from the fitted model, with the spawning
#' weight-at-age (`waa` at `waa_pointer_ssb`), maturity-at-age (`mature`), and
#' fleet weight-at-age (`waa` at `waa_pointer_fleets`) from the model data.
#' Spawning biomass is calculated at `fracyr_SSB` of the year. The last age
#' class is a plus group. Projection years added by `wham::project_wham()` are
#' not imported.
#'
#' Models with more than one stock, region, or season are not supported.
#'
#' ## Process error
#'
#' With recruitment random effects only (`NAA_re$sigma = "rec"`) or no random
#' effects, the numbers-at-age after the first age class follow from F and M,
#' and the OM reproduces the WHAM numbers-at-age with `ProcError = "none"`.
#' With random effects on all ages (`"rec+1"`), `ProcError = "N"` applies the
#' WHAM process error as deviations in the OM numbers-at-age
#' ([ProcessError()]), so the OM reproduces the numbers-at-age, catch-at-age
#' and F. The projection deviations have the WHAM standard deviation of each
#' age class (the marginal standard deviation, including AR(1)
#' autocorrelation in ages and years) and autocorrelation in years. The
#' default `ProcError = NULL` selects between these. See [ImportAssess()].
#'
#' ## Stock-recruitment relationship
#'
#' WHAM predicts the recruitment of the first age class in year \eqn{y} from
#' the spawning biomass in year \eqn{y - 1}, whatever the first age, so the OM
#' recruitment lag is one year (`SRR@SpawnLag = 1`). The recruitment model
#' (`recruit_model`) is imported as:
#'
#' - `3`, Beverton-Holt: \eqn{R = a S / (1 + b S)}, with the WHAM `a` and `b`
#'   as `alpha` and `beta`.
#' - `4`, Ricker: \eqn{R = a S e^{-b S}}.
#' - `2`, mean recruitment: constant recruitment \eqn{R_0} = the WHAM mean
#'   recruitment, as a [HockeyStick()] with the hinge at 0.1% of the unfished
#'   spawning biomass.
#' - `1`, random walk or fixed-effect recruitment: as for `2`, with
#'   \eqn{R_0} the mean historical recruitment.
#'
#' Stock-recruitment parameters that vary among years (e.g., with an
#' environmental covariate) are taken from the final historical year; the
#' historical recruitment deviations reproduce the WHAM recruitment.
#'
#' The projection recruitment deviations have the WHAM recruitment standard
#' deviation (the marginal standard deviation, including AR(1)
#' autocorrelation in years) and autocorrelation, unless `RecSD` or `RecAC`
#' are provided. Without recruitment random effects they are calculated from
#' the historical deviations. The projection deviations have a mean of 1, so
#' the stock-recruitment relationship gives the mean recruitment, as in WHAM
#' with process-error bias correction (`bias_correct_process = TRUE`).
#'
#' ## Data
#'
#' If `incData = TRUE`, the data used in the fit are added to `OM@Data`. Years
#' not used in the WHAM likelihood are `NA`. CVs are calculated from the WHAM
#' log-scale standard deviations (\eqn{CV = \sqrt{e^{\sigma^2} - 1}}).
#'
#' - Landings: aggregate catch by fleet (`agg_catch`).
#' - Survey: abundance indices (`agg_indices`), with units from
#'   `units_indices` (biomass or numbers), timing from `fracyr_indices`, and
#'   selectivity-at-age from the WHAM catchability-at-age (`rep$QAA`) relative
#'   to its maximum in each year. Index biomass is calculated with the stock
#'   weight-at-age.
#' - `LandingsAtAge` and `SurveyAtAge`: age compositions multiplied by the
#'   effective sample sizes (`catch_Neff`, `index_Neff`). Index compositions in
#'   biomass are converted to numbers with the index weight-at-age.
#'
#' @param x A fitted WHAM model, or a path to an `.rds` or `.rda`/`.RData`
#'   file containing one.
#' @param Name Character. Name of the OM. Defaults to the WHAM `model_name`.
#' @param StockName Character. Name of the stock. Defaults to the WHAM stock
#'   name.
#' @param FleetNames,IndexNames Optional character vectors of fleet and index
#'   names. Default the WHAM `fleet_names` and `index_names`.
#' @param WeightUnits Character. Units of the WHAM weight-at-age
#'   (`Weight@Units`). Default `"kg"`.
#' @param NumberUnits Numeric. Scale of the WHAM numbers-at-age (`SRR@Units`).
#'   Default `1000`. Used only for labels.
#' @param ProcError Character or `NULL`. See *Process error* and
#'   [ImportAssess()].
#' @param RecSD,RecAC Optional numeric. Standard deviation and lag-1
#'   autocorrelation of log recruitment deviations for the projections.
#' @param incData Logical. Include the observed data in `OM@Data`?
#' @param silent Logical. Suppress messages?
#' @param ... Additional arguments passed to [ImportAssess()], e.g., `nSim`,
#'   `pYear`, `Seed`, `MPStartYear`, `InterimAdvice`, `Interval`.
#'
#' @return An [om-class] object.
#' @seealso [Import()], [ImportAssess()], [CompareImport()]
#' @export
#' @seealso openMSE Technical Manual: [Importing WHAM](https://docs.openmse.com/om-import.html#sec-om-import-wham)
ImportWHAM <- function(x,
                       Name = NULL,
                       StockName = NULL,
                       FleetNames = NULL,
                       IndexNames = NULL,
                       WeightUnits = 'kg',
                       NumberUnits = 1000,
                       ProcError = NULL,
                       RecSD = NULL,
                       RecAC = NULL,
                       incData = TRUE,
                       silent = FALSE,
                       ...) {
  .WithImportError('ImportWHAM', Source = if (is.character(x)) x, {
    fit <- .GetWHAMFit(x)
    if (is.null(Name)) Name <- if (is.null(fit$model_name)) 'Imported WHAM Model' else fit$model_name
    if (is.null(ProcError))
      ProcError <- if (fit$input$data$NAA_re_model[1] == 2) 'N' else 'none'

    Assess <- .WHAM2AssessOutput(fit, Name = Name, StockName = StockName, FleetNames = FleetNames,
                                 IndexNames = IndexNames, WeightUnits = WeightUnits,
                                 NumberUnits = NumberUnits, RecSD = RecSD, RecAC = RecAC,
                                 incData = incData, Source = if (is.character(x)) x else NULL)

    PE <- .WHAMProcErrorSDAC(fit)
    if (ProcError == 'N' && !is.null(PE))
      Assess$ProcessError <- stats::setNames(list(PE), Assess$Stocks)

    ImportAssess(Assess, ProcError = ProcError, silent = silent, ...)
  })
}


# ---- Internal ----

.IsWHAMFit <- function(x) {
  is.list(x) && all(c('rep', 'input') %in% names(x)) && !is.null(x$input$data$n_ages)
}

.GetWHAMFit <- function(x) {
  if (is.character(x))
    x <- .GetFRASAMObject(x)
  if (!.IsWHAMFit(x))
    cli::cli_abort(c('x' = '{.arg x} is not a fitted WHAM model.',
                     'i' = 'Expected the list returned by {.fn wham::fit_wham}.'), call = NULL)
  d <- x$input$data
  if (is.null(d$n_stocks) || length(dim(x$rep$NAA)) != 4)
    cli::cli_abort(c('x' = 'WHAM models fitted with WHAM versions before 2.0 are not supported.',
                     'i' = 'Refit the model with WHAM 2.0 or later.'), call = NULL)
  Bad <- c(stocks = d$n_stocks, regions = d$n_regions, seasons = d$n_seasons)
  Bad <- Bad[Bad > 1]
  if (length(Bad))
    cli::cli_abort(c('x' = 'WHAM models with more than one stock, region, or season are not supported.',
                     'i' = 'This model has {paste(Bad, names(Bad), collapse = ", ")}.'), call = NULL)
  x
}

# Assessment output from a fitted WHAM (>= 2.0) model with one stock, region and season
.WHAM2AssessOutput <- function(fit, Name, StockName = NULL, FleetNames = NULL, IndexNames = NULL,
                               WeightUnits = 'kg', NumberUnits = 1000, RecSD = NULL, RecAC = NULL,
                               incData = TRUE, Source = NULL) {
  d <- fit$input$data
  r <- fit$rep
  Years <- as.numeric(fit$years)
  ny <- length(Years)
  Ages <- as.numeric(sub('\\+$', '', fit$ages.lab))
  if (is.null(StockName)) StockName <- if (is.null(fit$input$stock_names)) 'Stock' else fit$input$stock_names[1]
  FleetNames <- .WHAMNames(FleetNames, fit$input$fleet_names, d$n_fleets, 'Fleet', 'FleetNames')

  # [.., year, age] -> [Age, Year], model years only
  AgeYear <- function(m) {
    m <- t(m[seq_len(ny), , drop = FALSE])
    dimnames(m) <- list(Age = Ages, Year = Years)
    m
  }
  AgeYearFleet <- function(a) {
    a <- aperm(a[, seq_len(ny), , drop = FALSE], c(3, 2, 1))
    dimnames(a) <- list(Age = Ages, Year = Years, Fleet = FleetNames)
    a
  }

  NAA <- AgeYear(r$NAA[1, 1, , ])
  MAA <- AgeYear(r$MAA[1, 1, , ])
  WAA <- AgeYear(d$waa[d$waa_pointer_ssb[1], , ])
  MatAA <- AgeYear(d$mature[1, , ])
  SpawnTimeFrac <- .WHAMYearConstant(d$fracyr_SSB[seq_len(ny), 1], 'fracyr_SSB')

  SRR <- .WHAMSRR(fit, NAA, MAA, WAA * MatAA, SpawnTimeFrac)
  SD <- .WHAMRecSDAC(fit)
  SRR$SD <- if (is.null(RecSD)) SD$SD else RecSD
  SRR$AC <- if (is.null(RecAC)) SD$AC else RecAC

  Data <- if (incData) .WHAMData(fit, Ages, Years, FleetNames, IndexNames) else NULL

  Assess <- .AssessFromMatrices(NAA = NAA, FAA = AgeYearFleet(r$FAA), MAA = MAA, WAA = WAA,
                                MatAA = MatAA, WAAFleet = AgeYearFleet(d$waa[d$waa_pointer_fleets, , , drop = FALSE]),
                                CAA = AgeYearFleet(r$pred_CAA), SRR = SRR,
                                SpawnTimeFrac = SpawnTimeFrac, PlusGroup = TRUE,
                                WeightUnits = WeightUnits, NumberUnits = NumberUnits,
                                SBiomass = r$SSB[seq_len(ny), 1], Recruits = NAA[1, ],
                                Data = Data, StockName = StockName, FleetNames = FleetNames,
                                Framework = 'WHAM', Source = Source, Name = Name)
  Assess$SRR[[1]]$SpawnLag <- 1
  Assess$Version <- fit$wham_version
  Assess$Reported[[1]]$Landings <- array(r$pred_catch[seq_len(ny), , drop = FALSE], c(1, ny, length(FleetNames)),
                                         dimnames = list(Sim = 1, Year = Years, Fleet = FleetNames))
  Assess
}

.WHAMNames <- function(Names, Default, n, Prefix, Arg) {
  if (is.null(Names)) Names <- Default
  if (is.null(Names)) Names <- paste0(Prefix, seq_len(n))
  if (length(Names) != n)
    cli::cli_abort('{.arg {Arg}} must have length {n}', call = NULL)
  Names
}

# A WHAM value by year used as a scalar: the final year's value, with a warning if it varies
.WHAMYearConstant <- function(v, nm) {
  v <- as.numeric(v)
  if (diff(range(v)) > 1e-8)
    cli::cli_warn('WHAM {.field {nm}} varies among years; the final year value ({.val {signif(v[length(v)], 3)}}) is used.')
  v[length(v)]
}

.WHAMSRR <- function(fit, NAA, MAA, FecAA, SpawnTimeFrac) {
  d <- fit$input$data
  r <- fit$rep
  ny <- ncol(NAA)
  Model <- d$recruit_model[1]
  if (Model %in% c(3, 4)) {
    alpha <- .WHAMYearConstant(exp(r$log_SR_a[seq_len(ny), 1]), 'SR a')
    beta <- .WHAMYearConstant(exp(r$log_SR_b[seq_len(ny), 1]), 'SR b')
    return(list(Model = if (Model == 3) 'BevertonHolt' else 'Ricker', alpha = alpha, beta = beta))
  }
  if (!Model %in% c(1, 2))
    cli::cli_abort('WHAM recruitment model {.val {Model}} is not supported.', call = NULL)
  R0 <- if (Model == 2) exp(fit$parList$mean_rec_pars[1, 1]) else mean(NAA[1, ])
  if (Model == 1)
    cli::cli_alert_info('WHAM recruitment is a random walk or fixed effects; projected with constant mean recruitment {.val {signif(R0, 4)}}.')
  phi0 <- .AssessPhi0(list(PlusGroup = TRUE, SpawnTimeFrac = SpawnTimeFrac, FecAA = FecAA), M = MAA)
  list(Model = 'HockeyStick', R0 = R0, Shinge = 1e-3 * R0 * phi0, gamma = 0)
}

# Marginal SD and lag-1 autocorrelation of the WHAM log recruitment random effects
.WHAMRecSDAC <- function(fit) {
  d <- fit$input$data
  if (d$NAA_re_model[1] == 0) return(list(SD = NULL, AC = NULL))
  Rho <- -1 + 2 / (1 + exp(-fit$parList$trans_NAA_rho[1, 1, ]))
  RhoYear <- if (isTRUE(d$decouple_recruitment == 1)) Rho[3] else Rho[2]
  RhoAge <- if (isTRUE(d$decouple_recruitment == 1) || d$NAA_re_model[1] == 1) 0 else Rho[1]
  Sigma <- exp(fit$parList$log_NAA_sigma[1, 1, 1])
  list(SD = Sigma / sqrt((1 - RhoYear^2) * (1 - RhoAge^2)), AC = RhoYear)
}

# projection process error of ages after the first ("rec+1" models)
.WHAMProcErrorSDAC <- function(fit) {
  d <- fit$input$data
  if (d$NAA_re_model[1] != 2) return(NULL)
  Rho <- -1 + 2 / (1 + exp(-fit$parList$trans_NAA_rho[1, 1, ]))
  Sigma <- exp(as.numeric(fit$parList$log_NAA_sigma[1, 1, ]))
  SD <- Sigma / sqrt((1 - Rho[2]^2) * (1 - Rho[1]^2))
  SD[1] <- 0
  list(SD = SD, AC = Rho[2])
}

.WHAMData <- function(fit, Ages, Years, FleetNames, IndexNames) {
  d <- fit$input$data
  r <- fit$rep
  ny <- length(Years)
  yr <- seq_len(ny)
  CV <- function(sigma) sqrt(exp(sigma^2) - 1)
  Mask <- function(v, use) {
    v <- as.matrix(v)[yr, , drop = FALSE]
    v[as.matrix(use)[yr, , drop = FALSE] == 0 | !is.finite(v) | v <= 0] <- NA
    v
  }
  # [n, year, age] proportions x Neff [year, n] -> [Year, n, Age] counts
  Comp <- function(paa, use, Neff, nms) {
    out <- aperm(paa[, yr, , drop = FALSE], c(2, 1, 3)) * as.vector(as.matrix(Neff)[yr, , drop = FALSE])
    out[as.vector(as.matrix(use)[yr, , drop = FALSE] == 0) | is.na(out)] <- NA
    dimnames(out) <- list(Year = Years, Fleet = nms, Age = Ages)
    out
  }
  Data <- list()

  Landings <- Mask(d$agg_catch, d$use_agg_catch)
  dimnames(Landings) <- list(Year = Years, Fleet = FleetNames)
  Data$Landings <- Landings
  Data$LandingsCV <- CV(Landings * 0 + as.matrix(d$agg_catch_sigma)[yr, , drop = FALSE])
  if (any(d$use_catch_paa == 1))
    Data$LandingsAtAge <- Comp(d$catch_paa, d$use_catch_paa, d$catch_Neff, FleetNames)

  ni <- d$n_indices
  if (!ni) return(Data)
  IndexNames <- .WHAMNames(IndexNames, fit$input$index_names, ni, 'Index', 'IndexNames')
  Value <- Mask(d$agg_indices, d$use_indices)
  dimnames(Value) <- list(Year = Years, Index = IndexNames)
  Units <- ifelse(d$units_indices == 2, 'Number', 'Biomass')
  Timing <- vapply(seq_len(ni), \(i) {
    t <- d$fracyr_indices[yr, i][!is.na(Value[, i])]
    if (length(t)) stats::median(t) else stats::median(d$fracyr_indices[yr, i])
  }, numeric(1))
  Obs <- lapply(seq_len(ni), \(i) {
    Q <- t(r$QAA[i, yr, ])
    Sel <- sweep(Q, 2, apply(Q, 2, max), '/')
    dimnames(Sel) <- list(Age = Ages, Year = Years)
    IndicesObs(Selectivity = AddDimension(Sel, 'Sim', pos = 1), Units = Units[i])
  })
  names(Obs) <- IndexNames
  Data$Survey <- list(Value = Value, CV = CV(Value * 0 + as.matrix(d$agg_index_sigma)[yr, , drop = FALSE]),
                      Obs = Obs, Units = Units, Timing = Timing)

  if (any(d$use_index_paa == 1)) {
    paa <- d$index_paa
    for (i in which(d$units_index_paa == 1)) {
      W <- d$waa[d$waa_pointer_indices[i], , ]
      p <- paa[i, , ] / W
      paa[i, , ] <- p / rowSums(p)
    }
    Data$SurveyAtAge <- Comp(paa, d$use_index_paa, d$index_Neff, IndexNames)
  }
  Data
}
