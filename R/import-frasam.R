#' Import a frasam Assessment into an Operating Model
#'
#' `ImportFRASAM()` imports a stock assessment fitted with the `frasam` R
#' package (<https://github.com/ShotaNishijima/frasam>), a state-space
#' age-structured assessment model, and converts it into an operating model
#' ([OM()]) with [ImportAssess()]. The fitted object (class `sam`, as returned
#' by `frasam::sam()`, with elements `naa`, `faa`, `caa`, and `input`) is used
#' directly; `frasam` does not need to be installed.
#'
#' The numbers-at-age (`naa`), fishing mortality-at-age (`faa`), predicted
#' catch-at-age (`caa`), and the natural mortality, weight, and maturity-at-age
#' (`input$dat`) are taken from the fitted model. Weight-at-age is divided by
#' `WeightScale` (default `1000`, i.e., g to kg), so that with numbers in
#' millions, biomass is in thousand tonnes. Spawning biomass is calculated at
#' the beginning of the year (`SpawnTimeFrac = 0`), as in `frasam`.
#'
#' ## Process error
#'
#' `frasam` estimates process error in the survival of all age classes, so the
#' default `ProcError = "N"` applies it as deviations in the OM numbers-at-age
#' ([ProcessError()]), and the OM reproduces the `frasam` numbers-at-age,
#' catch-at-age and F. The projection deviations have the standard deviation
#' and autocorrelation of the historical deviations of each age class. See
#' [ImportAssess()].
#'
#' ## Stock-recruitment relationship
#'
#' The `frasam` stock-recruitment parameters (`rec.par`, \eqn{a} and \eqn{b})
#' are converted to the units of the OM. `frasam` predicts recruitment from
#' \eqn{S' = SSB / s}, the spawning biomass divided by `input$scale`
#' (\eqn{s}), in units of `input$scale_number` (\eqn{s_N}):
#'
#' - Beverton-Holt (`SR = "BH"`): \eqn{R / s_N = a S' / (1 + b S')}.
#' - Ricker (`"RI"`): \eqn{R / s_N = a S' e^{-b S'}}.
#' - Hockey-stick (`"HS"`): \eqn{R / s_N = a \min(S', b)}, imported as
#'   [HockeyStick()] with plateau \eqn{R_0 = s_N a b} and hinge \eqn{b}.
#' - Smooth hockey-stick (`"Mesnil"`, Mesnil and Rochet 2010):
#'   \eqn{R / s_N = (a/2) (S' + \sqrt{b^2 + \gamma^2/4} - \sqrt{(S' - b)^2 + \gamma^2/4})},
#'   with \eqn{\gamma} = `input$gamma`. Imported as [HockeyStick()] with plateau
#'   \eqn{R_0 = s_N (a/2) (b + \sqrt{b^2 + \gamma^2/4})}, hinge \eqn{b} and
#'   smoothing parameter \eqn{\gamma}.
#'
#' The `frasam` random walk, constant, and proportional recruitment models are
#' not supported.
#'
#' ## Data
#'
#' If `incData = TRUE`, the observed catch (sum of the observed catch-at-age
#' multiplied by weight-at-age, divided by `WeightScale`) and the abundance
#' indices are added to `OM@Data`. Index CVs are the `frasam` observation error
#' standard deviations (`sigma`). The index type (`input$abund`) determines the
#' index selectivity and units:
#'
#' - `"N"`: numbers of fish in ages `min.age` to `max.age`.
#' - `"SSB"`: spawning biomass.
#' - `"B"`: total biomass.
#' - `"Bf"`: biomass vulnerable to a fleet, with selectivity equal to the
#'   fishing mortality-at-age multiplied by the catch share at age
#'   (`input$catch_prop`), relative to its mean (`sel.def = "mean"`) or
#'   maximum across ages.
#'
#' The `frasam` catchability power (`b`) is the index `Beta`. Indices of other
#' types are imported as biomass indices with a warning.
#'
#' @param x A fitted `frasam` object, or a path to an `.rda`/`.RData` or
#'   `.rds` file containing one (or a list of them, in which case `Scenario`
#'   selects one).
#' @param Scenario Character or integer. Selects the fit when `x` is a list of
#'   `frasam` fits.
#' @param Name Character. Name of the OM. Defaults to `Scenario`.
#' @param StockName,FleetName Character. Names of the stock and fleet.
#' @param SurveyNames Optional character vector of index names. Defaults to
#'   the row names of `input$dat$index`, or `Index1`, `Index2`, ...
#' @param WeightScale Numeric. Weight-at-age is divided by this value. Default
#'   `1000` (g to kg).
#' @param NumberUnits Numeric. Scale of the `frasam` numbers-at-age
#'   (`SRR@Units`). Default `1e6` (millions of fish). Used only for labels.
#' @param ProcError Character. See [ImportAssess()]. Default `"N"`.
#' @param RecSD,RecAC Optional numeric. Standard deviation and lag-1
#'   autocorrelation of log recruitment deviations for the projections.
#'   Default calculated from the historical recruitment deviations.
#' @param incData Logical. Include observed catch and indices in `OM@Data`?
#' @param silent Logical. Suppress messages?
#' @param ... Additional arguments passed to [ImportAssess()], e.g., `nSim`,
#'   `pYear`, `Seed`, `MPStartYear`, `Interval`.
#'
#' @return An [om-class] object.
#' @seealso [Import()], [ImportAssess()], [CompareImport()]
#' @export
#' @seealso openMSE Technical Manual: [Import OM from a Stock Assessment](https://docs.openmse.com/om-import.html), [Process Error](https://docs.openmse.com/om-import.html#sec-om-import-procerror)
ImportFRASAM <- function(x,
                         Scenario = NULL,
                         Name = NULL,
                         StockName = 'Stock',
                         FleetName = 'Fishery',
                         SurveyNames = NULL,
                         WeightScale = 1000,
                         NumberUnits = 1e6,
                         ProcError = 'N',
                         RecSD = NULL,
                         RecAC = NULL,
                         incData = TRUE,
                         silent = FALSE,
                         ...) {
  .WithImportError('ImportFRASAM', Source = if (is.character(x)) x, {
    fit <- .GetFRASAMFit(x, Scenario)
    if (is.null(Name))
      Name <- if (!is.null(attr(fit, 'Scenario'))) attr(fit, 'Scenario') else 'Imported frasam Model'

    Assess <- .FRASAM2AssessOutput(fit, Name = Name, StockName = StockName, FleetName = FleetName,
                                   SurveyNames = SurveyNames, WeightScale = WeightScale,
                                   NumberUnits = NumberUnits, RecSD = RecSD, RecAC = RecAC,
                                   incData = incData, Source = if (is.character(x)) x else NULL)

    ImportAssess(Assess, ProcError = ProcError, silent = silent, ...)
  })
}


# ---- Internal ----

# Assessment output from a fitted frasam object
.FRASAM2AssessOutput <- function(fit, Name, StockName = 'Stock', FleetName = 'Fishery',
                                 SurveyNames = NULL, WeightScale = 1000, NumberUnits = 1e6,
                                 RecSD = NULL, RecAC = NULL, incData = TRUE, Source = NULL) {
  dat <- fit$input$dat
  Ages <- as.numeric(rownames(fit$naa))
  Years <- as.numeric(colnames(fit$naa))
  dnms <- list(Age = Ages, Year = Years)
  AgeYear <- function(m) {
    m <- as.matrix(m)
    dimnames(m) <- dnms
    m
  }

  NAA <- AgeYear(fit$naa)
  WAA <- AgeYear(dat$waa) / WeightScale
  WAAFleet <- if (!is.null(dat$waa.catch)) AgeYear(dat$waa.catch) / WeightScale else WAA
  PlusGroup <- if (!is.null(fit$input$plus.group)) isTRUE(fit$input$plus.group) else TRUE

  SRR <- .FRASAMSRR(fit, WeightScale)
  SRR$SD <- RecSD
  SRR$AC <- RecAC

  Data <- if (incData) .FRASAMData(fit, Ages, Years, FleetName, SurveyNames, WeightScale) else NULL

  .AssessFromMatrices(NAA = NAA, FAA = AgeYear(fit$faa), MAA = AgeYear(dat$M), WAA = WAA,
                      MatAA = AgeYear(dat$maa), WAAFleet = WAAFleet, CAA = AgeYear(fit$caa),
                      SRR = SRR, SpawnTimeFrac = 0, PlusGroup = PlusGroup,
                      WeightUnits = 'kg', NumberUnits = NumberUnits,
                      SBiomass = colSums(as.matrix(fit$ssb)) / WeightScale, Recruits = NAA[1, ],
                      Data = Data, StockName = StockName, FleetNames = FleetName,
                      Framework = 'frasam', Source = Source, Name = Name)
}

.GetFRASAMObject <- function(file) {
  if (!file.exists(file))
    cli::cli_abort('File not found: {.file {file}}', call = NULL)
  if (grepl('[.]rds$', file, ignore.case = TRUE))
    return(readRDS(file))
  e <- new.env()
  nms <- load(file, envir = e)
  if (length(nms) > 1)
    cli::cli_abort('{.file {file}} contains more than one object: {.val {nms}}', call = NULL)
  e[[nms]]
}

.GetFRASAMFit <- function(x, Scenario = NULL) {
  if (is.character(x))
    x <- .GetFRASAMObject(x)

  if (!.IsFRASAMFit(x) && is.list(x)) {
    if (is.null(Scenario))
      cli::cli_abort(c('x' = '{.arg x} is a list of {length(x)} frasam fits. Use {.arg Scenario} to select one.',
                       'i' = 'Available: {.val {names(x)}}'), call = NULL)
    if (is.character(Scenario) && !Scenario %in% names(x))
      cli::cli_abort(c('x' = 'Scenario {.val {Scenario}} not found.',
                       'i' = 'Available: {.val {names(x)}}'), call = NULL)
    nm <- if (is.character(Scenario)) Scenario else names(x)[Scenario]
    x <- x[[Scenario]]
    attr(x, 'Scenario') <- nm
  }

  if (!.IsFRASAMFit(x))
    cli::cli_abort(c('x' = '{.arg x} is not a fitted {.pkg frasam} object.',
                     'i' = 'Expected an object returned by {.fn frasam::sam}.'),
                   call = NULL)
  x
}

.IsFRASAMFit <- function(x) {
  inherits(x, 'sam') && all(c('naa', 'faa', 'caa', 'input') %in% names(x))
}

.FRASAMSRR <- function(fit, WeightScale) {
  SR <- fit$SR
  Model <- switch(SR, BH = 'BevertonHolt', RI = 'Ricker', HS = 'HockeyStick', Mesnil = 'HockeyStick',
                  cli::cli_abort(c('x' = 'frasam recruitment model {.val {SR}} is not currently supported.',
                                   'i' = 'Supported: {.val {c("BH", "RI", "HS", "Mesnil")}}'), call = NULL))
  a <- exp(fit$par_list$rec_loga[[1]])
  b <- exp(fit$par_list$rec_logb[[1]])
  scale <- if (!is.null(fit$input$scale)) fit$input$scale else 1
  scaleN <- if (!is.null(fit$input$scale_number)) fit$input$scale_number else 1
  # SSB_frasam = SSB_OM * WeightScale; R_frasam / scaleN = f(SSB_frasam / scale)
  k <- WeightScale / scale

  if (Model == 'HockeyStick') {
    # hinge b and smoothing gamma in scaled spawning biomass; plateau (a/2)(b + sqrt(b^2 + gamma^2/4))
    gamma <- if (SR == 'Mesnil') fit$input$gamma else 0
    R0 <- scaleN * a / 2 * (b + sqrt(b^2 + gamma^2 / 4))
    return(list(Model = Model, R0 = R0, Shinge = b / k, gamma = gamma / k))
  }
  list(Model = Model, alpha = scaleN * a * k, beta = b * k)
}

.FRASAMData <- function(fit, Ages, Years, FleetName, SurveyNames, WeightScale) {
  dat <- fit$input$dat
  Data <- list()

  ## ---- Catch ----
  W <- if (!is.null(dat$waa.catch)) dat$waa.catch else dat$waa
  CB <- colSums(as.matrix(dat$caa) * as.matrix(W)) / WeightScale
  CB[CB <= 0] <- NA
  Data$Landings <- matrix(CB, ncol = 1, dimnames = list(Year = Years, Fleet = FleetName))

  ## ---- Indices ----
  Index <- as.matrix(dat$index)
  if (!length(Index)) return(Data)
  nInd <- nrow(Index)
  if (is.null(SurveyNames)) {
    SurveyNames <- rownames(Index)
    if (is.null(SurveyNames) || all(SurveyNames == as.character(seq_len(nInd))))
      SurveyNames <- paste0('Index', seq_len(nInd))
  }
  if (length(SurveyNames) != nInd)
    cli::cli_abort('{.arg SurveyNames} must have length {nInd}', call = NULL)

  Value <- t(Index)
  dimnames(Value) <- list(Year = Years, Index = SurveyNames)
  CV <- Value
  CV[] <- rep(fit$sigma[seq_len(nInd)], each = length(Years))
  CV[is.na(Value)] <- NA

  abund <- fit$input$abund
  minA <- fit$input$min.age
  maxA <- fit$input$max.age
  catch_prop <- fit$input$catch_prop
  FAA <- as.matrix(fit$faa)
  Power <- fit$b

  Obs <- list()
  for (i in seq_len(nInd)) {
    type <- abund[i]
    Ages_i <- Ages[Ages >= minA[i] & Ages <= maxA[i]]
    SelAge <- stats::setNames(as.numeric(Ages %in% Ages_i), Ages)

    ind <- switch(type,
      N = IndicesObs(Selectivity = SelAge, Units = 'Number'),
      SSB = IndicesObs(Selectivity = 'SBiomass', Units = 'Biomass'),
      B = IndicesObs(Selectivity = SelAge, Units = 'Biomass'),
      Bf = {
        Share <- if (!is.null(catch_prop)) catch_prop[, , i + 1] else 1
        S <- FAA * Share
        S <- S * SelAge
        # frasam selectivity is F relative to the mean (sel.def = 'mean') or max
        # F across ages
        SelDef <- if (is.null(fit$input$sel.def)) 'max' else fit$input$sel.def
        Max <- if (SelDef == 'mean') {
          apply(S[Ages %in% Ages_i, , drop = FALSE], 2, mean)
        } else {
          apply(S, 2, max)
        }
        S <- sweep(S, 2, Max, '/')
        # years with no catch share use the selectivity of the closest year
        Has <- which(Max > 0)
        for (y in which(!Max > 0))
          S[, y] <- S[, Has[which.min(abs(Has - y))]]
        dimnames(S) <- list(Age = Ages, Year = Years)
        IndicesObs(Selectivity = AddDimension(S, 'Sim', pos = 1), Units = 'Biomass')
      },
      {
        cli::cli_warn('Index {.val {SurveyNames[i]}} type {.val {type}} is not supported; imported as a biomass index.')
        IndicesObs(Selectivity = SelAge, Units = 'Biomass')
      })
    if (!is.null(Power) && abs(Power[i] - 1) > 1e-6)
      ind@Beta <- Power[i]
    Obs[[SurveyNames[i]]] <- ind
  }
  Data$Survey <- list(Value = Value, CV = CV, Obs = Obs)
  Data
}
