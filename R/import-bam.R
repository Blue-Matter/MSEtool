#' Import BAM Output into an Operating Model
#'
#' Imports output from the Beaufort Assessment Model
#' ([BAM](https://repository.library.noaa.gov/view/noaa/4847)) and converts it
#' into an operating model ([OM()]) object. Stock and fleet objects are populated
#' from BAM parameters and time series, including selectivity, retention,
#' discard mortality, recruitment deviations, and stock-recruitment
#' relationships.
#'
#' The numbers-at-age in the first historical year are the equilibrium unfished
#' numbers-at-age multiplied by `SRR@RecDevInit` (the BAM initial-age
#' deviations, `log.Nage.dev`) and `Depletion@Misc$InitialAtAge` (the remaining
#' age-specific depletion, e.g. from initial fishing mortality). The dynamic
#' unfished conditions start from the equilibrium unfished numbers-at-age
#' multiplied by `SRR@RecDevInit` only.
#'
#' Each retained fleet in the BAM output becomes an OM fleet, with its discard
#' fishing mortality (`F.<fleet>.D`, or the series named in `DiscFleets`)
#' included as discards. A discard fleet that does not match a retained fleet by
#' name becomes a separate OM fleet with no retention, with a warning that
#' includes the most likely retained fleet (if any). Changes to the retained
#' fleets in the projections do not affect these discards. Use `DiscFleets` to
#' link them, or give the fleet a rate in `DiscMortDF` to keep it separate
#' without the warning.
#'
#' BAM discard fishing mortality applies to dead discards. Fleets with discards
#' but no matching discard mortality rate in the BAM output have a rate of 1
#' (all discards die), with a warning that includes the most likely rates.
#'
#' The selectivity of a fleet is the BAM series of the same name. For fleets
#' with no such series, it is the series (or combination of series) that
#' reproduces the total mortality-at-age in the BAM output. A warning is given
#' if the fishing mortality of the fleets does not sum to the total mortality.
#'
#' `OM@maxF` is increased above its default if the total apical fishing
#' mortality across fleets in the BAM output exceeds it.
#'
#' `ImportBAM()` stops with an error that lists every feature of the BAM output
#' it does not support: units of length, weight or recruitment other than those
#' listed in the error, missing outputs, and weight-at-age or reproductive
#' output that varies by year.
#'
#' The BAM estimates and reported time series used to build the OM are stored
#' in `OM@Misc$Assessment`; use [CompareImport()] to check that the OM
#' reproduces the assessment.
#'
#' @param Stock Character string matching a stock name available in `bamExtras`
#'   (e.g., `'Red Snapper'`), or a list of BAM output objects containing
#'   elements `rdat` and `dat`.
#' @param nSim Integer. Number of simulations. Default `48`.
#' @param pYear Integer. Number of projection years. Default `30`.
#' @param StockName Optional character string to override the species name taken
#'   from the BAM output.
#' @param Source Optional. Character string specifying the source (usually 
#' a link) for the OM.
#' @param DiscMortDF Optional data.frame with columns `Fleet`, `Value`, and
#'   `Year` specifying discard mortality rates by fleet and time block. Fleets
#'   that are not included have the values in the BAM parameters.
#'   
#' @param DiscFleets Optional named character vector mapping retain fleet names
#'   to their corresponding discard fleet names in the BAM output, for cases
#'   where naming conventions differ (e.g., `c(rHBs = "F.rHDs.D")`).
#'   
#' @param DiscSelFleets Optional named character vector mapping retain fleet
#'   names to the selectivity series to use for discards (e.g.,
#'   `c(rGN = "sel.m.rHB.D")`).
#'   
#' @param RetSelFleets Optional named character vector mapping retain fleet
#'   names to alternative retention selectivity series.
#'   
#' @param incData Logical. Include `Data` in the input? Default = `TRUE`
#' @param SurveyNames A character vector of user-facing names for the indices
#'   in `BAMdata` that do not match a fleet name. Must have the same length as
#'   the number of these indices. Use
#'   this to override the default names derived from column names. 
#'   Used by [ImportBAMData()].
#' @param UnitsLandings Optional named character vector (or list) of landings
#'   units by fleet, with names matching the OM fleet names. Each element must
#'   be one of:
#'   - `"1000 lb"` — values will be converted from thousands of pounds to kg.
#'   - `"1000 n"` — values will be multiplied by 1,000 (number in thousands).
#'   Fleets not named here have their units detected from the BAM output.
#'   Used by [ImportBAMData()].
#' @param UnitsDiscards Optional named character vector (or list) of discard
#'   units by fleet, following the same convention as `UnitsLandings`.
#'   Used by [ImportBAMData()].
#'     
#' @param MPStartYear Numeric or `NULL`. First calendar year in which MPs are
#'   applied; see [OM()]/[om-class]. Default `NULL`.
#' @param InterimAdvice A `data.frame` or `NULL`. Fixed or stochastic
#'   TAC/Effort values for years before `MPStartYear`; see [InterimAdvice()].
#'   Default `NULL`.
#' @param populate Logical. If `TRUE` (default), calls [PopulateOM()] to
#'   populate the OM after construction.
#'
#' @param Seed Integer. Random number seed for the OM (`OM@Seed`), used for all
#'   stochastic values generated when the OM is populated (e.g., recruitment
#'   deviations, observation and implementation error, values sampled from
#'   parameter ranges) and for the random draws made in [Simulate()] and
#'   [Project()]. OMs imported with the same `Seed` share these random draws;
#'   use a different `Seed` for each OM (or each batch of OMs) to obtain
#'   independent draws. Default `101`.
#' @param silent Logical. If `TRUE`, suppresses console messages. Default
#'   `FALSE`.
#'
#' @return `ImportBAM()` returns a populated OM object. `GetBAMOutput()` returns
#'   a BAM output list of class `BAMdata` (for `type = 'rdat'`).
#'   `ListBAMStocks()` returns a character vector of available stock names.
#'
#' `ImportBAM()` requires the `bamExtras` package, which can be installed with
#' `pak::pkg_install('nikolaifish/bamExtras')`.
#'
#' The `DiscMortDF` argument accepts a data.frame with columns:
#' \describe{
#'   \item{Fleet}{Fleet name in the OM, including discard-only fleets.}
#'   \item{Value}{Discard mortality rate (greater than 0, up to 1).}
#'   \item{Year}{The year which the value takes effect (i.e., the
#'     value applies to all years after this year). Years before the first
#'     value for a fleet have that value.}
#' }
#'
#' When `DiscFleets`, `DiscSelFleets`, or `RetSelFleets` are provided, they
#' should be named character vectors where names are the retain fleet names and
#' values are the corresponding BAM fleet/selectivity names to use instead of
#' the defaults.
#' 
#' @seealso [Import()], [CompareImport()], [ImportBAMData()]
#'
#' @export
#' @seealso openMSE Technical Manual: [Importing BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)
ImportBAM <- function(Stock='Red Snapper',     
                      nSim=48,
                      pYear=30,
                      StockName=NULL,
                      Source=NULL,
                      DiscMortDF=NULL,
                      DiscFleets=NULL,
                      DiscSelFleets=NULL,
                      RetSelFleets=NULL,
                      incData = TRUE,
                      SurveyNames=NULL,
                      UnitsLandings=NULL,
                      UnitsDiscards=NULL,
                      MPStartYear=NULL,
                      InterimAdvice=NULL,
                      populate=TRUE,
                      silent=FALSE,
                      Seed=101) {
  StockLabel <- if (is.character(Stock)) Stock else if (is.list(Stock)) Stock$info$species %||% Stock$rdat$info$species
  .WithImportError('ImportBAM', Source = StockLabel, {
    CheckPackage('bamExtras', pkg.path="pak::pkg_install('nikolaifish/bamExtras')")

    BAMdata <- GetBAMOutput(Stock)
    .CheckBAMOutput(BAMdata)

    if (!is.null(StockName))
      BAMdata$info$species <- StockName

    if (!silent) {
      cli::cli_h3('Importing OM from {.href [BAM](https://repository.library.noaa.gov/view/noaa/4847)} Output')
      cli::cli_ul()
      cli::cli_li('Name: {.val {BAMdata$info$title}}')
      cli::cli_li('Species: {.val {BAMdata$info$species}}')
      cli::cli_li('Years: {.val {BAMdata$parms$styr} - {BAMdata$parms$endyr}}')
      cli::cli_end()
    }

    Assess <- .BAM2AssessOutput(Stock, BAMdata, DiscMortDF, DiscFleets, DiscSelFleets, RetSelFleets, silent)

    OM <- ImportAssess(Assess,
                       nSim = nSim,
                       pYear = pYear,
                       Source = Source,
                       MPStartYear = MPStartYear,
                       InterimAdvice = InterimAdvice,
                       Seed = Seed,
                       populate = FALSE,
                       silent = TRUE)

    if (incData) {
      if (!silent) cli::cli_alert("Importing Data")
      OM <- ImportBAMData(OM,
                          BAMdata,
                          SurveyNames   = SurveyNames,
                          UnitsLandings = UnitsLandings,
                          UnitsDiscards = UnitsDiscards,
                          DiscFleets    = DiscFleets)
      OM <- .BAMReportedCatch(OM, BAMdata)
    }

    if (populate)
      OM <- PopulateOM(OM, silent = TRUE)

    OM
  })
}


#' @rdname ImportBAM
#'
#' @param type Character. Format of BAM output to retrieve: `'rdat'`
#'   (default) returns the R data object; `'dat'` returns the raw input data.
#'
#' @export
GetBAMOutput <- function(Stock='Red Snapper', type=c('rdat', 'dat')) {
  type <- match.arg(type)
  
  if (inherits(Stock, 'BAMdata'))
    return(Stock)
  
  if (!is.list(Stock) && !is.character(Stock))
    cli::cli_abort("`Stock` must be a character string matching a stock in `bamExtras` or a list of BAM output objects")
  
  if (inherits(Stock, 'character')) {
    stockName <- gsub(' ', '',Stock)
    BAMdata <- try(eval(parse(text=paste0('bamExtras::',paste0(type, '_', stockName)))), silent=TRUE)
    if (inherits(BAMdata, 'try-error'))
      cli::cli_abort(c('Could not import {.val {Stock}} from `bamExtras`',
                       'x'=BAMdata,
                       'i'='Valid stocks in `bamExtras` are: {.val {ListBAMStocks()}}')
      )
    
    class(BAMdata) <- 'BAMdata'
    return(BAMdata)
  }
  
  if (is.list(Stock)) {
    nms <- names(Stock)
    if (!all(c('rdat', 'dat') %in% nms)) {
      cli::cli_abort(c('`Stock` is a list but does not appear to be valid BAM output',
                       'i'='Could not find elements `rdat` and `dat` in list names')
      )
    }
    BAMdata <- Stock[[type]]
    if (type=='rdat')
      class(BAMdata) <- 'BAMdata'
    return(BAMdata)
  }
  
  cli::cli_abort("Function terminated without returning object. Is `Stock` a character string or a list of BAM output objects?")
}


#' @rdname ImportBAM
#' @export
ListBAMStocks <- function(type=c('rdat', 'dat')) {
  type <- match.arg(type)
  type <- paste0(type,'_')
  d <- utils::data(package = "bamExtras")
  nms <- d$results[,3]
  val_nms <- nms[grepl(type, nms)]
  gsub(type, '', val_nms)
}




# BAM output that ImportBAM cannot represent; all problems are reported at once
.CheckBAMOutput <- function(BAMdata) {
  Problems <- character(0)
  Units <- list(units.length = c('mm', 'inch'), units.weight = c('kg', 'lb', 'lb (gutted)'),
                units.rec = 'number fish')
  for (nm in names(Units)) {
    Value <- BAMdata$info[[nm]]
    if (is.null(Value) || !Value %in% Units[[nm]])
      Problems <- c(Problems, cli::format_inline(
        '{.code info${nm}} is {.val {Value %||% "missing"}}; supported: {.val {Units[[nm]]}}.'))
  }
  Missing <- setdiff(c('age', 'weight', 'length.cv', 'M'), names(BAMdata$a.series))
  if (!any(c('mat.female', 'mat.fem.endyr') %in% names(BAMdata$a.series)))
    Missing <- c(Missing, 'mat.female')
  if (length(Missing))
    Problems <- c(Problems, cli::format_inline('{.code a.series} has no {.field {Missing}} column{?s}.'))
  Missing <- setdiff(c('styr', 'endyr', 'Linf', 'K', 't0', 'spawn.time', 'R.virgin.bc'), names(BAMdata$parms))
  if (length(Missing))
    Problems <- c(Problems, cli::format_inline('{.code parms} has no {.field {Missing}}.'))
  Missing <- c('N.age', 't.series', 'eq.series')[vapply(c('N.age', 't.series', 'eq.series'),
                                                        \(nm) is.null(BAMdata[[nm]]), logical(1))]
  if (length(Missing))
    Problems <- c(Problems, cli::format_inline('The output has no {.field {Missing}}.'))

  VariesByYear <- function(Num, Den) {
    if (is.null(Num) || is.null(Den)) return(FALSE)
    Years <- intersect(rownames(Num), rownames(Den))
    PerFish <- Num[Years, , drop = FALSE] / Den[Years, , drop = FALSE]
    Range <- apply(PerFish, 2, \(x) diff(range(x[is.finite(x)])) / max(abs(x[is.finite(x)]), 1e-300))
    any(Range > 1e-4, na.rm = TRUE)
  }
  if (VariesByYear(BAMdata$B.age, BAMdata$N.age))
    Problems <- c(Problems, cli::format_inline('Weight-at-age ({.code B.age / N.age}) varies by year.'))
  if (VariesByYear(BAMdata$SSB.age.pred, BAMdata$N.age.spawn))
    Problems <- c(Problems, cli::format_inline('Reproductive output at age ({.code SSB.age.pred}) varies by year.'))

  if (length(Problems))
    cli::cli_abort(c('x' = 'The BAM output has features that {.fn ImportBAM} does not support:',
                     stats::setNames(.EscapeBraces(Problems), rep('*', length(Problems)))),
                   call = NULL)
  invisible(BAMdata)
}

# Assessment output from BAM output
.BAM2AssessOutput <- function(Stock, BAMdata, DiscMortDF = NULL, DiscFleets = NULL,
                              DiscSelFleets = NULL, RetSelFleets = NULL, silent = TRUE) {
  HistYears <- BAMdata$parms$styr:BAMdata$parms$endyr
  nYear <- length(HistYears)
  StockName <- BAMdata$info$species

  AgeSeries <- BAMdata$a.series
  AgeClasses <- AgeSeries$age
  nAgeClasses <- length(AgeClasses)
  ByStock <- function(value) MakeNamedList(StockName, value)
  AtAge <- function(v) array(v, dim = c(1, nAgeClasses, 1),
                             dimnames = list(Sim = 1, Age = AgeClasses, Year = HistYears[1]))

  Linf <- BAMdata$parms$Linf[1]
  if (BAMdata$info$units.length == 'inch')
    Linf <- inch2mm(Linf)
  LengthObj <- Length(Pars = list(Linf = Linf, K = BAMdata$parms$K[1], t0 = BAMdata$parms$t0[1]),
                      Units = 'mm',
                      CVatAge = AgeSeries$length.cv,
                      Timing = 0.5)

  WeightAtAge <- AgeSeries$weight
  if (BAMdata$info$units.weight != 'kg')
    WeightAtAge <- lb2kg(WeightAtAge)

  if (is.null(AgeSeries$mat.male)) {
    MaturityAtAge <- AgeSeries$mat.female
  } else {
    if (is.null(AgeSeries$mat.female))
      AgeSeries$mat.female <- AgeSeries$mat.fem.endyr
    MaturityAtAge <- c(AgeSeries$mat.female * AgeSeries$prop.female +
                         AgeSeries$mat.male * (1 - AgeSeries$prop.female))
  }

  ## ---- SRR ----
  h <- if (is.null(BAMdata$parms[['BH.steep']])) 0.99 else BAMdata$parms[['BH.steep']]
  R0 <- BAMdata$parms[['R.virgin.bc']]
  SD <- BAMdata$parms[['R.sigma.logdevs']]
  AC <- stats::acf(BAMdata$t.series$logR.dev, lag.max = 1, plot = FALSE, na.action = stats::na.pass)$acf[2]
  # no estimated recruitment deviations
  if (!is.finite(AC)) {
    AC <- 0
    SD <- BAMdata$parms[['R.sigma.par']] %||% SD
  }

  N.age <- BAMdata$N.age
  InitRecDevs <- .GetBAMInitRecDevs(BAMdata, AgeClasses)

  SSB0 <- BAMdata$eq.series$SSB.eq[1]
  RecruitsHistEq <- BevertonHolt(.GetBAMSpawnOutput(BAMdata)[1:nYear], SSB0, R0, h)
  recruits <- N.age[, 1]
  rowInd <- match(HistYears, names(recruits))
  ageRec <- min(as.numeric(colnames(N.age)))
  if (ageRec > 0) {
    RecruitsHistEq <- c(rep(BAMdata$eq.series$R.eq[1], ageRec), RecruitsHistEq)
    RecruitsHistEq <- RecruitsHistEq[rowInd]
  }
  RecDevHist <- recruits[rowInd] / RecruitsHistEq
  # first-year age-0 numbers come from the unfished initial vector, not the SRR
  if (ageRec == 0)
    RecDevHist[1] <- N.age[1, 1] / R0

  SRRList <- list(Model = 'BevertonHolt',
                  Pars = list(h = h, R0 = R0),
                  SD = SD,
                  AC = AC,
                  SpawnTimeFrac = BAMdata$parms$spawn.time,
                  RecDevHist = RecDevHist,
                  RecDevInit = InitRecDevs[-1])

  NAA <- t(N.age[rowInd, , drop = FALSE])
  dimnames(NAA) <- list(Age = AgeClasses, Year = HistYears)

  ## ---- Fleets ----
  Fleet <- .BAM2AssessFleet(Stock, BAMdata, HistYears, AgeClasses, DiscMortDF, DiscFleets,
                            DiscSelFleets, RetSelFleets, silent)

  YearArray <- function(v) array(v, c(1, nYear), dimnames = list(Sim = 1, Year = HistYears))
  Reported <- list(Recruits = YearArray(recruits[rowInd]),
                   SProduction = YearArray(.GetBAMSpawnOutput(BAMdata)[match(HistYears, BAMdata$t.series$year)]))
  B <- .BAMBiomassKg(BAMdata)
  if (!is.null(B)) {
    B <- B[match(HistYears, BAMdata$t.series$year)]
    Reported$Biomass <- YearArray(B)
  }

  .AssessOutput(Name = paste(BAMdata$info$title, BAMdata$info$species),
                Framework = 'BAM',
                Years = HistYears,
                Stocks = StockName,
                Fleets = Fleet$Names,
                Units = list(Weight = 'kg', Fecundity = BAMdata$info$units.ssb, Number = 1, Length = 'mm'),
                Ages = ByStock(Ages(MinAge = min(AgeClasses), MaxAge = max(AgeClasses))),
                NaturalMortality = ByStock(AtAge(AgeSeries$M)),
                Weight = ByStock(AtAge(WeightAtAge)),
                Maturity = ByStock(AtAge(MaturityAtAge)),
                Fecundity = ByStock(AtAge(AgeSeries$reprod)),
                Length = ByStock(LengthObj),
                SRR = ByStock(SRRList),
                Fleet = ByStock(Fleet$Fleet),
                Number = ByStock(.AssessToArray(NAA)),
                Reported = ByStock(Reported))
}

# BAM total biomass in kg
.BAMBiomassKg <- function(BAMdata) {
  B <- BAMdata$t.series$B
  if (is.null(B)) return(NULL)
  switch(BAMdata$info$units.biomass,
         '1000 lb' = lb2kg(B * 1000),
         'metric tons' = B * 1000,
         NULL)
}

# Predicted landings and discards by fleet (in the units of OM@Data), stored
# as the reported catch in the assessment reference
.BAMReportedCatch <- function(OM, BAMdata) {
  if (is.null(OM@Misc$Assessment)) return(OM)
  Years <- as.numeric(OM@Misc$Assessment$Years)
  st <- OM@Misc$Assessment$Stocks
  Data <- OM@Data[[1]]
  Catch <- function(catchData, prefix) {
    if (is.null(catchData@Value)) return(NULL)
    pr <- .BAMPredictedCatch(BAMdata, catchData, prefix)
    pr <- pr[match(Years, as.numeric(rownames(pr))), , drop = FALSE]
    out <- array(pr, c(1, dim(pr)), dimnames = list(Sim = 1, Year = Years, Fleet = colnames(pr)))
    attr(out, 'Units') <- stats::setNames(as.character(catchData@Units), catchData@Name)
    out
  }
  OM@Misc$Assessment$Reported[[st]]$Landings <- Catch(Data@Landings, 'L')
  OM@Misc$Assessment$Reported[[st]]$Discards <- Catch(Data@Discards, 'D')
  OM
}

# Spawning output with each year's Z (BAM uses Z.initial for the first year)
.GetBAMSpawnOutput <- function(BAMdata) {
  SSB <- BAMdata$t.series$SSB
  N <- BAMdata$N.age
  Z <- BAMdata$Z.age
  if (is.null(N) || is.null(Z) || !identical(colnames(N), colnames(Z)))
    return(SSB)
  yr <- intersect(rownames(N), rownames(Z))
  Calc <- rowSums(N[yr, , drop = FALSE] * exp(-Z[yr, , drop = FALSE] * BAMdata$parms$spawn.time) *
                    rep(BAMdata$a.series$reprod, each = length(yr)))
  ind <- match(yr, as.character(BAMdata$t.series$year))
  Later <- utils::tail(seq_along(ind), -1)
  if (any(is.na(ind)) || !isTRUE(all(abs(Calc[Later] / SSB[ind[Later]] - 1) < 1e-4)))
    return(SSB)
  SSB[ind] <- Calc
  SSB
}

.GetBAMInitRecDevs <- function(BAMdata, AgeClasses) {
  dev <- rep(1, length(AgeClasses))
  avec <- BAMdata$parm.avec
  if (!is.null(avec$age) && !is.null(avec$log.Nage.dev)) {
    ind <- match(avec$age, AgeClasses)
    val <- exp(avec$log.Nage.dev)
    ok <- !is.na(ind) & is.finite(val)
    dev[ind[ok]] <- val[ok]
  }
  dev
}

# `F.<fleet>.D` series of each fleet in `DiscFleets`
.BAMDiscardSeries <- function(DiscFleets) {
  if (is.null(DiscFleets)) return(NULL)
  Series <- FixFleetNames(sub('^F[.]', '', as.character(unlist(DiscFleets))))
  stats::setNames(paste0('F.', sub('[.]D$', '', Series), '.D'), names(DiscFleets))
}

# Discard mortality rates in the BAM output. `Year` is NA for a time block with no known years
.GetBAMDiscardRates <- function(Stock, BAMdata, Years) {
  Values <- BAMdata$parms[grep('D.mort.', names(BAMdata$parms), fixed = TRUE)]
  Labels <- gsub('[0-9]+', '', sub('D.mort.', '', names(Values), fixed = TRUE))
  Rates  <- data.frame(Fleet = Labels, Value = as.numeric(unlist(Values)),
                       Year = rep(Years[1] - 1, length(Values)))
  Later  <- duplicated(Labels)
  if (!any(Later)) return(Rates)

  Rates$Year[Later] <- NA
  RawData <- unlist(GetBAMOutput(Stock, 'dat'))
  if (!is.character(RawData)) return(Rates)
  Start <- grep('discard mortality', RawData)
  End   <- grep('#Discard mortality', RawData)
  if (length(Start) == 1 && length(End) == 1 && End - Start - 1 == sum(Later))
    Rates$Year[Later] <- suppressWarnings(as.numeric(substr(RawData[(Start + 1):(End - 1)], 1, 4)))
  Rates
}

# Discard mortality [Age, Year, Fleet]. `DiscSeries`: discard F series of each fleet (NA if none)
.GetBAMDiscardMortality <- function(Stock, BAMdata, Years, AgeClasses, DiscSeries, DiscOnly, DiscMortDF = NULL) {
  Fleets <- names(DiscSeries)

  if (!is.null(DiscMortDF)) {
    if (!all(c('Fleet', 'Value', 'Year') %in% colnames(DiscMortDF)))
      cli::cli_abort(c('x' = 'Incorrect or missing columns in `DiscMortDF`',
                       'i' = 'Columns must be {.val {c("Fleet", "Value", "Year")}}'),
                     call = NULL)
    if (!all(DiscMortDF$Fleet %in% Fleets))
      cli::cli_abort(c('x' = '{.arg DiscMortDF} has fleets that are not in the OM: {.val {setdiff(DiscMortDF$Fleet, Fleets)}}',
                       'i' = 'Fleets: {.val {Fleets}}'),
                     call = NULL)
    if (!all(DiscMortDF$Value > 0 & DiscMortDF$Value <= 1))
      cli::cli_abort(c('x' = '{.var Value} in {.arg DiscMortDF} must be greater than 0 and no more than 1.'),
                     call = NULL)
  }

  Rates <- .GetBAMDiscardRates(Stock, BAMdata, Years)
  Rates <- Rates[is.finite(Rates$Value) & Rates$Value > 0, , drop = FALSE]
  # rates can be named by the discard fleet
  ind <- match(paste0('F.', Rates$Fleet, '.D'), DiscSeries)
  Rates$Fleet[!is.na(ind)] <- Fleets[ind[!is.na(ind)]]
  Known <- rbind(DiscMortDF[c('Fleet', 'Value', 'Year')],
                 Rates[Rates$Fleet %in% setdiff(Fleets, DiscMortDF$Fleet), , drop = FALSE])

  HasDiscards <- Fleets[!is.na(DiscSeries)]
  NoYear <- intersect(Known$Fleet[is.na(Known$Year)], HasDiscards)
  if (length(NoYear))
    cli::cli_warn(c('!' = 'The years of the discard mortality time blocks were not found for {.val {NoYear}}, so the first value is used in all years.',
                    'i' = 'Values: {Known$Value[Known$Fleet %in% NoYear]}. Use {.arg DiscMortDF} to set the {.var Year} of each.'))

  Out <- array(0, dim = c(length(AgeClasses), length(Years), length(Fleets)),
               dimnames = list(Age = AgeClasses, Year = Years, Fleet = Fleets))
  for (fl in Fleets) {
    df <- Known[Known$Fleet == fl & !is.na(Known$Year), , drop = FALSE]
    if (!nrow(df)) {
      if (fl %in% HasDiscards) Out[, , fl] <- 1
      next
    }
    df <- df[order(df$Year), , drop = FALSE]
    # years before the first block have its value
    Out[, , fl] <- rep(df$Value[pmax(findInterval(Years - 1, df$Year), 1)], each = length(AgeClasses))
  }

  # fleets with a rate of their own in the BAM output are not in the guess
  Unmatched <- Rates[!Rates$Fleet %in% Fleets, , drop = FALSE]
  Guess     <- .GuessBAMDiscardRates(setdiff(HasDiscards, Rates$Fleet), unique(Unmatched$Fleet))
  .WarnBAMDiscardRates(Fleets   = setdiff(HasDiscards, Known$Fleet),
                       DiscOnly = DiscOnly,
                       Rates    = Unmatched,
                       Guess    = Guess,
                       Year     = Years[1] - 1)
  if (!length(HasDiscards) && !nrow(Known)) return(Out[, 1, , drop = FALSE])
  Out
}

.WarnBAMDiscardRates <- function(Fleets, DiscOnly, Rates, Guess, Year) {
  # .WarnBAMDiscardOnly() reports discard-only fleets when there is no rate to suggest
  if (!nrow(Rates)) Fleets <- setdiff(Fleets, DiscOnly)
  if (!length(Fleets)) return(invisible())

  Msg <- c('!' = 'No discard mortality rate was found for {.val {Fleets}}, so it is set to 1 (all discards die).')
  if (nrow(Rates)) {
    Labels <- paste0(Rates$Fleet, ' = ', Rates$Value)
    Msg <- c(Msg, 'i' = 'Rates in the BAM output that do not match a fleet: {Labels}')
  }
  Guess <- Guess[names(Guess) %in% Fleets]
  if (length(Guess)) {
    df <- do.call(rbind, lapply(names(Guess), \(fl) {
      x <- Rates[Rates$Fleet == Guess[[fl]], , drop = FALSE]
      data.frame(Fleet = fl, Value = x$Value[1])
    }))
    Code <- paste0('DiscMortDF = data.frame(Fleet = c(', paste0('"', df$Fleet, '"', collapse = ', '),
                   '), Value = c(', paste(df$Value, collapse = ', '), '), Year = ', Year, ')')
    Msg <- c(Msg, '>' = 'Best guess, from the names: {.code {Code}}')
  }
  NoGuess <- setdiff(Fleets, names(Guess))
  if (length(NoGuess))
    Msg <- c(Msg, '>' = 'Use {.arg DiscMortDF} to set the rate of {.val {NoGuess}}.')
  cli::cli_warn(Msg)
}

# Sector (c or r), gear and area in a BAM fleet name, e.g. rGNs
.SplitBAMFleet <- function(x) {
  Part <- \(i) ifelse(grepl('^[cr][A-Z]{2}[a-z]?$', x), substr(x, i[1], i[2]), NA_character_)
  data.frame(Fleet = x, Sector = Part(c(1, 1)), Gear = Part(c(2, 3)), Area = Part(c(4, 4)))
}

# Label of the discard mortality rate most likely to belong to each fleet
.GuessBAMDiscardRates <- function(Fleets, Labels) {
  Gear  <- .SplitBAMFleet(Fleets)$Gear
  Guess <- character()
  Rules <- list(\(lab, g) grepl(g, lab, fixed = TRUE),
                \(lab, g) startsWith(lab, substr(g, 1, 1)))
  for (Rule in Rules) {
    for (i in which(!is.na(Gear) & !Fleets %in% names(Guess))) {
      Left  <- setdiff(Labels, Guess)
      Match <- Left[vapply(Left, Rule, logical(1), g = Gear[i])]
      if (length(Match) == 1) Guess[[Fleets[i]]] <- Match
    }
  }
  Guess
}

# Landings fleets a discard fleet may belong to
.GuessBAMLandingsFleet <- function(fleet, Landings) {
  x <- .SplitBAMFleet(fleet)
  if (is.na(x$Sector)) return(character())
  y <- .SplitBAMFleet(Landings)
  y <- y[!is.na(y$Sector) & y$Sector == x$Sector & y$Area == x$Area, , drop = FALSE]
  # e.g. rHDs: discards of rHBs
  Gear <- y$Fleet[substr(y$Gear, 1, 1) == substr(x$Gear, 1, 1)]
  if (endsWith(x$Gear, 'D') && length(Gear)) Gear else y$Fleet
}

.WarnBAMDiscardOnly <- function(DiscOnly, Landings, ApicalF) {
  if (!length(DiscOnly)) return(invisible())
  Candidates <- stats::setNames(lapply(DiscOnly, .GuessBAMLandingsFleet, Landings = Landings), DiscOnly)
  First  <- vapply(Candidates, \(x) x[1], character(1))
  Likely <- lengths(Candidates) == 1 & !First %in% First[duplicated(First)]

  Msg <- c('!' = 'The discards of {.val {DiscOnly}} do not match a landings fleet by name. {cli::qty(DiscOnly)}{?It is/Each is} kept as a separate fleet with no landings.',
           'i' = 'Changes to a landings fleet in the projections do not affect these discards. If this is intended, set the rate of {cli::qty(DiscOnly)}{?this fleet/these fleets} in {.arg DiscMortDF}.')
  if (any(Likely)) {
    Code <- paste0('DiscFleets = c(', paste0(First[Likely], ' = "F.', DiscOnly[Likely], '.D"', collapse = ', '), ')')
    Msg  <- c(Msg, '>' = 'Best guess, from the names: {.code {Code}}')
  }
  for (fl in DiscOnly[!Likely]) {
    x <- Candidates[[fl]]
    if (!length(x)) {
      Text <- paste0('No landings fleet was found for "', fl, '".')
    } else {
      MeanF <- vapply(x, \(y) mean(ApicalF[[paste0('F.', y)]], na.rm = TRUE), numeric(1))
      Top   <- x[which.max(MeanF)]
      Text  <- paste0('"', fl, '" may be the discards of ', paste(x, collapse = ', '), if (length(x) > 1) ' (or several of them)', '. ',
                      if (length(x) > 1) paste0(Top, ' has the highest fishing mortality. '),
                      'To link them to one fleet, use e.g. `DiscFleets = c(', Top, ' = "F.', fl, '.D")`.')
    }
    Msg <- c(Msg, '>' = gsub('}', '}}', gsub('{', '{{', Text, fixed = TRUE), fixed = TRUE))
  }
  cli::cli_warn(Msg)
}

# Selectivity [Year, Age] series of the BAM output
.GetBAMSelectivity <- function(BAMdata, HistYears, Pattern = '^sel[.]m[.]') {
  Sel <- BAMdata$sel.age[grepl(Pattern, names(BAMdata$sel.age), perl = TRUE)]
  lapply(Sel, \(x) {
    if (!is.matrix(x))
      x <- matrix(x, length(HistYears), length(x), byrow = TRUE, dimnames = list(HistYears, names(x)))
    if (all(HistYears %in% rownames(x))) x <- x[as.character(HistYears), , drop = FALSE]
    x
  })
}

# Total fishing mortality [Year, Age] in the BAM output, or NULL
.GetBAMTotalF <- function(BAMdata, HistYears) {
  Z <- BAMdata$Z.age
  if (is.null(Z) || !all(HistYears %in% rownames(Z)) || ncol(Z) != length(BAMdata$a.series$M)) return(NULL)
  sweep(Z[as.character(HistYears), , drop = FALSE], 2, BAMdata$a.series$M)
}

.BAMTotalFError <- function(FSum, TotalF) max(abs(FSum - TotalF)) / max(TotalF)

# The selectivity series of each F series in `Missing` (names of `ApicalF`) that together
# reproduce the rest of the total F; NULL if there are none
.InferBAMSelectivity <- function(Missing, ApicalF, Sel, Rest, TotalF, Tol = 1e-3) {
  Sel <- Sel[vapply(Sel, \(x) identical(dim(x), dim(TotalF)), logical(1))]
  if (!length(Sel) || length(Sel)^length(Missing) > 1e5) return(NULL)

  Grid  <- as.matrix(expand.grid(rep(list(seq_along(Sel)), length(Missing))))
  Terms <- lapply(Missing, \(f) vapply(Sel, \(x) as.numeric(ApicalF[[f]] * x), numeric(length(TotalF))))
  Terms <- do.call(cbind, Terms)
  Index <- sweep(Grid, 2, (seq_along(Missing) - 1) * length(Sel), '+')

  # sum of squares of every combination, then the maximum error of the best
  Cross <- crossprod(Terms)
  Fit   <- drop(crossprod(Terms, as.numeric(TotalF - Rest)))
  SS    <- rowSums(array(-2 * Fit[Index], dim(Index)))
  for (i in seq_along(Missing))
    for (j in seq_along(Missing)) SS <- SS + Cross[Index[, c(i, j), drop = FALSE]]
  Best  <- utils::head(order(SS), 500)
  Error <- vapply(Best, \(k) .BAMTotalFError(Rest + rowSums(Terms[, Index[k, ], drop = FALSE]), TotalF), numeric(1))
  if (min(Error) > Tol) return(NULL)

  # identical fits: the closest names
  Best     <- Best[Error <= max(10 * min(Error), 1e-5)]
  Stub     <- sub('^sel[.]m[.]', '', names(Sel))
  Distance <- utils::adist(sub('^F[.]', '', Missing), Stub)
  Score    <- vapply(Best, \(k) sum(Distance[cbind(seq_along(Missing), Grid[k, ])]), numeric(1))
  stats::setNames(names(Sel)[Grid[Best[which.min(Score)], ]], Missing)
}

# Warns if the F of the fleets does not sum to the total F. `Parts`: F [Year, Age] of each series
.CheckBAMTotalF <- function(Parts, TotalF, Tol = 1e-3) {
  if (is.null(TotalF)) return(invisible())
  FSum  <- Reduce(`+`, Parts)
  Error <- .BAMTotalFError(FSum, TotalF)
  if (Error <= Tol) return(invisible())
  Msg <- c('!' = 'The fishing mortality of the fleets does not sum to the total mortality in the BAM output (maximum difference {signif(100 * Error, 2)}% of the highest total), so the OM will not reproduce the BAM numbers-at-age.')
  Without <- vapply(Parts, \(x) .BAMTotalFError(FSum - x, TotalF), numeric(1))
  if (min(Without) <= Tol)
    Msg <- c(Msg, '>' = 'The BAM total is reproduced without {.val {names(Parts)[which.min(Without)]}}: it may be missing from the total mortality in the BAM code.')
  else
    Msg <- c(Msg, '>' = 'Check {.arg DiscFleets}, {.arg DiscSelFleets} and {.arg RetSelFleets}.')
  cli::cli_warn(Msg)
}

.CheckBAMFleetArg <- function(x, arg, Fleets) {
  Bad <- setdiff(names(x), Fleets)
  if (length(x) && (is.null(names(x)) || length(Bad)))
    cli::cli_abort(c('x' = 'The names of {.arg {arg}} must be fleets in the OM.',
                     'i' = 'Names: {.val {names(x)}}; fleets: {.val {Fleets}}'),
                   call = NULL)
}

.LookupBAMFleetWeight <- function(BAMdata, candidates) {
  nms <- names(BAMdata$size.age.fishery)
  for (nm in candidates) {
    if (nm %in% nms) {
      arr <- BAMdata$size.age.fishery[[nm]]
      scale <- if (grepl('klb$', nm)) 1000 else 1
      return(lb2kg(arr * scale))
    }
  }
  NULL
}

.GetBAMFleetWeight <- function(BAMdata, fleet) {
  .LookupBAMFleetWeight(BAMdata, c(
    paste0('wholewgt.', fleet, '.lb'),
    paste0('wgt.', fleet, '.klb'),
    paste0('wholewgt.lb.', fleet),
    paste0('gutwgt.', fleet, '.lb')
  ))
}

.GetBAMFleetDiscardWeight <- function(BAMdata, fleet, discard_stub) {
  .LookupBAMFleetWeight(BAMdata, c(
    paste0('wholewgt.', fleet, '.D.lb'),
    paste0('wgt.', fleet, '.D.klb'),
    paste0('wholewgt.lb.', discard_stub),
    paste0('gutwgt.', fleet, '.D.lb')
  ))
}

.BlendBAMFleetWeight <- function(retWeight, discWeight, retainedFraction) {
  if (is.null(discWeight)) return(retWeight)

  years <- rownames(retWeight)
  ages  <- colnames(retWeight)

  disc_yr  <- match(years, rownames(discWeight))
  disc_age <- match(ages, colnames(discWeight))
  if (anyNA(disc_yr) || anyNA(disc_age)) return(retWeight)
  discAligned <- discWeight[disc_yr, disc_age, drop = FALSE]

  retFrac <- t(retainedFraction)  # Age x Year -> Year x Age
  frac_yr  <- match(years, rownames(retFrac))
  frac_age <- match(ages, colnames(retFrac))
  if (anyNA(frac_yr) || anyNA(frac_age)) return(retWeight)
  retFracAligned <- retFrac[frac_yr, frac_age, drop = FALSE]

  out <- retFracAligned * retWeight + (1 - retFracAligned) * discAligned
  dimnames(out) <- dimnames(retWeight)
  out
}

.BAMFleetWeightToArray <- function(arr) {
  dimnames(arr) <- list(Year = dimnames(arr)[[1]], Age = as.numeric(dimnames(arr)[[2]]))
  t(arr) |> AddDimension('Sim', pos = 1) |> .Aperm(c('Sim', 'Age', 'Year'))
}

# F [Year, Age] of each landings and discard series. A series with no selectivity of its own name
# uses the one that reproduces the total mortality
.GetBAMFleetF <- function(BAMdata, HistYears, ApicalF, LandingsFleets, DiscSeries, DiscSelFleets,
                          RetSelFleets, silent = TRUE) {
  Sel    <- .GetBAMSelectivity(BAMdata, HistYears)
  TotalF <- .GetBAMTotalF(BAMdata, HistYears)
  Discards <- DiscSeries[!is.na(DiscSeries)]
  Series   <- c(paste0('F.', LandingsFleets), Discards)
  ApicalF  <- lapply(ApicalF[Series], \(x) replace(x, is.na(x), 0))

  SelName <- \(x) paste0('sel.m.', sub('^sel[.]m[.]', '', as.character(x)), recycle0 = TRUE)
  Use  <- stats::setNames(SelName(sub('^F[.]', '', Series)), Series)
  User <- c(stats::setNames(SelName(RetSelFleets), paste0('F.', names(RetSelFleets), recycle0 = TRUE)),
            stats::setNames(SelName(DiscSelFleets), DiscSeries[names(DiscSelFleets)]))
  if (length(User) && !all(User %in% names(Sel)))
    cli::cli_abort(c('x' = 'Selectivity series not in the BAM output: {.val {setdiff(User, names(Sel))}}',
                     'i' = 'Selectivity series: {.val {names(Sel)}}'),
                   call = NULL)
  User <- User[names(User) %in% Series]
  Use[names(User)] <- User

  Part    <- \(f) ApicalF[[f]] * Sel[[Use[[f]]]]
  Fished  <- Series[vapply(ApicalF, \(x) any(x > 0), logical(1))]
  Missing <- Fished[!Use[Fished] %in% names(Sel)]

  if (length(Missing)) {
    Rest  <- Reduce(`+`, lapply(setdiff(Fished, Missing), Part), 0 * Sel[[1]])
    Found <- if (!is.null(TotalF)) .InferBAMSelectivity(Missing, ApicalF, Sel, Rest, TotalF)
    Use[names(Found)] <- Found
    Inferred <- Found[Found != 'sel.m.D']
    if (length(Inferred) && !silent)
      cli::cli_alert_info('Selectivity found from the total mortality: {paste(names(Inferred), Inferred, sep = " = ")}')

    if (is.null(Found) && 'sel.m.D' %in% names(Sel))
      Use[intersect(Missing, Discards)] <- 'sel.m.D'
    Missing <- Missing[!Use[Missing] %in% names(Sel)]
    Closest <- vapply(Missing, \(f) names(Sel)[which.min(utils::adist(sub('^F[.]', '', f), sub('^sel[.]m[.]', '', names(Sel))))],
                      character(1))
    Landed  <- setdiff(Missing, Discards)
    if (length(Landed))
      cli::cli_abort(c('x' = 'No selectivity was found for {.val {Landed}}.',
                       'i' = 'Use {.arg RetSelFleets} to name the selectivity series. Closest by name: {.val {unname(Closest[Landed])}}'),
                     call = NULL)
    if (length(Missing))
      cli::cli_warn(c('!' = 'No discard selectivity was found for {.val {Missing}}, so {cli::qty(Missing)}{?its/their} fishing mortality is not included.',
                      'i' = 'Use {.arg DiscSelFleets} to name the selectivity series. Closest by name: {.val {unname(Closest)}}'))
  }

  Fished <- setdiff(Fished, Missing)
  Parts  <- stats::setNames(lapply(Fished, Part), Fished)
  .CheckBAMTotalF(Parts, TotalF)
  Parts
}

# Fleet arrays for the assessment output: selected F split into apical F and
# selectivity, retention, discard mortality, and fleet weights
.BAM2AssessFleet <- function(Stock, BAMdata, HistYears, AgeClasses, DiscMortDF = NULL,
                             DiscFleets = NULL, DiscSelFleets = NULL, RetSelFleets = NULL,
                             silent = TRUE) {

  FleetNamesList <- GetBAMFleetNames(BAMdata)
  FleetNames     <- FleetNamesList$FleetNames
  FleetNamesOrig <- FleetNamesList$FleetNamesOrig
  RetainFleets   <- FleetNamesList$RetainFleets
  DiscardFleets  <- FleetNamesList$DiscardFleets
  nHist <- length(HistYears)

  .CheckBAMFleetArg(DiscFleets, 'DiscFleets', RetainFleets)
  DiscSeries <- stats::setNames(paste0('F.', RetainFleets, '.D'), RetainFleets)
  DiscSeries[!sub('^F[.]', '', DiscSeries) %in% DiscardFleets] <- NA
  Linked <- .BAMDiscardSeries(DiscFleets)
  if (!all(Linked %in% paste0('F.', DiscardFleets)))
    cli::cli_abort(c('x' = '{.arg DiscFleets} has series that are not in the BAM output: {.val {setdiff(Linked, paste0("F.", DiscardFleets))}}',
                     'i' = 'Discard series: {.val {paste0("F.", DiscardFleets)}}'),
                   call = NULL)
  DiscSeries[names(Linked)] <- Linked

  # discard fleets not linked to a retained fleet become discard-only fleets
  LandingsFleets <- RetainFleets
  DiscOnlyFleets <- sub('[.]D$', '', setdiff(DiscardFleets, sub('^F[.]', '', DiscSeries)))
  DiscSeries   <- c(DiscSeries, stats::setNames(paste0('F.', DiscOnlyFleets, '.D', recycle0 = TRUE), DiscOnlyFleets))
  RetainFleets <- c(RetainFleets, DiscOnlyFleets)
  .CheckBAMFleetArg(DiscSelFleets, 'DiscSelFleets', RetainFleets)
  .CheckBAMFleetArg(RetSelFleets, 'RetSelFleets', LandingsFleets)

  DiscardMortArray <- .GetBAMDiscardMortality(Stock, BAMdata, HistYears, AgeClasses, DiscSeries,
                                              DiscOnlyFleets, DiscMortDF)

  year <- NULL # CRAN check hack
  TimeSeries <- BAMdata$t.series |> dplyr::filter(year %in% HistYears)
  FCols <- paste0('F.', FleetNames)
  if (any(!FCols %in% names(TimeSeries)))
    FCols <- paste0('F.', FleetNamesOrig)
  ApicalF <- TimeSeries[FCols]
  names(ApicalF) <- paste0('F.', FleetNames)
  # fleets with a rate in `DiscMortDF` are known to be discard-only
  .WarnBAMDiscardOnly(setdiff(DiscOnlyFleets, DiscMortDF$Fleet),
                      LandingsFleets[is.na(DiscSeries[LandingsFleets])], ApicalF)

  nAgeClasses <- length(AgeClasses)
  FDeadatAge <- FRetainatAge <- array(0, dim = c(nAgeClasses, nHist, length(RetainFleets)),
                                      dimnames = list(Age = AgeClasses, Year = HistYears,
                                                      Fleet = RetainFleets))

  FMatrix <- .GetBAMFleetF(BAMdata, HistYears, ApicalF, LandingsFleets, DiscSeries, DiscSelFleets,
                           RetSelFleets, silent)
  for (fleet in RetainFleets) {
    Retained  <- FMatrix[[paste0('F.', fleet)]]
    Discarded <- if (!is.na(DiscSeries[[fleet]])) FMatrix[[DiscSeries[[fleet]]]]
    if (!is.null(Retained)) FRetainatAge[, , fleet] <- t(Retained)
    FDeadatAge[, , fleet] <- FRetainatAge[, , fleet]
    if (!is.null(Discarded)) FDeadatAge[, , fleet] <- FDeadatAge[, , fleet] + t(Discarded)
  }

  FDeadDiscard <- ArraySubtract(FDeadatAge, FRetainatAge)
  FDiscardTotal <- ArrayDivide(FDeadDiscard, DiscardMortArray)
  FDiscardTotal[!is.finite(FDiscardTotal)] <- 0
  FInteractatAge <- ArraySum(FRetainatAge, FDiscardTotal)
  apicalEffort <- apply(FInteractatAge, 2:3, max, na.rm = TRUE)

  FInteractMax <- replicate(nAgeClasses, apply(FInteractatAge, 2:3, max)) |>
    .Aperm(c(3, 1, 2))
  dimnames(FInteractMax) <- dimnames(FInteractatAge)

  SelectivityAtAge <- ArrayDivide(FInteractatAge, FInteractMax)
  SelectivityAtAge[!is.finite(SelectivityAtAge)] <- 0

  RetentionAtAge <- ArrayDivide(FRetainatAge, FInteractatAge)
  RetentionAtAge[!is.finite(RetentionAtAge)] <- 0

  WeightRetained <- WeightSelected <- MakeNamedList(RetainFleets)
  for (fl in seq_along(RetainFleets)) {
    fleetName <- RetainFleets[fl]
    discardStub <- if (is.na(DiscSeries[[fleetName]])) fleetName else .StripBetweenPeriods(DiscSeries[[fleetName]])
    retWeight  <- .GetBAMFleetWeight(BAMdata, fleetName)
    discWeight <- .GetBAMFleetDiscardWeight(BAMdata, fleetName, discardStub)
    if (!is.null(retWeight)) {
      WeightRetained[fl] <- list(.BAMFleetWeightToArray(retWeight))
      WeightSelected[fl] <- list(.BAMFleetWeightToArray(.BlendBAMFleetWeight(retWeight, discWeight,
                                                                             RetentionAtAge[, , fl])))
    }
  }

  ApicalF <- array(apicalEffort, c(1, dim(apicalEffort)),
                   dimnames = c(list(Sim = 1), dimnames(apicalEffort)))
  names(dimnames(ApicalF)) <- c('Sim', 'Year', 'Fleet')

  list(Names = RetainFleets,
       Fleet = list(ApicalF = ApicalF,
                    Selectivity = AddDimension(SelectivityAtAge, 'Sim', pos = 1),
                    Retention = AddDimension(RetentionAtAge, 'Sim', pos = 1),
                    DiscardMortality = AddDimension(DiscardMortArray, 'Sim', pos = 1),
                    WeightRetained = WeightRetained,
                    WeightSelected = WeightSelected))
}


#' Get and Fix BAM Fleet Names
#'
#' [GetBAMFleetNames()] extracts and classifies fleet names from a BAM stock
#' assessment, separating retained (landings) fleets from discard fleets.
#' Fleets are taken from the end-year F proportions (`F.prop.*` in
#' `BAMdata$parms`), plus any fleet with a fishing mortality series
#' (`F.*`) and observed landings or discards (`L.*.ob`, `D.*.ob`) in `BAMdata$t.series`.
#' [FixFleetNames()] is a helper that standardises raw BAM fleet name strings
#' by stripping leading `"L."` prefixes and converting leading `"D."` prefixes
#' to trailing `".D"` suffixes.
#'
#' @param Stock A character string matching a stock name available in
#'   `bamExtras` (e.g., `'Red Snapper'`), or a list of BAM output objects
#'   containing elements `rdat` and `dat`.
#' @param FleetNames A character vector of raw fleet name strings as extracted
#'   from BAM output.
#'
#' @return
#'
#' [GetBAMFleetNames()] returns a named list with four elements:
#'   - `$FleetNames`: character vector of all fleet names, cleaned via
#'     [FixFleetNames()].
#'   - `$RetainFleets`: character vector of landings (retained catch) fleets,
#'     i.e. all fleets not classified as discard fleets.
#'   - `$DiscardFleets`: character vector of discard fleets, identified as
#'     those ending in `".D"` or, if none found, starting with `"D."`.
#'   - `$FleetNamesOrig`: character vector of original fleet names as they
#'     appear in `BAMdata$parms` or `BAMdata$t.series`, before cleaning.
#'
#' [FixFleetNames()] returns a character vector the same length as
#' `FleetNames` with standardised names.
#'
#' @seealso [GetBAMOutput()]
#'
#' @examples
#' \dontrun{
#' GetBAMFleetNames('Red Snapper')
#' }
#'
#' FixFleetNames(c('L.cHL', 'D.rHB', 'cPT'))
#'
#' @name BAMFleetNames
#' @export
#' @seealso openMSE Technical Manual: [Importing BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)
GetBAMFleetNames <- function(Stock) {
  BAMdata <- GetBAMOutput(Stock)
  FleetNamesOrig <- names(BAMdata$parms)[grepl("F.prop", names(BAMdata$parms))] |>
    vapply(function(x) strsplit(x, "F.prop.")[[1]][2], character(1)) |>
    as.character()

  # fleets with landings but no end-year F.prop (e.g. fleets that stopped fishing)
  FCols  <- sub('^F[.]', '', grep('^F[.]', names(BAMdata$t.series), value = TRUE))
  Landed <- FCols[paste0('L.', FixFleetNames(FCols), '.ob') %in% names(BAMdata$t.series)]
  FleetNamesOrig <- c(FleetNamesOrig,
                      Landed[!FixFleetNames(Landed) %in% FixFleetNames(FleetNamesOrig)])
  Discarded <- FCols[endsWith(FixFleetNames(FCols), '.D')]
  Discarded <- Discarded[paste0('D.', sub('[.]D$', '', FixFleetNames(Discarded)), '.ob') %in% names(BAMdata$t.series)]
  FleetNamesOrig <- c(FleetNamesOrig,
                      Discarded[!FixFleetNames(Discarded) %in% FixFleetNames(FleetNamesOrig)])

  FleetNames <- FixFleetNames(FleetNamesOrig)
  
  DiscardFleets <- as.character(FleetNames[endsWith(FleetNames, '.D')])
  
  if (is.null(DiscardFleets) || !length(DiscardFleets)) 
    DiscardFleets <- as.character(FleetNames[startsWith(FleetNames, 'D.')])
  
  RetainFleets <- FleetNames[!FleetNames %in% DiscardFleets] |> as.character()
  
  
  list(FleetNames = FleetNames, 
       RetainFleets = RetainFleets,
       DiscardFleets = DiscardFleets,
       FleetNamesOrig = FleetNamesOrig)
}


#' @rdname BAMFleetNames
#' @export
FixFleetNames <- function(FleetNames) {
  ind <- which(startsWith(FleetNames, 'D.'))
  if (length(ind)) {
    for (i in ind) {
      FleetNames[i] <- gsub('^D.', '',   FleetNames[i])
      FleetNames[i] <- paste0( FleetNames[i], '.D')
    }
  }
  gsub('^L.', '', FleetNames) |> as.character()
}

.BAMPredictedCatch <- function(BAMdata, catchData, prefix) {
  t.series <- BAMdata$t.series
  years    <- t.series$year
  fleets   <- dimnames(catchData@Value)$Fleet

  pr <- array(NA_real_, dim = c(length(years), length(fleets)),
             dimnames = list(Year = years, Fleet = fleets))

  ob_years <- as.numeric(dimnames(catchData@Value)$Year)
  yr_idx   <- match(years, ob_years)

  ob.cols <- grep(paste0('^', prefix, '[.].*[.]ob$'), colnames(t.series), value = TRUE)

  for (fl in fleets) {
    ob.converted <- catchData@Value[yr_idx, fl]
    if (all(is.na(ob.converted))) next

    best.col <- NULL
    best.cv  <- Inf
    for (ob.col in ob.cols) {
      ob.raw <- t.series[[ob.col]]
      valid  <- which(!is.na(ob.raw) & ob.raw != 0 & !is.na(ob.converted))
      if (length(valid) < 2) next

      ratio <- ob.converted[valid] / ob.raw[valid]
      cv <- stats::sd(ratio) / abs(mean(ratio))
      if (is.finite(cv) && cv < best.cv) {
        best.cv <- cv
        best.col <- ob.col
      }
    }
    if (is.null(best.col) || best.cv > 0.01) next

    pr.col <- sub('[.]ob$', '.pr', best.col)
    if (!(pr.col %in% colnames(t.series))) next

    ob.raw <- t.series[[best.col]]
    pr.raw <- t.series[[pr.col]]
    valid  <- which(!is.na(ob.raw) & ob.raw != 0 & !is.na(ob.converted))

    scale <- stats::median(ob.converted[valid] / ob.raw[valid])
    pr[, fl] <- pr.raw * scale
  }
  pr
}
