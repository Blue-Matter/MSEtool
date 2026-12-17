#' Populate an SRR Object
#'
#' Populate a `SRR` object by generating recruitment deviations, 
#' and structuring values across simulation replicates and years.
#'
#' @param SRR A [SRR()] object to populate.
#' @param Ages An [Ages()] object defining age classes.
#' @param CurrentYear Numeric. Last historical year of the operating model.
#' @param Years Numeric vector of model years.
#' @param nSim Integer. Number of simulation replicates.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param force Logical. If `TRUE`, force re-population even if the object
#'   digest is unchanged.
#' @details
#' `PopulateSRR()` handles population of stock-recruitment parameters. Steps
#' include:
#'
#' * Structuring model parameters across `nSim` and `Years`
#' * Resolving the SRR model class and relative recruitment function
#' * Initializing `R0`, `SD`, and `AC` parameters
#' * Generating historical and projection recruitment deviations
#'
#' @return
#' A populated [SRR()] object.
#'
#' @seealso
#' [Populate()], [PopulateStock()]
#'
#' @examples
#' SRR_pop <- PopulateSRR(
#'   AlbacoreExStock@@SRR,
#'   Ages = AlbacoreExStock@@Ages,
#'   CurrentYear = 2025,
#'   Years = 2000:2045,
#'   nSim = 10,
#'   seed = 123
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Stock-Recruitment](https://docs.openmse.com/tech-life-history.html#sec-tech-srr)
PopulateSRR <- function(SRR,
                        Ages = NULL,
                        CurrentYear = NULL,
                        Years = NULL,
                        nSim = 5,
                        seed = NULL,
                        silent = FALSE,
                        force = FALSE) {
  
  Ages  <- DefaultAges(Ages)
  Years <- DefaultYears(Years)
  nSim  <- .GetNSim(SRR, nSim)
  
  if (is.null(CurrentYear)) 
    CurrentYear <-  as.numeric(format(Sys.Date(), "%Y"))
  
  Years <- DefaultYears(Years)
  
  argList <- list(Ages, CurrentYear, Years, nSim, seed)
  
  MaxAge <- Ages@MaxAge
  
  if (is.null(MaxAge)) 
    cli::cli_abort("`MaxAge` cannot be NULL")
  
  if (is.null(CurrentYear)) 
    cli::cli_abort("`CurrentYear` cannot be NULL")
  

  if (is.null(Years)) 
    cli::cli_abort("`Years` cannot be NULL")
  
  if (is.null(nSim)) {
    cli::cli_alert_info("`nSim` not specified. Assuming `nSim=1` and no recruitment process error.")
    nSim <- 1
  }
  
  tYears <- floor(Years)
  HistTS <- Years[tYears <= CurrentYear]
  ProjTS <- Years[tYears > CurrentYear]
  nHistTS <- length(HistTS)
  nProjTS <- length(ProjTS)
  nInitRecDev <- length(Ages@Classes) - 1

  .CheckRecDevDim(SRR@RecDevInit, nInitRecDev, "RecDevInit",
                  "`length(Ages@Classes) - 1`")
  .CheckRecDevDim(SRR@RecDevHist, nHistTS, "RecDevHist",
                  "the number of historical years")
  .CheckRecDevDim(SRR@RecDevProj, nProjTS, "RecDevProj",
                  "the number of projection years")

  if ((.CheckDigest(SRR, argList) && !force) | EmptyObject(SRR))
    return(SRR)
  
  SRR <- .ResetDerived(SRR)
  Input <- SRR
  .CheckInputs(SRR)
  .CheckSimsNotIncreased(SRR, nSim)
  .SetSeed(seed)

  # recorded on first population so later ShareSPFrom copies aren't mistaken for user input
  if (is.null(SRR@Misc$RecDevHistSupplied))
    SRR@Misc$RecDevHistSupplied <- !EmptyObject(SRR@RecDevHist)
  # historical years left NA in a supplied RecDevHist (generated, so shareable with ShareSPFrom)
  if (is.null(SRR@Misc$RecDevHistNA) && isTRUE(SRR@Misc$RecDevHistSupplied)) {
    NAs <- is.na(SRR@RecDevHist)
    SRR@Misc$RecDevHistNA <- if (is.null(dim(NAs))) NAs else apply(NAs, length(dim(NAs)), any)
  }

  SRR@Pars  <- .StructurePars(Pars = .AddDefaultPars(SRR), nSim, Years)
  Model     <- .FindModel(SRR)
  # the engine reads parameters by position
  if (is.character(Model) && length(Model) == 1) {
    Formals  <- .ModelFormals(Model, c('S', 'S0', 'R0', 'RecFrac'))$Names
    SRR@Pars <- SRR@Pars[c(intersect(Formals, names(SRR@Pars)), setdiff(names(SRR@Pars), Formals))]
  }
  # a stock sharing its SPFrom source's SRR may omit Pars; they are copied in PopulateOM()
  if (is.null(Model) && .SharesSPFromSRR(SRR) && is.character(SRR@Model))
    Model <- SRR@Model
  SRR@Model <- Model
  
  # Load the Relative Recruitment function
  if (is.character(SRR@Model) && is.null(SRR@RelRecFun)) 
    SRR@RelRecFun <- paste(SRR@Model, "RelRec", sep = "_")
  
  # If SD wasn't specified but the deviations were fully supplied by the
  # user, calculate it from the supplied log-deviations instead of silently
  # defaulting/warning.
  recDevsSupplied <- !EmptyObject(SRR@RecDevHist) && !anyNA(SRR@RecDevHist) &&
    !EmptyObject(SRR@RecDevProj) && !anyNA(SRR@RecDevProj)
  if (is.null(SRR@SD) && recDevsSupplied) {
    logDevs <- c(log(SRR@RecDevHist), log(SRR@RecDevProj))
    if (!EmptyObject(SRR@RecDevInit) && !anyNA(SRR@RecDevInit))
      logDevs <- c(logDevs, log(SRR@RecDevInit))
    SRR@SD <- stats::sd(logDevs[is.finite(logDevs)])
  }

  # checks
  names <- c('R0', 'SD', 'AC')
  defaults <- c(1000, 0.4, 0)
  for (i in seq_along(names))
    SRR <- .CheckSRRPars(SRR, names[i], defaults[i],
                         warn = !(names[i] == 'SD' && .SharesSPFromSRR(SRR)))
  
  pars   <- .StructurePars(Pars = list(SRR@R0, SRR@SD, SRR@AC), nSim, Years)
  SRR@R0 <- pars[[1]] 
  SRR@SD <- pars[[2]][, 1, drop = FALSE] # only one time step for now
  SRR@AC <- pars[[3]][, 1, drop = FALSE] # only one time step for now
  SRR@AC[!is.finite(SRR@AC)] <- 0
  SRR@SD[SRR@SD == 0] <- 1E-6 # for reproducibility in rnorm
  
  EmptyObjects <- c(
    EmptyObject(SRR@RecDevInit),
    EmptyObject(SRR@RecDevHist),
    EmptyObject(SRR@RecDevProj)
  )
  
  if (all(!EmptyObjects)) {
    dd <- dim(SRR@RecDevInit)
    dimnames(SRR@RecDevInit) <- list(
      Sim = 1:dd[1],
      Age = Ages@Classes[-1]
    )
    
    dd <- dim(SRR@RecDevHist)
    dimnames(SRR@RecDevHist) <- list(
      Sim = 1:dd[1],
      Year = HistTS
    )
    
    dd <- dim(SRR@RecDevProj)
    dimnames(SRR@RecDevProj) <- list(
      Sim = 1:dd[1],
      Year = ProjTS
    )
    return(.FinishPopulate(.CheckOutput(SRR, nSim, Ages, Years), Input, argList))
  }
  
  RecDeviations <- GenRecDevs(
    SD = SRR@SD,
    AC = SRR@AC,
    TruncSD = SRR@TruncSD,
    Ages,
    HistTS,
    ProjTS,
    nSim = nSim,
    RecDevInit = SRR@RecDevInit,
    RecDevHist = SRR@RecDevHist,
    RecDevProj = SRR@RecDevProj,
    Seed = seed %||% 101
  )
  
  SRR@RecDevInit <- RecDeviations$RecDevInit
  dimnames(SRR@RecDevInit) <- list(
    Sim = 1:nrow(SRR@RecDevInit),
    Age = Ages@Classes[-1]
  )
  
  SRR@RecDevHist <- RecDeviations$RecDevHist
  dimnames(SRR@RecDevHist) <- list(
    Sim = 1:nrow(SRR@RecDevHist),
    Year = HistTS
  )
  
  SRR@RecDevProj <- RecDeviations$RecDevProj
  dimnames(SRR@RecDevProj) <- list(
    Sim = 1:nrow(SRR@RecDevProj),
    Year = ProjTS
  )
  .FinishPopulate(.CheckOutput(SRR, nSim, Ages, Years), Input, argList)
}


.CheckRecDevDim <- function(x, n, label, expected) {
  if (is.null(x)) return(invisible(TRUE))
  actual <- if (!is.null(dim(x))) dim(x)[length(dim(x))] else length(x)
  if (actual != n)
    cli::cli_abort(c(
      "x" = "{.arg {label}} has a trailing dimension of length {.val {actual}} but {.val {n}} is expected.",
      "i" = "The trailing dimension of {.arg {label}} must match {expected} ({.val {n}})."
    ))
  invisible(TRUE)
}

.CheckSRRPars <- function(SRR, name='R0', default=1000, warn = TRUE) {
  val <- slot(SRR, name)
  if (is.null(val)) {
    if (name == 'R0')
      SRR@Misc$DefaultR0 <- default
    else if (name != 'AC' && warn)
      cli::cli_warn('{.val {name}} is missing in {.val SRR}; using default value {.val {default}}.')
    slot(SRR, name) <- default
  }
  SRR
}

# Single (unblended) SPFrom source with ShareSPFrom; self-references are excluded later
.SharesSPFromSRR <- function(SRR) {
  isTRUE(SRR@ShareSPFrom) && length(SRR@SPFrom) == 1L
}


.HasAlphaBeta <- function(SRR) {
  all(c("alpha", "beta") %in% names(SRR@Pars))
}

# Replaces alpha/beta in SRR@Pars with steepness and R0 using first-year phi0,
# matching the phi0 reference used for recruitment in .PrepHistMisc()
.ConvertAlphaBetaSRR <- function(Stock, nSim, Years, seed = NULL, nm = NULL) {
  SRR <- Stock@SRR
  if (!.HasAlphaBeta(SRR))
    return(Stock)

  Model <- SRR@Model
  if (!is.character(Model) || !Model %in% c("BevertonHolt", "Ricker"))
    cli::cli_abort(c("x" = "{nm}: {.var alpha}/{.var beta} {.var SRR@Pars} require {.var Model} to be {.val BevertonHolt} or {.val Ricker}.",
                     "i" = "Currently: {.val {format(Model)}}"), call = NULL)
  if (!is.null(SRR@R0))
    cli::cli_abort(c("x" = "{nm}: {.var SRR@R0} must be {.val NULL} when {.var SRR@Pars} contains {.var alpha} and {.var beta}.",
                     "i" = "{.var R0} is calculated from {.var alpha}, {.var beta}, and unfished spawning production per recruit."),
                   call = NULL)
  if (Stock@Seasons > 1)
    cli::cli_abort("{nm}: {.var alpha}/{.var beta} {.var SRR@Pars} are not supported for seasonal stocks.", call = NULL)

  .SetSeed(seed)
  AB <- .StructurePars(Pars = SRR@Pars[c("alpha", "beta")], nSim, Years) |>
    purrr::map(\(x) ExtendSims(x, nSim) |> ExtendYears(Years = Years) |> .ArraySubsetYear(Years))

  Yr1  <- min(Years)
  Surv <- .CalcUnfishedSurvivalStock(Stock, SP = TRUE, Years = Yr1)
  Fec  <- Extend(Stock@Fecundity@MeanAtAge, nSim = nSim, Years = Yr1, backfill = TRUE) |>
    .ArraySubsetYear(Yr1)
  phi0 <- apply(ArrayMultiply(Surv, Fec), "Sim", sum) |> rep_len(nSim)
  if (any(!is.finite(phi0) | phi0 <= 0))
    cli::cli_abort("{nm}: unfished spawning production per recruit must be > 0 to convert {.var alpha}/{.var beta}.",
                   call = NULL)

  Conv <- tryCatch(SRRSteepness(AB$alpha, AB$beta, phi0 = phi0, Model = Model),
                   error = \(e) cli::cli_abort("{nm}: invalid {.var alpha}/{.var beta}.", parent = e, call = NULL))

  # R0 at the recruitment year corresponds to alpha/beta at the spawning year
  lag <- if (!is.null(SRR@SpawnLag)) as.integer(round(SRR@SpawnLag)) else
    as.integer(round(min(Stock@Ages@Classes)))
  R0 <- AB$alpha
  R0[] <- Conv$R0
  nYear <- length(Years)
  R0[] <- R0[, pmax(seq_len(nYear) - lag, 1L), drop = FALSE]

  hPar <- AB$alpha
  hPar[] <- Conv[[1]]

  SRR@Misc$AlphaBeta <- c(AB, list(phi0 = phi0))
  SRR@Pars <- c(stats::setNames(list(hPar), names(Conv)[1]),
                SRR@Pars[!names(SRR@Pars) %in% c("alpha", "beta")])
  SRR@R0 <- R0 |> ReduceDims()
  if (.IsRange(Stock@SRR@Pars, 'Pars'))
    SRR@Misc$Ranges <- list(Pars = list(Input = Stock@SRR@Pars, Value = SRR@Pars[names(Conv)[1]]),
                            R0   = list(Input = NULL, Value = SRR@R0))
  Stock@SRR <- SRR
  Stock
}

.CheckAlphaBetaSRR <- function(OM) {
  StockNames <- StockNames(OM)
  for (st in seq_along(OM@Stock)) {
    SRR <- OM@Stock[[st]]@SRR
    if (is.null(SRR@Misc$AlphaBeta)) next
    nm <- StockNames[st]
    if (length(OM@Herm))
      cli::cli_abort("Stock {.val {nm}}: {.var alpha}/{.var beta} {.var SRR@Pars} are not supported in an OM with {.var Herm}.",
                     call = NULL)
    from <- .ResolveSPFromWeights(SRR@SPFrom, StockNames, st)$from
    if (!identical(as.integer(from), as.integer(st)))
      cli::cli_abort("Stock {.val {nm}}: {.var alpha}/{.var beta} {.var SRR@Pars} are not supported when {.var SPFrom} is another stock.",
                     call = NULL)
  }
  OM
}

# Share of each stock in the unfished recruitment of the stocks recruiting
# from the same spawning production (same resolved SPFrom); Sim x Year arrays
.SRRRecFrac <- function(StockList) {
  Names <- purrr::map_chr(StockList, \(s) s@Name)
  Key <- purrr::map_chr(seq_along(StockList), \(i) {
    w <- .ResolveSPFromWeights(StockList[[i]]@SRR@SPFrom, Names, i)
    paste(Names[w$from], signif(w$weight, 10), collapse = ';')
  })
  nSim <- max(purrr::map_int(StockList, \(s) nrow(s@SRR@R0)))
  R0 <- purrr::map(StockList, \(s) ExtendSims(s@SRR@R0, nSim))
  purrr::map(seq_along(StockList), \(i) {
    Out <- R0[[i]] / Reduce(`+`, R0[Key == Key[i]])
    Out[!is.finite(Out)] <- 1
    Out
  }) |> stats::setNames(Names)
}

# adds the derived `RecFrac` to the Pars of SurvivalSRR stocks
.AddSurvivalRecFrac <- function(StockList) {
  IsSurvival <- purrr::map_lgl(StockList, \(s) identical(s@SRR@Model, 'SurvivalSRR'))
  if (!any(IsSurvival))
    return(StockList)
  RecFrac <- .SRRRecFrac(StockList)
  for (i in which(IsSurvival))
    StockList[[i]]@SRR@Pars$RecFrac <- RecFrac[[i]]
  StockList
}
