#' Generate Stock-Recruitment Deviations
#'
#' Generate recruitment deviations for initial ages, historical years, and 
#' projected years, with optional auto-correlation and truncation.
#'
#' @param SD Numeric vector of standard deviations for the log recruitment
#'   deviations. This is the marginal standard deviation of the generated
#'   series, after autocorrelation and truncation.
#' @param AC Numeric vector of lag-1 (annual) autocorrelation coefficients
#'   (0 = no autocorrelation). Must be within -1 and 1, exclusive.
#' @param TruncSD Numeric. Number of standard deviations at which the log
#'   deviations are bounded. Because the latent spread is widened to preserve
#'   the marginal standard deviation, the realised bound is somewhat wider than
#'   `TruncSD * SD`. Default `3`.
#' @param Ages An [Ages()] object defining age classes.
#' @param HistYears Numeric vector of historical years.
#' @param ProjYears Numeric vector of projected years.
#' @param nSim Integer. Number of simulation replicates.
#' @param RecDevInit Optional array of initial age recruitment deviations.
#' @param RecDevHist Optional array of historical recruitment deviations.
#' @param RecDevProj Optional array of projected recruitment deviations.
#' @param Seed Optional seed. If supplied, each simulation's deviations are
#'   drawn from random number streams derived from `Seed` and the simulation
#'   number, so simulation `i` is the same for any `nSim`, and the projection
#'   deviations don't depend on the number of historical years. If `NULL`
#'   (default), the simulations are drawn in order from the current random
#'   number stream.
#'
#'
#' `GenRecDevs()` generates recruitment deviations across initial ages,
#' historical years, and projected years.
#'
#' If `RecDevInit`, `RecDevHist`, or `RecDevProj` are provided as non-NULL
#' arrays, their non-`NA` entries will not be overwritten and are returned
#' as-is. Individual `NA` entries (e.g. recent historical years not yet
#' supported by data in an imported assessment) are generated in their place,
#' chained via the same AR(1)/truncation process off the nearest known
#' deviation.
#'
#' For seasonal models (more than one time step per year), one deviation is
#' generated per calendar year and applied to every time step in that year, so
#' `SD` and `AC` describe the annual deviations. The initial-age deviations
#' are likewise shared by the cohorts that entered the population in the same
#' calendar year (`HistYears[1] - (Age - min(Ages@Classes))`). Supplied non-`NA` values are kept, and `NA` time
#' steps in a year with supplied values take that year's supplied deviation
#' (the geometric mean of its positive values; zeros mark non-recruiting time
#' steps).
#'
#' @return A list with three elements:
#' * `RecDevInit`: Array of recruitment deviations for initial ages.
#' * `RecDevHist`: Array of recruitment deviations for historical years.
#' * `RecDevProj`: Array of recruitment deviations for projection years.
#'
#' @examples
#' recdevs <- GenRecDevs(
#'   SD = 0.2,
#'   AC = 0.3,
#'   TruncSD = 3,
#'   Ages = Ages(10),
#'   HistYears = 2000:2020,
#'   ProjYears = 2021:2030,
#'   nSim = 5
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Recruitment Deviations](https://docs.openmse.com/tech-life-history.html#sec-tech-recdevs)
GenRecDevs <- function(SD = 0.2, 
                       AC = 0,
                       TruncSD = 3,
                       Ages = NULL,
                       HistYears = NULL, 
                       ProjYears = NULL,
                       nSim = 48,
                       RecDevInit = NULL,
                       RecDevHist = NULL,
                       RecDevProj = NULL,
                       Seed = NULL) {
  
  if (is.null(HistYears)) cli::cli_abort('`HistYears` cannot be NULL')
  if (is.null(ProjYears)) cli::cli_abort('`ProjYears` cannot be NULL')

  nInitRecDev <- length(Ages@Classes) - 1
  nHistTS <- length(HistYears)
  nProjTS <- length(ProjYears)

  .Normalize <- function(x, n, label) {
    if (is.null(x)) return(NULL)
    if (!is.array(x)) {
      if (length(x) != n)
        cli::cli_abort(c(
          "x" = "{.arg {label}} has length {.val {length(x)}} but {.val {n}} is expected.",
          "i" = "{.arg {label}} must have one value per age/year class."
        ))
      x <- array(x, dim = c(1, n))
    }
    x
  }
  RecDevInit <- .Normalize(RecDevInit, nInitRecDev, "RecDevInit")
  RecDevHist <- .Normalize(RecDevHist, nHistTS, "RecDevHist")
  RecDevProj <- .Normalize(RecDevProj, nProjTS, "RecDevProj")

  # A column needs generating if it wasn't supplied at all, or is NA in the
  # supplied array (any Sim row, since a single supplied row recycled across
  # `nSim` simulations means every simulation sees that NA).
  .ColRequired <- function(x, n) {
    if (is.null(x)) return(rep(TRUE, n))
    apply(is.na(x), 2, any)
  }
  initReq <- .ColRequired(RecDevInit, nInitRecDev)
  histReq <- .ColRequired(RecDevHist, nHistTS)
  projReq <- .ColRequired(RecDevProj, nProjTS)

  genInit <- is.null(RecDevInit) || any(initReq)
  genHist <- is.null(RecDevHist) || any(histReq)
  genProj <- is.null(RecDevProj) || any(projReq)

  if (!genInit && !genHist && !genProj) {
    dimnames(RecDevInit) <- list(Sim = 1:nrow(RecDevInit),
                                 Age = Ages@Classes[-1])
    dimnames(RecDevHist) <- list(Sim = 1:nrow(RecDevHist),
                                 Year = HistYears)
    dimnames(RecDevProj) <- list(Sim = 1:nrow(RecDevProj),
                                 Year = ProjYears)
    return(list(RecDevInit = RecDevInit,
                RecDevHist = RecDevHist,
                RecDevProj = RecDevProj))
  }

  SD <- rep(SD, nSim)[1:nSim]
  AC <- rep(AC, nSim)[1:nSim]
  AC[!is.finite(AC)] <- 0

  if (any(abs(AC) >= 1))
    cli::cli_abort("{.arg AC} must be within {.val {c(-1, 1)}} exclusive: an AR(1) process with {.code abs(AC) >= 1} has no stationary distribution.")

  if (!is.numeric(TruncSD) || length(TruncSD) != 1 || TruncSD <= 0)
    cli::cli_abort("{.arg TruncSD} must be a positive scalar")

  # One deviation per calendar year: seasonal time steps (and, for the initial
  # ages, cohorts born in the same calendar year) share a deviation, so `SD`
  # and `AC` describe the annual deviations. Annual models: one per column.
  # initial ages: a cohort of age class `a` entered the population (at the
  # youngest class) at HistYears[1] - (a - min(Ages@Classes))
  Blk <- list(Init = .RecDevYearBlocks(HistYears[1] - (Ages@Classes[-1] - Ages@Classes[1])),
              Hist = .RecDevYearBlocks(HistYears),
              Proj = .RecDevYearBlocks(ProjYears))
  nAll <- vapply(Blk, \(b) length(unique(b)), integer(1))

  BlkInit <- .CollapseRecDevBlocks(RecDevInit, Blk$Init)
  BlkHist <- .CollapseRecDevBlocks(RecDevHist, Blk$Hist)
  BlkProj <- .CollapseRecDevBlocks(RecDevProj, Blk$Proj)
  BlkInitReq <- .ColRequired(BlkInit, nAll[['Init']])
  BlkHistReq <- .ColRequired(BlkHist, nAll[['Hist']])
  BlkProjReq <- .ColRequired(BlkProj, nAll[['Proj']])

  Seed <- Seed %||% .NextDrawKey()
  Z <- if (is.null(Seed)) {
    All <- .SimDraws(\(i, n) stats::rnorm(n), nSim, sum(nAll), Key = NULL)
    Block <- rep(names(nAll), nAll)
    lapply(names(nAll), \(nm) All[, Block == nm, drop = FALSE]) |>
      stats::setNames(names(nAll))
  } else {
    lapply(names(nAll), \(nm) .SimDraws(\(i, n) stats::rnorm(n), nSim, nAll[[nm]],
                                        Key = paste(Seed, 'RecDev', nm, sep = '_'))) |>
      stats::setNames(names(nAll))
  }

  .SeedBlock <- function(x, req, n, mat) {
    known <- which(!req)
    if (length(known)) {
      nrowX <- nrow(x)
      for (i in seq_len(nSim)) mat[i, known] <- log(x[min(nrowX, i), known])
    }
    mat
  }
  logInit <- if (genInit) .SeedBlock(BlkInit, BlkInitReq, nAll[['Init']], Z$Init) else log(BlkInit)
  logHist <- if (genHist) .SeedBlock(BlkHist, BlkHistReq, nAll[['Hist']], Z$Hist) else log(BlkHist)
  logProj <- if (genProj) .SeedBlock(BlkProj, BlkProjReq, nAll[['Proj']], Z$Proj) else log(BlkProj)

  nInitBlk <- nAll[['Init']]
  period <- c(rep('Init', nInitBlk), rep('Hist', nAll[['Hist']]),
              rep('Proj', nAll[['Proj']]))
  required <- c(BlkInitReq, BlkHistReq, BlkProjReq)
  YearsSeq <- which(required)
  firstHistPos   <- nInitBlk + 1

  # RecDevInit is stored in ascending-age order (see calc-initial-timestep.R):
  # column 1 is `Ages@Classes[2]`, the age one year before HistYears[1] and so
  # the chronologically nearest Init deviation to Hist. The last column is
  # the oldest age, i.e. the furthest deviation in the past.
  nearestInitPos <- if (nInitBlk > 0) 1L else NA_integer_
  histSeedsFromLastInit <- nInitBlk > 0 && required[firstHistPos - 1]

  init_sim <- if (genInit) seq_len(nSim) else pmin(nrow(logInit), seq_len(nSim))
  hist_sim <- if (genHist) seq_len(nSim) else pmin(nrow(logHist), seq_len(nSim))
  proj_sim <- if (genProj) seq_len(nSim) else pmin(nrow(logProj), seq_len(nSim))

  for (i in seq_len(nSim)) {
    logRecDevs <- c(logInit[init_sim[i], ],
                    logHist[hist_sim[i], ],
                    logProj[proj_sim[i], ])

    for (t in seq_along(YearsSeq)) {
      pos <- YearsSeq[t]

      if (pos == firstHistPos && nInitBlk > 0 && !histSeedsFromLastInit) {
        prevVal <- .DevToLatent(logRecDevs[nearestInitPos], SD[i], TruncSD)
        logRecDevs[pos] <- AC[i] * prevVal + logRecDevs[pos] * sqrt(1 - AC[i]^2)
        next
      }

      if (pos == 1) next

      prevPos <- pos - 1
      prevVal <- logRecDevs[prevPos]
      if (!required[prevPos]) prevVal <- .DevToLatent(prevVal, SD[i], TruncSD)
      logRecDevs[pos] <- AC[i] * prevVal + logRecDevs[pos] * sqrt(1 - AC[i]^2)
    }

    logRecDevs[required] <- .LatentToDev(logRecDevs[required], SD[i], TruncSD)

    if (genInit) logInit[i, ] <- logRecDevs[period == 'Init']
    if (genHist) logHist[i, ] <- logRecDevs[period == 'Hist']
    if (genProj) logProj[i, ] <- logRecDevs[period == 'Proj']
  }

  RecDevInit <- if (genInit) .ExpandRecDevBlocks(logInit, RecDevInit, initReq, Blk$Init) else RecDevInit
  RecDevHist <- if (genHist) .ExpandRecDevBlocks(logHist, RecDevHist, histReq, Blk$Hist) else RecDevHist
  RecDevProj <- if (genProj) .ExpandRecDevBlocks(logProj, RecDevProj, projReq, Blk$Proj) else RecDevProj
  
  dimnames(RecDevInit) <- list(Sim = 1:nrow(RecDevInit),
                               Age = Ages@Classes[-1])
  dimnames(RecDevHist) <- list(Sim = 1:nrow(RecDevHist),
                               Year = HistYears)
  dimnames(RecDevProj) <- list(Sim = 1:nrow(RecDevProj),
                               Year = ProjYears)
  
  list(RecDevInit = RecDevInit,
       RecDevHist = RecDevHist,
       RecDevProj = RecDevProj)
}

# block ids (in order of appearance) of the calendar years of `x`
.RecDevYearBlocks <- function(x) {
  yr <- floor(as.numeric(x) + 1e-8)
  match(yr, unique(yr))
}

# supplied deviations [Sim, step] -> one per block: the geometric mean of the
# positive values in each block (zeros mark non-recruiting time steps; NA if
# the block has none)
.CollapseRecDevBlocks <- function(x, blk) {
  if (is.null(x) || !length(blk) || !anyDuplicated(blk)) return(x)
  x <- as.matrix(x)
  out <- vapply(seq_len(max(blk)), \(b) {
    v <- x[, blk == b, drop = FALSE]
    v[!is.na(v) & v <= 0] <- NA
    v <- log(v)
    apply(v, 1, \(r) if (all(is.na(r))) NA_real_ else exp(mean(r, na.rm = TRUE)))
  }, numeric(nrow(x)))
  matrix(out, nrow = nrow(x))
}

# block log-deviations [Sim, block] -> deviations [Sim, step], keeping the
# supplied values of the steps that did not need generating
.ExpandRecDevBlocks <- function(logB, x, req, blk) {
  out <- exp(logB[, blk, drop = FALSE])
  known <- which(!req)
  if (!is.null(x) && length(known))
    for (i in seq_len(nrow(out))) out[i, known] <- x[min(nrow(x), i), known]
  out
}

# standard deviation and lag-1 autocorrelation of log deviations by row ([Sim, Year])
.LogDevSD <- function(logDev) apply(logDev, 1, \(d) stats::sd(d, na.rm = TRUE))

.LogDevAC <- function(logDev) {
  apply(logDev, 1, \(d) stats::acf(d, lag.max = 1, plot = FALSE, na.action = stats::na.pass)$acf[2])
}
