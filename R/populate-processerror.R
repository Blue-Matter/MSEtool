#' Populate a Process Error Object
#'
#' Populate a [ProcessError()] object: structure `SD` and `AC` by simulation
#' and age class, calculate them from the historical deviations if they are
#' not supplied, and generate the deviations that are not supplied.
#'
#' @param ProcessError A [ProcessError()] object to populate.
#' @param Ages An [Ages()] object defining age classes.
#' @param CurrentYear Numeric. Last historical year of the operating model.
#' @param Years Numeric vector of model years (time steps).
#' @param nSim Integer. Number of simulation replicates.
#' @param seed Seed for the generated deviations.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param force Logical. If `TRUE`, force re-population even if the object
#'   digest is unchanged.
#'
#' @return A populated [ProcessError()] object. When `SD` is `0` for all age
#'   classes and no deviations are supplied, `NDevHist` and `NDevProj` are
#'   `NULL` (no process error).
#'
#' @seealso [Populate()], [PopulateStock()]
#'
#' @examples
#' pe <- PopulateProcessError(ProcessError(SD = 0.2), Ages = Ages(10),
#'                            CurrentYear = 2025, Years = 2000:2045, nSim = 4)
#'
#' @export
PopulateProcessError <- function(ProcessError,
                                 Ages,
                                 CurrentYear,
                                 Years,
                                 nSim = 48,
                                 seed = NULL,
                                 silent = FALSE,
                                 force = FALSE) {
  argList <- list(Ages, CurrentYear, Years, nSim, seed)
  if (.CheckDigest(ProcessError, argList) && !force)
    return(ProcessError)

  PE <- .ResetDerived(ProcessError)
  Input <- PE
  if (is.null(PE@NDevHist) && is.null(PE@NDevProj) && all(PE@SD %||% 0 == 0))
    return(PE)

  .CheckInputs(PE)
  .CheckSimsNotIncreased(PE, nSim)
  .SetSeed(seed)

  Classes <- Ages@Classes
  HistTS  <- Years[floor(Years) <= CurrentYear]
  ProjTS  <- Years[floor(Years) > CurrentYear]
  .CheckRecDevDim(PE@NDevHist, length(HistTS), "NDevHist", "the number of historical years")
  .CheckRecDevDim(PE@NDevProj, length(ProjTS), "NDevProj", "the number of projection years")
  Hist <- .ProcErrorDevs(PE@NDevHist, Classes, HistTS)
  Proj <- .ProcErrorDevs(PE@NDevProj, Classes, ProjTS)

  Known <- !is.null(Hist) && !anyNA(Hist) && length(HistTS) > 2
  LogDev <- if (Known) lapply(seq_along(Classes), \(a) log(abind::adrop(Hist[, a, -1, drop = FALSE], 2)))
  ByAge <- function(Est) array(vapply(LogDev, Est, numeric(nrow(Hist))), c(nrow(Hist), length(Classes)))
  SD <- .ProcErrorByAge(PE@SD %||% if (Known) ByAge(.LogDevSD) else 0, Classes)
  AC <- .ProcErrorByAge(PE@AC %||% if (Known) ByAge(.LogDevAC) else 0, Classes)
  AC[!is.finite(AC)] <- 0
  PE@SD <- SD
  PE@AC <- AC
  PE@TruncSD <- PE@TruncSD %||% 3

  if (length(Classes) < 2 || (is.null(Hist) && is.null(Proj) && all(SD == 0))) {
    PE@NDevHist <- NULL
    PE@NDevProj <- NULL
    return(.FinishPopulate(.CheckOutput(PE, nSim, Ages, Years), Input, argList))
  }

  AgeDevs <- function(x, a) if (!is.null(x)) abind::adrop(x[, a, , drop = FALSE], 2)
  Gen <- lapply(seq_along(Classes)[-1], \(a) {
    Out <- GenRecDevs(SD = SD[, a], AC = AC[, a], TruncSD = PE@TruncSD, Ages = Ages(0),
                      HistYears = HistTS, ProjYears = ProjTS, nSim = nSim,
                      RecDevHist = AgeDevs(Hist, a), RecDevProj = AgeDevs(Proj, a),
                      Seed = paste(seed %||% 101, Classes[a], sep = '_'))
    list(Hist = .ProcErrorFirstStep(Out$RecDevHist, AgeDevs(Hist, a), HistTS),
         Proj = .ProcErrorFirstStep(Out$RecDevProj, AgeDevs(Proj, a), ProjTS))
  })
  PE@NDevHist <- .ProcErrorStack(lapply(Gen, `[[`, 'Hist'), Classes, HistTS)
  PE@NDevProj <- .ProcErrorStack(lapply(Gen, `[[`, 'Proj'), Classes, ProjTS)
  .FinishPopulate(.CheckOutput(PE, nSim, Ages, Years), Input, argList)
}

# SD or AC as [Sim, Age]
.ProcErrorByAge <- function(x, Classes) {
  if (!is.array(x)) {
    if (!length(x) %in% c(1, length(Classes)))
      cli::cli_abort('{.code ProcessError} {.arg SD} and {.arg AC} must have length 1 or one value per age class ({length(Classes)}).',
                     call = NULL)
    x <- array(x, c(1, length(x)))
  }
  dimnames(x) <- list(Sim = seq_len(nrow(x)), Age = if (ncol(x) == 1) Classes[1] else Classes)
  ExtendAges(x, Classes)
}

# supplied deviations as [Sim, Age, Year]
.ProcErrorDevs <- function(x, Classes, Years) {
  if (is.null(x)) return(NULL)
  if (length(dim(x)) == 2)
    x <- array(x, c(1, dim(x)))
  dimnames(x) <- list(Sim = seq_len(dim(x)[1]),
                      Age = if (dim(x)[2] == 1) Classes[1] else Classes,
                      Year = Years)
  ExtendAges(x, Classes)
}

# generated deviations of seasonal models apply in the first time step of each calendar year
.ProcErrorFirstStep <- function(Out, Input, Years) {
  Later <- duplicated(floor(Years + 1e-8))
  if (!any(Later)) return(Out)
  Gen <- if (is.null(Input)) array(TRUE, dim(Out)) else is.na(ExtendSims(Input, nrow(Out)))
  Out[Gen & rep(Later, each = nrow(Out))] <- 1
  Out
}

.ProcErrorStack <- function(L, Classes, Years) {
  n <- max(vapply(L, nrow, integer(1)))
  Out <- array(1, c(n, length(Classes), length(Years)),
               dimnames = list(Sim = seq_len(n), Age = Classes, Year = Years))
  for (a in seq_along(L))
    Out[, a + 1, ] <- ExtendSims(L[[a]], n)
  Out
}
