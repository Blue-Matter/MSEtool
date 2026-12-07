#' Populate a Length Object
#'
#' Populate a `Length` object by generating stochastic length-at-age values,
#' expanding parameters across simulation replicates and years, and optionally
#' constructing age–length keys.
#'
#'
#' @param Length A [Length()] object to populate.
#' @param Ages An [Ages()] object defining age classes. If `NULL`, defaults
#'   ages 0:10 are used.
#' @param Years Numeric vector of model years. If `NULL`, defaults years
#' `seq(1950, CurrentYear + 5)` are used.
#' @param nSim Integer. Number of simulation replicates.
#' @param ALK Logical. If `TRUE`, populate age–length keys.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param force Logical. If `TRUE`, force re-population even if the object
#'   digest is unchanged.
#'
#' @details
#' `PopulateLength()` expands length-at-age parameters and generates stochastic
#' realizations across simulations and years. Population involves:
#'
#' * Structuring model parameters across `nSim` and `Years`
#' * Resolving the length-at-age model
#' * Generating mean and random length-at-age values
#' * Expanding coefficients of variation
#' * Optionally constructing age–length keys
#'
#' To avoid unnecessary recomputation, a digest of the length object and key
#' arguments is checked before population. If the digest is unchanged and
#' `force = FALSE`, the input object is returned unchanged.
#'
#' @return
#' A populated [Length()] object.
#'
#' @seealso
#' [Populate()], [PopulateStock()]
#'
#' @examples
#' Length <- PopulateLength(
#'   AlbacoreExStock@@Length,
#'   Ages = AlbacoreExStock@@Ages,
#'   Years = 2000:2025,
#'   nSim = 10,
#'   ALK = TRUE,
#'   seed = 123
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Length-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-laa)
PopulateLength <- function(Length,
                           Ages = NULL,
                           Years = NULL,
                           nSim = 5,
                           ALK = TRUE,
                           seed = NULL,
                           silent = FALSE,
                           force = FALSE) {
  Ages  <- DefaultAges(Ages)
  Years <- DefaultYears(Years)
  nSim  <- .GetNSim(Length, nSim)
  
  argList <- list(Ages, nSim, Years, ALK, seed)
  
  if (EmptyObject(Length)) 
    return(Length)
  
  # cli::cli_abort('{.val Length} is required but is currently empty')
  
  if (.CheckDigest(Length, argList) & !force) 
    return(Length)
  
  Length <- .ResetDerived(Length)
  Input <- Length

  .CheckInputs(Length)
  .CheckSimsNotIncreased(Length, nSim)
  Length@MeanAtAge <- .NameAtAge(Length@MeanAtAge, Ages, Years, cl = 'length')
  .SetSeed(seed)
  Spec <- list(Pars = Length@Pars, CVatAge = Length@CVatAge)
  
  Length@Pars    <- .StructurePars(Pars = .AddDefaultPars(Length), nSim, Years)
  Length@Model   <- .FindModel(Length)
  .SizeModelClass(Length@Model, 'Age', 'Length')
  Length         <- .PopulateMeanAtAge(Length, Ages, Years)
  .CheckCVatAgeLength(Length@CVatAge, Ages, 'length')
  Length@CVatAge <- .StructureCV(Length@CVatAge, nSim)
  dd             <- dim(Length@CVatAge)
  
  if (is.null(dimnames(Length@CVatAge)) && !is.null(Length@CVatAge)) {
    dimnames(Length@CVatAge) <- list(
      Sim = (1:nSim)[1:dd[1]],
      Age = Ages@Classes[1:dd[2]],
      Year = Years[1:dd[3]]
    )
  }
  
  if (is.null(Length@CVatAge)) 
    ALK <- FALSE
  
  if (!is.null(Length@CVatAge)) 
    Length <- .PopulateClasses(Length, .SpecMaxBin(Length, Spec$Pars, Spec$CVatAge, Ages, Years))
  
  Length <- .AddAtAgeDimnames(Length, Ages, Years)
  
  if (ALK && !is.null(Length@Classes) && is.null(Length@ALK))  {
    Length <- .PopulateASK(object = Length, 
                          Ages   = Ages, 
                          silent = silent)
  }
    
  .FinishPopulate(.CheckOutput(.SetAgeDimnames(Length, Ages), nSim, Ages, Years), Input, argList)
}


