#' Populate a Maturity Object
#'
#' Populate a `Maturity` object by generating maturity-at-age or maturity-at-weight
#' values for a stock, expanding parameters across simulation replicates and years,
#' and optionally calculating values at length.
#'
#' @param Maturity A [Maturity()] object to populate.
#' @param Ages An [Ages()] object defining age classes. 
#' @param Length A [Length()] object. Required if the maturity model depends on
#'   length-at-age.
#' @param Weight A [Weight()] object. Required if the maturity model depends on
#'   weight-at-age.
#' @param Years Numeric vector of model years. 
#' @param nSim Integer. Number of simulation replicates.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param CalcAtLength Logical. If `TRUE`, calculate maturity-at-length values
#'   from age-based arrays.
#' @param force Logical. If `TRUE`, force re-population even if the object
#'   digest is unchanged.
#'
#' @details
#' `PopulateMaturity()` handles population of maturity-at-age or maturity-at-weight
#' for a stock. Steps include:
#'
#' * Structuring model parameters across `nSim` and `Years`
#' * Resolving the maturity model class
#' * Generating mean maturity at age, at length, or at weight as appropriate
#' * Converting between mean-at-length/weight and mean-at-age
#' * Adding stochastic variation
#' * Setting semelparous array if applicable
#'
#'
#' @return
#' A populated [Maturity()] object.
#'
#' @seealso
#' [Populate()], [PopulateStock()], [PopulateLength()], [PopulateWeight()]
#'
#' @examples
#' Ages   <- AlbacoreExStock@@Ages
#' Length <- PopulateLength(AlbacoreExStock@@Length, Ages = Ages, Years = 2000:2025, nSim = 10)
#' Weight <- PopulateWeight(AlbacoreExStock@@Weight, Ages = Ages, Length = Length,
#'   Years = 2000:2025, nSim = 10)
#' M <- PopulateMaturity(
#'   AlbacoreExStock@@Maturity,
#'   Ages = Ages,
#'   Length = Length,
#'   Weight = Weight,
#'   Years = 2000:2025,
#'   nSim = 10,
#'   CalcAtLength = TRUE,
#'   seed = 123
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Maturity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-maturity)
PopulateMaturity <- function(Maturity,
                             Ages = NULL,
                             Length = NULL,
                             Weight = NULL,
                             Years = NULL,
                             nSim = 5,
                             seed = NULL,
                             silent = FALSE,
                             CalcAtLength = FALSE,
                             force = FALSE) {
  
  Ages  <- DefaultAges(Ages)
  Years <- DefaultYears(Years)
  nSim  <- .GetNSim(Maturity, nSim)
  
  argList <- list(Ages, Length, Weight, nSim, Years, CalcAtLength, seed)
  
  if (EmptyObject(Maturity)) 
    cli::cli_abort('{.val Maturity} is required but is currently empty')

  if (.CheckDigest(Maturity, argList) & !force) 
    return(Maturity)
  
  Maturity <- .ResetDerived(Maturity)
  Input <- Maturity

  .CheckInputs(Maturity)
  .CheckSimsNotIncreased(Maturity, nSim)
  Maturity@MeanAtAge <- .NameAtAge(Maturity@MeanAtAge, Ages, Years, cl = 'maturity')
  Maturity <- .NameAtSize(Maturity, 'MeanAtLength', Length, Years)
  Maturity <- .NameAtSize(Maturity, 'MeanAtWeight', Weight, Years)
  .SetSeed(seed)
  
  Maturity@Pars  <- .StructurePars(Pars = .AddDefaultPars(Maturity), nSim, Years)
  Maturity@Model <- .FindModel(Maturity)
  ModelClass     <- .SizeModelClass(Maturity@Model, what = 'Maturity')
  
  if (!is.null(ModelClass)) {
    if (grepl("at-Length", ModelClass)) {
      .CheckRequiredObject(Length, "length", "Length")
      .CheckRequiredObject(Ages, "ages", "Ages")
      Length <- PopulateLength(Length, 
                               Ages   = Ages, 
                               Years  = Years, 
                               nSim   = nSim,
                               ALK    = TRUE,
                               seed   = seed,
                               silent  = silent)
      
      Maturity <- .PopulateMeanAtLength(
        object = Maturity, 
        Length = Length, 
        Years = Years, 
        Ages = Ages, 
        seed = seed, 
        silent = silent
      )
      
    } else if (grepl("at-Weight", ModelClass)) {
      Maturity <- .PopulateMeanAtWeight(
        object = Maturity, 
        Weight = Weight, 
        Years  = Years, 
        Ages   = Ages,
        seed   = seed,
        silent = silent
      )
    } else {
      Maturity <- .PopulateMeanAtAge(Maturity, Ages, Years)
    }
  }
  
  Maturity <- .MeanAtLength2MeanAtAge(Maturity, Length)
  Maturity <- .MeanAtWeight2MeanAtAge(Maturity, Weight)

  .CheckPopulated(Maturity@MeanAtAge, "Maturity")
  Maturity <- .AddAtAgeDimnames(Maturity, Ages, Years)
  
  if (CalcAtLength)
    Maturity <- .MeanAtAge2MeanAtLength(Maturity, Length)


  # Semelparous
  if (inherits(Maturity@Semelparous, "array")) {
    
  } else {
    if (isTRUE(as.logical(Maturity@Semelparous))) {
      Maturity@Semelparous <- Maturity@MeanAtAge
    } else {
      Maturity@Semelparous <- Maturity@MeanAtAge
      Maturity@Semelparous[] <- 0
    }
  }
  
  if (is.null(dimnames(Maturity@Semelparous))) {
    dd <- dim(Maturity@Semelparous)
    dimnames(Maturity@Semelparous) <- list(
      Sim=1:dd[1],
      Age=Ages@Classes[1:dd[2]],
      Year=Years[1:dd[3]]
    )
  }
  
  .FinishPopulate(.CheckOutput(.SetAgeDimnames(Maturity, Ages), nSim, Ages, Years), Input, argList)
}
