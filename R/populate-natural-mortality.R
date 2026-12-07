#' Populate a Natural Mortality Object
#'
#' Populate a `NaturalMortality` object by generating stochastic natural
#' mortality-at-age values, expanding parameters across simulation replicates
#' and years, and optionally calculating values at length.
#'
#' @param NaturalMortality A [NaturalMortality()] object to populate.
#' @param Ages An [Ages()] object defining age classes. 
#' @param Length A [Length()] object. Required if the mortality model depends on
#'   length-at-age.
#' @param Weight A [Weight()] object. Required if the mortality model depends on
#'   weight, or `MeanAtWeight` is supplied.
#' @param Years Numeric vector of model years. 
#' @param nSim Integer. Number of simulation replicates.
#' @param CalcAtLength Logical. If `TRUE`, calculate mortality-at-length values
#'   from age-based arrays.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param force Logical. If `TRUE`, force re-population even if the object
#'   digest is unchanged.
#'
#' @details
#' `PopulateNaturalMortality()` handles natural mortality-at-age population for
#' a stock, including stochastic generation and propagation across simulations
#' and years. Steps include:
#'
#' * Structuring model parameters across `nSim` and `Years`
#' * Resolving the mortality model class
#' * Generating mean natural mortality at age or at length
#' * Converting between mean-at-length and mean-at-age if necessary
#' * Adding stochastic variation
#'
#'
#' @return
#' A populated [NaturalMortality()] object.
#'
#' @seealso
#' [Populate()], [PopulateStock()], [PopulateLength()]
#'
#' @examples
#' Ages   <- AlbacoreExStock@@Ages
#' Length <- PopulateLength(AlbacoreExStock@@Length, Ages = Ages, Years = 2000:2025, nSim = 10)
#' NM <- PopulateNaturalMortality(
#'   AlbacoreExStock@@NaturalMortality,
#'   Ages = Ages,
#'   Length = Length,
#'   Years = 2000:2025,
#'   nSim = 10,
#'   CalcAtLength = TRUE,
#'   seed = 123
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Natural Mortality](https://docs.openmse.com/tech-life-history.html#sec-tech-m)
PopulateNaturalMortality <- function(NaturalMortality,
                                     Ages = NULL,
                                     Length = NULL,
                                     Weight = NULL,
                                     Years = NULL,
                                     nSim = 5,
                                     CalcAtLength = FALSE,
                                     seed = NULL,
                                     silent = FALSE,
                                     force = FALSE) {
  
  NaturalMortality <- UpdateSlots(NaturalMortality)
  Ages  <- DefaultAges(Ages)
  Years <- DefaultYears(Years)
  nSim  <- .GetNSim(NaturalMortality, nSim)
  
  argList <- list(Ages, Length, Weight, nSim, Years, CalcAtLength, seed)
  
  if (EmptyObject(NaturalMortality)) {
    cli::cli_abort('{.val NaturalMortality} is required but is currently empty')
    return(NaturalMortality)
  }
  
  if (.CheckDigest(NaturalMortality, argList) & !force) {
    return(NaturalMortality)
  }
  
  NaturalMortality <- .ResetDerived(NaturalMortality)
  Input <- NaturalMortality

  .CheckInputs(NaturalMortality)
  .CheckSimsNotIncreased(NaturalMortality, nSim)
  NaturalMortality@MeanAtAge <- .NameAtAge(NaturalMortality@MeanAtAge, Ages, Years, cl = 'naturalmortality')
  NaturalMortality <- .NameAtSize(NaturalMortality, 'MeanAtLength', Length, Years)
  NaturalMortality <- .NameAtSize(NaturalMortality, 'MeanAtWeight', Weight, Years)
  .SetSeed(seed)
  
  NaturalMortality@Pars <- .StructurePars(Pars = .AddDefaultPars(NaturalMortality), nSim, Years)
  NaturalMortality@Model <- .FindModel(NaturalMortality)
  if (is.null(NaturalMortality@Model))
    NaturalMortality <- .PopulateMeanAtAge(object = NaturalMortality, 
                                          Ages= Ages, 
                                          Years = Years)
  
  ModelClass <- .SizeModelClass(NaturalMortality@Model, what = 'NaturalMortality')
  if (!is.null(ModelClass)) {
    if (grepl("at-Length", ModelClass)) {
      NaturalMortality <- .PopulateMeanAtLength(
        object = NaturalMortality, 
        Length = Length, 
        Years = Years, 
        Ages = Ages, 
        seed = seed,
        silent = silent
      )
    } else if (grepl("at-Weight", ModelClass)) {
      NaturalMortality <- .PopulateMeanAtWeight(
        object = NaturalMortality,
        Weight = Weight,
        Years  = Years,
        Ages   = Ages,
        seed   = seed,
        silent = silent
      )
    } else {
      NaturalMortality <- .PopulateMeanAtAge(
        object = NaturalMortality, 
        Ages= Ages, 
        Years = Years)
    }
  }
  
  NaturalMortality <- .MeanAtLength2MeanAtAge(NaturalMortality, Length)
  NaturalMortality <- .MeanAtWeight2MeanAtAge(NaturalMortality, Weight)
  if (CalcAtLength) {
    NaturalMortality <- .MeanAtAge2MeanAtLength(NaturalMortality, Length)
  }
  
  
  
  .FinishPopulate(.CheckOutput(.SetAgeDimnames(NaturalMortality, Ages), nSim, Ages, Years), Input, argList)
  
}
