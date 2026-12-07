#' Populate a Fecundity Object
#'
#' Populate a `Fecundity` object by generating mean-at-age values, adding 
#' stochastic deviations, and optionally calculating fecundity-at-length. Handles
#' models that depend on age, length, or weight.
#'
#' @param Fecundity A [Fecundity()] object to populate.
#' @param Ages An [Ages()] object defining age classes.
#' @param Length A [Length()] object. Required if the fecundity model depends on
#'   length-at-age.
#' @param Weight A [Weight()] object. Required if the fecundity model depends on
#'   weight-at-age.
#' @param Maturity A [Maturity()] object. Required to calculate fecundity as egg
#'   production of mature individuals.
#' @param Years Numeric vector of model years.
#' @param nSim Integer. Number of simulation replicates.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical. If `TRUE`, suppress informational messages.
#' @param CalcAtLength Logical. If `TRUE`, calculate fecundity-at-length values
#'   from age-based arrays.
#' @param force Logical. If `TRUE`, force re-population even if the object
#'   digest is unchanged.
#'
#' @details
#' `PopulateFecundity()` handles population of mean fecundity-at-age for a stock.
#' Steps include:
#'
#' * Structuring model parameters across `nSim` and `Years`
#' * Resolving the fecundity model class
#' * Generating mean fecundity at age, or at length if applicable
#' * Converting between mean-at-length and mean-at-age
#' * Multiplying by maturity to represent egg production of mature individuals
#' * Adding stochastic variation
#'
#' @return
#' A populated [Fecundity()] object.
#'
#' @seealso
#' [Populate()], [PopulateStock()], [PopulateLength()], [PopulateWeight()],
#' [PopulateMaturity()]
#'
#' @examples
#' Ages     <- AlbacoreExStock@@Ages
#' Length   <- PopulateLength(AlbacoreExStock@@Length, Ages = Ages, Years = 2000:2025, nSim = 5)
#' Weight   <- PopulateWeight(AlbacoreExStock@@Weight, Ages = Ages, Length = Length,
#'   Years = 2000:2025, nSim = 5)
#' Maturity <- PopulateMaturity(AlbacoreExStock@@Maturity, Ages = Ages,
#'   Length = Length, Weight = Weight, Years = 2000:2025, nSim = 5)
#' F_pop <- PopulateFecundity(
#'   AlbacoreExStock@@Fecundity,
#'   Ages = Ages,
#'   Length = Length,
#'   Weight = Weight,
#'   Maturity = Maturity,
#'   Years = 2000:2025,
#'   nSim = 5,
#'   seed = 123,
#'   CalcAtLength = TRUE
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Fecundity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-fecundity)
PopulateFecundity <- function(Fecundity,
                              Ages = NULL,
                              Length = NULL,
                              Weight = NULL,
                              Maturity = NULL,
                              Years = NULL,
                              nSim = 5,
                              seed = NULL,
                              silent = FALSE,
                              CalcAtLength = FALSE,
                              force = FALSE) {
  Fecundity <- UpdateSlots(Fecundity)
  Ages  <- DefaultAges(Ages)
  Years <- DefaultYears(Years)
  nSim  <- .GetNSim(Fecundity, nSim)
  
  argList <- list(Ages, Length, Weight, Maturity, nSim, Years, CalcAtLength, seed)

  if (.CheckDigest(Fecundity, argList) & !force)
    return(Fecundity)

  # fecundity derived from weight x maturity is recalculated when these change
  Fecundity <- .ResetDerived(Fecundity)
  Input <- Fecundity

  # no fecundity model or values: weight x maturity, which then follows the
  # same steps (CalcAtLength, dimnames) as supplied values
  if (EmptyObject(Fecundity))
    Fecundity@MeanAtAge <- .FecundityFromWeightMaturity(Ages, Length, Weight, Maturity,
                                                        Years, nSim, seed)

  .CheckInputs(Fecundity)
  .CheckSimsNotIncreased(Fecundity, nSim)
  Fecundity@MeanAtAge <- .NameAtAge(Fecundity@MeanAtAge, Ages, Years, cl = 'fecundity')
  Fecundity <- .NameAtSize(Fecundity, 'MeanAtLength', Length, Years)
  Fecundity <- .NameAtSize(Fecundity, 'MeanAtWeight', Weight, Years)
  .SetSeed(seed)
  
  Fecundity@Pars <- .StructurePars(Pars = .AddDefaultPars(Fecundity), nSim, Years)
  Fecundity@Model <- .FindModel(Fecundity)
  
  if ((is.null(Fecundity@Model) || all(is.na(Fecundity@Pars))) &&
      is.null(Fecundity@MeanAtAge) && is.null(Fecundity@MeanAtLength) &&
      is.null(Fecundity@MeanAtWeight))
    Fecundity@MeanAtAge <- .FecundityFromWeightMaturity(Ages, Length, Weight, Maturity,
                                                        Years, nSim, seed)
  
  ModelClass <- .SizeModelClass(Fecundity@Model, what = 'Fecundity')
  if (!is.null(ModelClass)) {
    if (grepl("at-Length", ModelClass)) {
      .CheckRequiredObject(Length, "length", "Length")
      Length <- PopulateLength(Length, 
                               Ages = Ages, 
                               Years = Years, 
                               nSim = nSim)
      
      Fecundity <- .PopulateMeanAtLength(
        object = Fecundity, 
        Length = Length, 
        Years = Years, 
        Ages = Ages, 
        seed = seed,
        silent = silent
      )
    } else if (grepl("at-Weight", ModelClass)) {
      Fecundity <- .PopulateMeanAtWeight(
        object = Fecundity,
        Weight = Weight,
        Years  = Years,
        Ages   = Ages,
        seed   = seed,
        silent = silent
      )
    } else {
      Fecundity <- .PopulateMeanAtAge(Fecundity, Ages, Years)
    }
  }
  
  Fecundity <- .MeanAtLength2MeanAtAge(Fecundity, Length)
  Fecundity <- .MeanAtWeight2MeanAtAge(Fecundity, Weight)

  Fecundity <- .AddAtAgeDimnames(Fecundity, Ages, Years)
  
  if (CalcAtLength) 
    Fecundity <- .MeanAtAge2MeanAtLength(Fecundity, Length)
  
  Fecundity <- .AddAtLengthDimnames(Fecundity, Years, 'Fecundity')
  
  .FinishPopulate(.CheckOutput(.SetAgeDimnames(Fecundity, Ages), nSim, Ages, Years), Input, argList)
}

.FecundityFromWeightMaturity <- function(Ages, Length, Weight, Maturity, Years, nSim, seed) {
  .CheckRequiredObject(Ages, "ages", "Ages")
  .CheckRequiredObject(Weight, "weight", "Weight")
  .CheckRequiredObject(Maturity, "maturity", "Maturity")
  CalcAtLength <- !is.null(Length) && !EmptyObject(Length)

  Weight <- PopulateWeight(Weight, Ages = Ages, Length = Length, Years = Years,
                           nSim = nSim, AWK = FALSE, CalcAtLength = CalcAtLength,
                           seed = seed)
  Maturity <- PopulateMaturity(Maturity, Ages = Ages, Length = Length, Weight = Weight,
                               Years = Years, nSim = nSim, seed = seed)
  ArrayMultiply(array1 = Weight@MeanAtAge, array2 = Maturity@MeanAtAge)
}
