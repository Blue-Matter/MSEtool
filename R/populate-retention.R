#' Populate a Retention Object
#'
#' Populates a `Retention` object with mean-at-age, mean-at-length, or 
#' mean-at-weight values.
#'
#' @param Retention A [Retention()] object to populate.
#' @param Ages An [Ages()] object defining age classes.
#' @param Length A [Length()] object. Required if the retention model depends 
#'   on length-at-age.
#' @param Weight A [Weight()] object. Required if the retention model depends 
#'   on weight-at-age.
#' @param Maturity A [Maturity()] object. Required if `isRel = TRUE` to
#'   scale retention relative to maturity `L50`.
#' @param Selectivity A populated [Selectivity()] object. Optional, but
#'   recommended whenever the retention model is defined at length or weight:
#'   used to weight the age-length key when collapsing retention-at-length (or
#'   -weight) to retention-at-age, so that the result reflects the length
#'   distribution of fish the fleet actually catches at each age rather than
#'   the unconditional population length distribution at age. Ignored for
#'   retention models defined directly at age.
#' @param nSim Integer. Number of simulation replicates.
#' @param Years Numeric vector of model years.
#' @param nArea Integer. Number of spatial areas.
#' @param CalcAtLength Logical; if `TRUE`, calculates mean-at-length from 
#'   age-based arrays.
#' @param seed Integer. Random seed used for stochastic generation.
#' @param silent Logical; if `TRUE`, suppresses informational messages.
#' @param force Logical; if `TRUE`, forces re-population even if digest 
#'   indicates object is current.
#' @param replace Used internally.
#' @param ASKOverride Used internally. 
#'
#' @details
#' `PopulateRetention()` handles population of retention-at-age, retention-
#' at-length, or retention-at-weight. Steps include:
#' 
#' * Resolving the retention model class and applying relative scaling to
#'   maturity if `isRel = TRUE`
#' * Generating mean retention at age, length, or weight as appropriate
#' * Converting between mean-at-length/weight and mean-at-age
#' * Adding stochastic variation
#' * Adding an 'Area' dimension and setting dimension names
#'
#' @return
#' A populated [Retention()] object.
#'
#' @examples
#' Ages     <- AlbacoreExStock@@Ages
#' Length   <- PopulateLength(AlbacoreExStock@@Length, Ages = Ages, Years = 2000:2025, nSim = 5)
#' Weight   <- PopulateWeight(AlbacoreExStock@@Weight, Ages = Ages, Length = Length,
#'   Years = 2000:2025, nSim = 5)
#' Maturity <- PopulateMaturity(AlbacoreExStock@@Maturity, Ages = Ages,
#'   Length = Length, Weight = Weight, Years = 2000:2025, nSim = 5)
#' Sel      <- PopulateSelectivity(DomeExFleet@@Selectivity, Ages = Ages,
#'   Length = Length, Weight = Weight, Maturity = Maturity, Years = 2000:2025, nSim = 5)
#' Ret_pop <- PopulateRetention(
#'   DomeExFleet@@Retention, Ages = Ages, Length = Length, Weight = Weight,
#'   Maturity = Maturity, Selectivity = Sel, Years = 2000:2025, nSim = 5
#' )
#'
#' @export
#' @seealso openMSE Technical Manual: [Populating an Operating Model](https://docs.openmse.com/concept-populate.html), [Retention](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-retention)
PopulateRetention <- function(Retention,
                              Ages = NULL,
                              Length = NULL,
                              Weight = NULL,
                              Maturity = NULL,
                              Selectivity = NULL,
                              nSim = 5,
                              Years = NULL,
                              nArea = 1,
                              CalcAtLength = TRUE,
                              seed = NULL,
                              silent = FALSE,
                              force = FALSE,
                              replace = FALSE,
                              ASKOverride = NULL) {

  argList <- list(Ages, Length, Years, nSim, CalcAtLength, seed, Selectivity,
                  if (.IsRelativePars(Retention)) Maturity) # relative Pars scaled by maturity L50
  
  Ages  <- DefaultAges(Ages)
  Years <- DefaultYears(Years)
  nSim  <- .GetNSim(Retention, nSim)
  
  if (.CheckDigest(Retention, argList) & !force)
    return(Retention)

  Retention <- .ResetDerived(Retention)
  Input <- Retention

  # Default: fully retained if object is empty
  if (EmptyObject(Retention)) {
    Retention@MeanAtAge <- array(1, dim = c(1, length(Ages@Classes), 1, 1))
    dimnames(Retention@MeanAtAge) <- list(
      Sim = 1,
      Age = Ages@Classes,
      Year = Years[1],
      Area = 1
    )
    
    Retention@Classes <- Length@Classes
    Retention@MeanAtLength <- array(1, dim = c(1, length(Retention@Classes), 1, 1))
    dimnames(Retention@MeanAtLength) <- list(
      Sim = 1,
      Class = Retention@Classes,
      Year = Years[1],
      Area = 1
    )
    
    return(.FinishPopulate(.CheckOutput(Retention, nSim, Ages, Years, nArea), Input, argList))
  }
  
  .CheckInputs(Retention)
  .CheckSimsNotIncreased(Retention, nSim)
  if (.NotAtLength(Retention))
    Retention@isAtLength <- FALSE
  Retention@MeanAtAge <- .NameAtAge(Retention@MeanAtAge, Ages, Years, nArea, cl = 'retention')
  Retention <- .NameAtSize(Retention, 'MeanAtLength', Length, Years, nArea)
  Retention <- .NameAtSize(Retention, 'MeanAtWeight', Weight, Years, nArea)
  .SetSeed(seed)
  
  Retention@Pars <- .StructurePars(Pars = .AddDefaultPars(Retention), nSim, Years, nArea)
  Retention@Model <- .FindModel(Retention)
  
  ModelClass <- .SizeModelClass(Retention@Model)
  
  if (!is.null(ModelClass)) {
    Retention <- .ScaleRelPars(Retention, Maturity, ModelClass, Ages, Length,
                               Weight, Years, nSim, "Retention")

    if (grepl("at-Length", ModelClass)) {
      Retention <- .PopulateMeanAtLength(
        object = Retention, 
        Length = Length, 
        Years = Years, 
        Ages = Ages, 
        seed = seed,
        silent = silent
      )
  
    } else if (grepl("at-Weight", ModelClass)) {
      Retention <- .PopulateMeanAtWeight(
        object = Retention, 
        Weight = Weight, 
        Years = Years, 
        Ages = Ages, 
        seed = seed,
        silent = silent
      )
      

    } else if (grepl("at-Age", ModelClass)) {
      Retention <- .PopulateMeanAtAge(
        object = Retention, 
        Ages= Ages, 
        Years = Years)
    }
  }
  
  hasSelectivity <- !is.null(Selectivity) &&
    (!is.null(Selectivity@MeanAtLength) || !is.null(Selectivity@MeanAtWeight))

  if (is.null(Retention@MeanAtAge) && !is.null(Retention@MeanAtLength) && hasSelectivity) {
    Retention <- .WeightedAtSize2AtAge(Retention, Selectivity, Length)
  } else if (is.null(Retention@MeanAtAge) && !is.null(Retention@MeanAtWeight) && hasSelectivity) {
    Retention <- .WeightedAtSize2AtAge(Retention, Selectivity, Weight)
  } else {
    Retention <- .MeanAtLength2MeanAtAge(Retention, Length, max1 = FALSE)
    Retention <- .MeanAtWeight2MeanAtAge(Retention, Weight, max1 = FALSE)
  }
  Retention <- .AddAtAgeDimnames(Retention, Ages, Years)
  
  if (CalcAtLength && !is.null(Length@ALK)) {
    Retention <- .MeanAtAge2MeanAtLength(
      object = Retention, 
      Length = Length, 
      replace = replace, 
      Years = Years,
      ASK = ASKOverride)
  }
  
  # Add Area dimension
  Retention@MeanAtLength <- AddDimension(Retention@MeanAtLength, "Area")
  Retention@MeanAtWeight <- AddDimension(Retention@MeanAtWeight, "Area")
  Retention@MeanAtAge    <- AddDimension(Retention@MeanAtAge, "Area")
  
  # Add dimension names if missing
  Retention <- .AddAtAgeDimnames(Retention, Ages, Years)
  Retention <- .AddAtLengthDimnames(Retention, Years)
  Retention <- .AddAtWeightDimnames(Retention, Years)
  
  .FinishPopulate(.CheckOutput(.SetAgeDimnames(Retention, Ages), nSim, Ages, Years, nArea), Input, argList)
}

# schedule supplied only at age or at weight: no Pars, Model, or at-length values
.NotAtLength <- function(object) {
  (!is.null(object@MeanAtAge) || !is.null(object@MeanAtWeight)) && is.null(object@MeanAtLength) &&
    !length(object@Pars) && is.null(object@Model)
}
