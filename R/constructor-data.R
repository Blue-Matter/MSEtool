#' CatchData Constructor
#'
#' Construct a [catchdata-class] object storing observed landed catch or dead
#' discards and associated uncertainty.
#'
#' `Discards` always means dead discards. If discards were recorded as total
#' discards (dead and alive), multiply them by the discard mortality assumed in
#' the operating model (see [DiscardMortality()]) before adding them to a
#' [data-class] object.
#'
#' @param Name `character` or `NULL`. Fleet names, length `nFleet`.
#'   Default `NULL`.
#' @param Value `array` or `NULL`. Observed catch values with dimensions
#'   `[nYear x nFleet]`. Default `NULL`.
#' @param CV `array` or `NULL`. Coefficients of variation for the catch
#'   observations, matching the dimensions of `Value`. Default `NULL`.
#' @param Units `character` or `NULL`. Units of catch measurement, one element
#'   per fleet: `"Biomass"`, `"Number"`, or a mass or count unit (e.g. `"t"`,
#'   `"kg"`, `"n"`). Values are not rescaled, so catch in biomass must be in
#'   the OM's `Weight` units. Default `NULL`. See [CheckCatch()] for the
#'   consequences of `Landings` and `Discards` having mismatched units.
#' @param Ref `array` or `NULL`. Reference catch values (e.g., a historical
#'   baseline), matching the dimensions of `Value`. Default `NULL`.
#' @param RefCV `array` or `NULL`. Coefficients of variation for the reference
#'   values, matching the dimensions of `Ref`. Default `NULL`.
#'
#' @details
#' ## Usage
#'
#' All arguments are optional; an empty object is valid and slots are
#' populated later (e.g., when [Simulate()] generates historical data).
#'
#' ## Attaching to a Data Object
#'
#' ```r
#' Landings(data) <- CatchData(Value = myArray, CV = myCVArray)
#' Discards(data) <- CatchData(Value = myArray, CV = myCVArray)
#' ```
#'
#' @return A [catchdata-class] object.
#'
#' @seealso
#'
#' - [catchdata-class] for the class definition.
#' - [data-class] and [Data()] for the enclosing data object.
#' - [CatchObs()] for the observation error structure that generates
#'   [catchdata-class] objects during simulation.
#'
#' @family data
#'
#' @examples
#' # Empty object
#' cd <- CatchData()
#'
#' # With values
#' yrs <- 2000:2020
#' fleets <- c("Trawl", "Longline")
#' val <- array(runif(length(yrs) * length(fleets)),
#'              dim = c(length(yrs), length(fleets)),
#'              dimnames = list(Year = yrs, Fleet = fleets))
#' cd <- CatchData(Name  = fleets,
#'                 Value = val,
#'                 CV    = array(0.1, dim = dim(val), dimnames = dimnames(val)),
#'                 Units = c("Biomass", "Biomass"))
#'
#' @export
#' @seealso openMSE Technical Manual: [The Data Object](https://docs.openmse.com/mp-data-object.html)
CatchData <- function(Name  = NULL,
                      Value = NULL,
                      CV    = NULL,
                      Units = NULL,
                      Ref   = NULL,
                      RefCV = NULL) {
  .Object <- methods::new("catchdata")
  if (!is.null(Name))  .Object@Name  <- Name
  if (!is.null(Value)) .Object@Value <- Value
  if (!is.null(CV))    .Object@CV    <- CV
  if (!is.null(Units)) .Object@Units <- Units
  if (!is.null(Ref))   .Object@Ref   <- Ref
  if (!is.null(RefCV)) .Object@RefCV <- RefCV
  methods::validObject(.Object)
  .Object
}

#' CompData Constructor
#'
#' Construct a [compdata-class] object storing age or size composition
#' observations of catch samples.
#'
#' @param Name `character` or `NULL`. Fleet names, length `nFleet`.
#'   Default `NULL`.
#' @param Value `array` or `NULL`. Composition counts with dimensions
#'   `[nYear x nFleet x nClass]`: the number of fish sampled in each class,
#'   not proportions. The total of each year and fleet is the observed
#'   sample size; see [CompObs()] for the simulation model. Default `NULL`.
#' @param Classes `numeric`, `list`, or `NULL`. The bins of the data, given
#'   by their lower bounds. For age compositions, a numeric vector shared by
#'   every fleet, length matching `dim(Value)[3]`. For size compositions, a
#'   `list` of numeric vectors, one per fleet (named to match `Name`), since
#'   fleets are not required to share a size-class grid -- see
#'   [compdata-class]. The bins need not match the age or length classes of
#'   the operating model: the first bin also holds the classes below it and
#'   the last bin those above it (see Details). Default `NULL`.
#' @param Units `character` or `NULL`. Units of the class variable
#'   (e.g., `"years"`, `"cm"`, `"mm"`). Default `NULL`.
#' @param Joint `logical` named by fleet, or `NULL`. Fleets whose
#'   compositions in the stock-specific objects of a slot are one sample per
#'   year (e.g. female and male compositions with a shared sample size); see
#'   [compdata-class]. Default `NULL` (no fleet joint).
#' @param Log `list`. Named list for diagnostic and audit logging.
#'   Default `list()`.
#' @param Misc `list`. Named list for additional metadata. Default `list()`.
#'
#' @details
#' ## Usage
#'
#' All arguments are optional; an empty object is valid and slots are
#' populated later (e.g., when [Simulate()] generates
#' historical data).
#'
#' ## Value Dimensions and Units
#'
#' `Value` stores counts, compositions are normalised
#' to sum to `SampleSize` within each year-fleet combination. The
#' simulation model that generates `Value` is defined in [CompObs()].
#'
#' ## Bins
#'
#' Observed compositions are conditioned on, and projected compositions
#' generated in, the bins given by `Classes`. The operating model's
#' composition (on its age classes, or the length classes of the fleet's
#' selectivity or of the stock) is summed into these bins: bin `k` holds the
#' classes from `Classes[k]` up to `Classes[k+1]`, the first bin also holds
#' the classes below `Classes[1]`, and the last bin all classes from its lower
#' bound up. A length class that spans two bins is split between them in
#' proportion to its overlap with each. For example, age bins
#' `c(1:15, 20, 25)` hold ages 0 and 1 in bin `1`, single ages 2 to 14 in
#' their own bins, ages 15 to 19 in bin `15`, ages 20 to 24 in bin `20`, and
#' ages 25 and older in bin `25`.
#'
#' Age classes must be ages of the stock (`Ages@Classes`), though they need
#' not cover every age.
#'
#' In each year, the first and last bins with observations (non-`NA`) hold
#' the tails: the classes below the first are added to it and those above
#' the last to it, so the reported range can differ by year and fleet (e.g.
#' SS3 compositions with accumulated tails). `NA` bins between them have no
#' fish. Projected compositions are generated over the bins reported in the
#' last year with observations.
#'
#' ## Attaching to a Data Object
#'
#' ```r
#' LandingsAtAge(data)  <- CompData(Value = myArray, Classes = ages)
#' DiscardsAtAge(data)  <- CompData(Value = myArray, Classes = ages)
#'
#' # Size compositions: Classes is a list, one vector per fleet, since
#' # fleets need not share a size-class grid.
#' LandingsAtSize(data) <- CompData(Value = myPaddedArray,
#'                                  Classes = list(Trawl = bins1, Longline = bins2))
#' DiscardsAtSize(data) <- CompData(Value = myPaddedArray,
#'                                  Classes = list(Trawl = bins1, Longline = bins2))
#' ```
#'
#' @return A [compdata-class] object.
#'
#' @seealso
#'
#' - [compdata-class] for the class definition.
#' - [data-class] and [Data()] for the enclosing data object.
#' - [CompObs()] for the observation error structure that generates
#'   [compdata-class] objects during simulation.
#'
#' @family data
#'
#' @examples
#' # Empty object
#' cd <- CompData()
#'
#' # With values
#' yrs    <- 2000:2020
#' ages   <- 1:10
#' fleets <- c("Trawl", "Longline")
#' val <- array(0L,
#'              dim = c(length(yrs), length(fleets), length(ages)),
#'              dimnames = list(Year = yrs, Fleet = fleets, Age = ages))
#' cd <- CompData(Name    = fleets,
#'                Value   = val,
#'                Classes = ages,
#'                Units   = "years")
#' @name CompData
#' @export
#' @seealso openMSE Technical Manual: [The Data Object](https://docs.openmse.com/mp-data-object.html)
CompData <- function(Name    = NULL,
                     Value   = NULL,
                     Classes = NULL,
                     Units   = NULL,
                     Joint   = NULL,
                     Log     = list(),
                     Misc    = list()) {
  .Object <- methods::new("compdata")
  if (!is.null(Name))    .Object@Name    <- Name
  if (!is.null(Value))   .Object@Value   <- Value
  if (!is.null(Classes)) .Object@Classes <- Classes
  if (!is.null(Units))   .Object@Units   <- Units
  if (!is.null(Joint))   .Object@Joint   <- Joint
  .Object@Log  <- Log
  .Object@Misc <- Misc
  methods::validObject(.Object)
  .Object
}

#' EffortData Constructor and Accessors
#'
#' Construct an [effortdata-class] object storing observed fishing effort and
#' uncertainty, or access and replace individual slots.
#'
#' @param Name `character` or `NULL`. Name of the dataset. Default `NULL`.
#' @param Value `array` or `NULL`. Observed effort values with dimensions
#'   `[nYear x nFleet]`. Default `NULL`.
#' @param CV `array` or `NULL`. Coefficients of variation for the effort
#'   observations, matching the dimensions of `Value`. Default `NULL`.
#' @param Units `character` or `NULL`. Units of effort measurement, one
#'   element per fleet (e.g., `"days"`, `"trips"`, `"unitless"`).
#'   Default `NULL`.
#'
#' @details
#' ## Usage
#'
#' `EffortData()` is the standard constructor. All arguments are optional;
#' an empty object is valid and slots are populated later (e.g., when
#' [Simulate()] generates historical data).
#'
#' ## Attaching to a Data Object
#'
#' ```r
#' Effort(data) <- EffortData(Value = myArray, CV = myCVArray)
#' ```
#'
#' @return
#'
#' - `EffortData()` returns an [effortdata-class] object.
#' - `Effort()` returns the `Effort` slot from a [data-class] object `x`.
#' - `Effort<-` returns `x` with the `Effort` slot replaced.
#'
#' @seealso
#'
#' - [effortdata-class] for the class definition.
#' - [data-class] and [Data()] for the enclosing data object.
#' - [EffortObs()] for the observation error structure that generates
#'   [effortdata-class] objects during simulation.
#'
#' @family data
#'
#' @examples
#' # Empty object
#' ed <- EffortData()
#'
#' # With values
#' yrs <- 2000:2020
#' nFleet <- 2
#' val <- array(runif(length(yrs) * nFleet),
#'              dim = c(length(yrs), nFleet),
#'              dimnames = list(Year = yrs, Fleet = c("Trawl", "Longline")))
#' ed <- EffortData(Value = val,
#'                  CV    = array(0.2, dim = dim(val), dimnames = dimnames(val)),
#'                  Units = c("hours", "hooks"))
#'
#' @name EffortData
#' @export
#' @seealso openMSE Technical Manual: [The Data Object](https://docs.openmse.com/mp-data-object.html)
EffortData <- function(Name  = NULL,
                       Value = NULL,
                       CV    = NULL,
                       Units = NULL) {
  .Object <- methods::new("effortdata")
  if (!is.null(Name))  .Object@Name  <- Name
  if (!is.null(Value)) .Object@Value <- Value
  if (!is.null(CV))    .Object@CV    <- CV
  if (!is.null(Units)) .Object@Units <- Units
  methods::validObject(.Object)
  .Object
}

#' IndicesData Constructor
#'
#' Construct an [indicesdata-class] object storing an abundance or biomass
#' index and associated uncertainty.
#'
#' @param Name `character` or `NULL`. Name of the index. Default `NULL`.
#' @param Value `array` or `NULL`. Observed index values with dimensions
#'   `[nYear x nIndex]`. Default `NULL`.
#' @param CV `array` or `NULL`. Coefficients of variation for the index
#'   observations, matching the dimensions of `Value`. Default `NULL`.
#' @param Units `character` or `NULL`. Units of the index: `"Biomass"`,
#'   `"Number"`, or `"Recruitment"`. Default `NULL`.
#' @param Ref `numeric` or `NULL`. Reference value for each index (e.g., a
#'   historical mean or target level), length `nIndex`. Default `NULL`.
#' @param RefCV `array` or `NULL`. Coefficients of variation for the reference
#'   values, matching the dimensions of `Ref`. Default `NULL`.
#' @param Timing `numeric`. Timing of each observation as a fraction of the
#'   time step (0-1), length `nIndex`. Simulated indices are decayed by the mortality
#'   accrued up to that point. Default `0`, the start of the time step.
#' @param Misc `list`. Named list for additional metadata. Default `list()`.
#'
#' @details
#' ## Usage
#'
#' All arguments are optional; an empty object is valid and slots are
#' populated later (e.g., when [Simulate()] generates historical data).
#'
#' ## Attaching to a Data Object
#'
#' ```r
#' CPUE(data)   <- IndicesData(Value = myArray, CV = myCVArray)
#' Survey(data) <- IndicesData(Value = myArray, CV = myCVArray)
#' ```
#'
#' The selectivity of an index is set on its observation model
#' ([IndicesObs()]). Use [AddIndex()] to add an index and its selectivity to
#' an operating model in one step.
#'
#' @return An [indicesdata-class] object.
#'
#' @seealso
#'
#' - [indicesdata-class] for the class definition.
#' - [data-class] and [Data()] for the enclosing data object.
#' - [IndicesObs()] for the observation error structure that generates
#'   [indicesdata-class] objects during simulation.
#'
#' @family data
#'
#' @examples
#' # Empty object
#' id <- IndicesData()
#'
#' # With values
#' yrs <- 2000:2020
#' val <- array(runif(length(yrs)),
#'              dim = c(length(yrs), 1),
#'              dimnames = list(Year = yrs, Index = "Survey1"))
#' id <- IndicesData(Name  = "Survey1",
#'                   Value = val,
#'                   CV    = array(0.2, dim = dim(val), dimnames = dimnames(val)),
#'                   Units = "Biomass")
#'
#' @export
#' @seealso openMSE Technical Manual: [The Data Object](https://docs.openmse.com/mp-data-object.html)
IndicesData <- function(Name        = NULL,
                        Value       = NULL,
                        CV          = NULL,
                        Units       = NULL,
                        Ref         = NULL,
                        RefCV       = NULL,
                        Timing      = 0,
                        Misc        = list()) {
  .Object <- methods::new("indicesdata")
  if (!is.null(Name))        .Object@Name        <- Name
  if (!is.null(Value))       .Object@Value       <- Value
  if (!is.null(CV))          .Object@CV          <- CV
  if (!is.null(Units))       .Object@Units       <- Units
  if (!is.null(Ref))         .Object@Ref         <- Ref
  if (!is.null(RefCV))       .Object@RefCV       <- RefCV
  if (!is.null(Timing))      .Object@Timing      <- Timing
  .Object@Misc <- Misc
  methods::validObject(.Object)
  .Object
}

#' Constructor and Accessor for `Data`
#'
#' Creates a new [data-class] object, or extracts the `Data` or `PPD` slot from
#' an existing [om-class], [hist-class], or [mse-class] class object.
#'
#' When `Name` is an [om-class] or [hist-class] object, the function returns the
#' corresponding `@@Data` slot. When `Name` is an [mse-class] object, the `@@PPD`
#' slot is returned instead. Otherwise, a new `data` object is constructed from
#' the supplied arguments.
#'
#' All slot arguments default to `NULL`, in which case an empty sub-object of
#' the appropriate class is initialised automatically:
#'
#' - `LifeHistory` → [lifehistorydata-class]
#' - `Exploitation` → [exploitationdata-class]
#' - `Reference` → [referencedata-class]
#' - `Effort` → [effortdata-class]
#' - `Landings`, `Discards` → [catchdata-class]
#' - `CPUE`, `Survey` → [indicesdata-class]
#' - `LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`,
#'   `SurveyAtAge`, `SurveyAtSize` → [compdata-class]
#' - `Advice` → [advicedata-class]
#'
#' @param Name Either a character string naming the new [data-class] object, or an
#'   existing [om-class], [hist-class], or [mse-class] object from which to extract data.
#'   Defaults to `"New Data Object"`.
#' @param CommonName Optional character string. Common name of the stock.
#' @param Species Optional character string. Scientific name of the species.
#' @param Agency Optional character string. Name of the managing agency.
#' @param Author Optional character string. Name of the data author.
#' @param Email Optional character string. Contact email for the author.
#' @param Region Optional character string. Geographic region of the stock.
#' @param Latitude Optional numeric. Latitude of the stock.
#' @param Longitude Optional numeric. Longitude of the stock.
#' @param Years Vector of calendar years covered by the data. **Required**
#'   when attached to an OM with catch, effort or composition data; every row
#'   of their `Value` must be one of these years.
#' @param YearLH The last historical calendar year; always a whole integer,
#'   even when `Seasons > 1` and `Years` holds sub-annual decimal steps.
#'   Separates the historical period from the projection period. Defaults to
#'   `floor(max(Years))`.
#' @param Seasons A positive integer giving the number of seasons per year.
#'   Defaults to `1`.
#' @param nArea A positive integer giving the number of spatial areas.
#'   Defaults to `1`.
#' @param LifeHistory Optional. An object of class [lifehistorydata-class], or a
#'   list of them named by stock. See *Life History and Exploitation* below.
#' @param Exploitation Optional. An object of class [exploitationdata-class], a
#'   list of them named by fleet, or a list named by stock of lists named by
#'   fleet. See *Life History and Exploitation* below.
#' @param Reference Optional. An object of class [referencedata-class].
#' @param Effort Optional. An object of class [effortdata-class].
#' @param Landings Optional. An object of class [catchdata-class] for landed catch.
#' @param Discards Optional. An object of class [catchdata-class] for dead
#'   discards (fish released alive are not included).
#' @param CPUE Optional. An object of class [indicesdata-class] for catch-per-unit-
#'   effort indices.
#' @param Survey Optional. An object of class [indicesdata-class] for fishery-
#'   independent survey indices.
#' @param LandingsAtAge Optional. An object of class [compdata-class] for age
#'   composition of landings.
#' @param DiscardsAtAge Optional. An object of class [compdata-class] for age
#'   composition of dead discards.
#' @param LandingsAtSize Optional. An object of class [compdata-class] for size
#'   composition of landings.
#' @param DiscardsAtSize Optional. An object of class [compdata-class] for size
#'   composition of dead discards.
#' @param SurveyAtAge Optional. An object of class [compdata-class] for age
#'   composition of survey samples, named by survey.
#' @param SurveyAtSize Optional. An object of class [compdata-class] for size
#'   composition of survey samples, named by survey.
#' @param Advice Optional. An object of class [advicedata-class] containing TAC and
#'   related advice.
#' @param Misc A named list for any additional user-defined data. Defaults to
#'   `list()`.
#' @param x An [om-class] object, for use with `Data<-`; a [data-class]
#'   object or a list of them, for `YearLH()` and `YearLH<-`.
#' @param value For `Data<-`: a [data-class] object, or a list of
#'   [data-class] objects with one per stock complex, named by complex, to
#'   assign to the `Data` slot. For `YearLH<-`: the last historical year.
#'
#' @details
#' ## Stock Complexes
#'
#' A [data-class] object holds the data of one stock complex. `OM@@Data` is a
#' list with one object per complex, named by complex (see the `Complexes`
#' argument of [OM()]); when no complexes are defined, each stock is its own
#' complex. A single object assigned to `OM@@Data` is the data of the first
#' complex. The catch, effort, index, and composition data are for all stocks
#' in the complex combined.
#'
#' ## Life History and Exploitation
#'
#' `LifeHistory` holds one [lifehistorydata-class] object per stock and
#' `Exploitation` one [exploitationdata-class] object per stock and fleet. When
#' the data are attached to an operating model, a single object is converted
#' to a list named by the stock (and, for `Exploitation`, a list of lists named
#' by stock and fleet) if the stock complex has one stock and the OM has one
#' fleet. Otherwise supply lists named by `StockNames()` and `FleetNames()`.
#'
#' Each component of the objects (e.g. `Length`, `NaturalMortality`,
#' `Selectivity`) is described by `Pars` and `Model`, or by `MeanAtAge` or
#' `MeanAtLength`. Uncertainty in a parameter is reported as a `Pars` entry
#' named `<parameter>_CV`, e.g. `Linf_CV`. A component with values in
#' `OM@@Data` is used as supplied; the observation model conditions on it
#' (see [LifeHistoryObs()] and [ExploitationObs()]).
#'
#' @return A [data-class] object, or when `Name` is an [mse-class] object, a list
#'   of [data-class] objects from the `@@PPD` slot. `Data<-` returns `x` with
#'   the `Data` slot replaced by `value`. `YearLH()` returns the last
#'   historical year of the data, and `YearLH<-` returns `x` with the
#'   `YearLH` slot replaced.
#'
#' The other slots of a [data-class] object are accessed with the
#' [Metadata], [Data-accessors], [Years], and [Dimensions] accessors, and
#' with [Landings()], [Discards()], [Effort()], and [Advice()].
#'
#' @seealso [data-class], [LastTAC()], [LastHistYearInd()], [ProjectionYear()]
#' @name Data
#' @export
#' @seealso openMSE Technical Manual: [The Data Object](https://docs.openmse.com/mp-data-object.html), [The Operating Model: Data](https://docs.openmse.com/start-objects.html#sec-primaryobjects-data)
Data <- function(Name = 'New Data Object',
                 CommonName = NULL,
                 Species = NULL,
                 Agency = NULL,
                 Author = NULL,
                 Email = NULL,
                 Region = NULL,
                 Latitude = NULL,
                 Longitude = NULL,
                 Years = NULL,
                 YearLH  = NULL,
                 Seasons = 1,
                 nArea = 1,
                 LifeHistory = NULL,
                 Exploitation = NULL,
                 Reference = NULL,
                 Effort = NULL,
                 Landings = NULL,
                 Discards = NULL,
                 CPUE = NULL,
                 Survey = NULL,
                 LandingsAtAge = NULL,
                 DiscardsAtAge = NULL,
                 LandingsAtSize = NULL,
                 DiscardsAtSize = NULL,
                 SurveyAtAge = NULL,
                 SurveyAtSize = NULL,
                 Advice = NULL,
                 Misc = list()
) {

  classes <- c('om', 'hist')

  if (inherits(Name, classes))
    return(Name@Data)

  if (inherits(Name, 'mse'))
    return(.DropPaddedPPDYears(Name@PPD))

  if (is.null(LifeHistory))
    LifeHistory <- new('lifehistorydata')

  if (is.null(Exploitation))
    Exploitation <- new('exploitationdata')

  .CheckLifeHistoryList(if (is.list(LifeHistory)) LifeHistory else NULL)
  .CheckExploitationList(if (is.list(Exploitation)) Exploitation else NULL)

  if (is.null(Reference))
    Reference <- new('referencedata')

  if (is.null(Effort))
    Effort <- new('effortdata')

  if (is.null(Landings))
    Landings <- new('catchdata')

  if (is.null(Discards))
    Discards <- new('catchdata')

  if (is.null(CPUE))
    CPUE <- new('indicesdata')

  if (is.null(Survey))
    Survey <- new('indicesdata')

  if (is.null(LandingsAtAge))
    LandingsAtAge <- new('compdata')

  if (is.null(DiscardsAtAge))
    DiscardsAtAge <- new('compdata')

  if (is.null(LandingsAtSize))
    LandingsAtSize <- new('compdata')

  if (is.null(DiscardsAtSize))
    DiscardsAtSize <- new('compdata')

  if (is.null(SurveyAtAge))
    SurveyAtAge <- new('compdata')

  if (is.null(SurveyAtSize))
    SurveyAtSize <- new('compdata')

  if (is.null(Advice))
    Advice <- new('advicedata')

  if (!is.null(Years) && is.null(YearLH))
    YearLH <- floor(max(Years))

  object <- methods::new(
    "data",
    Name = Name,
    CommonName = CommonName,
    Species = Species,
    Agency = Agency,
    Author = Author,
    Email = Email,
    Region = Region,
    Latitude = Latitude,
    Longitude = Longitude,
    Years = Years,
    YearLH  = YearLH ,
    Seasons = Seasons,
    nArea = nArea,

    LifeHistory = LifeHistory,
    Exploitation = Exploitation,
    Reference = Reference,
    Effort = Effort,

    Landings = Landings,
    Discards = Discards,

    CPUE = CPUE,
    Survey = Survey,

    LandingsAtAge = LandingsAtAge,
    DiscardsAtAge = DiscardsAtAge,

    LandingsAtSize = LandingsAtSize,
    DiscardsAtSize = DiscardsAtSize,
    SurveyAtAge = SurveyAtAge,
    SurveyAtSize = SurveyAtSize,

    Advice = Advice,

    Misc = Misc,
    Log = list()
  )

  methods::validObject(object)
  .CheckData(object)
  object
}

#' @rdname Data
#' @export
`Data<-` <- function(x, value) {
  .AssignSlotRecursive(x, value, 'Data')
}

#' @rdname Data
#' @export
YearLH <- function(x) {
  .AccessSlot(x, 'YearLH')
}

#' @rdname Data
#' @export
`YearLH<-` <- function(x, value) {
  .AssignSlot(x, value, 'YearLH')
}
