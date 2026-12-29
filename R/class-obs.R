#' The `lifehistoryobs` S4 Class
#'
#' Defines the observation error of the life history of a stock (growth,
#' weight, natural mortality, maturity, fecundity, stock-recruit relationship
#' and depletion). Used in the `LifeHistory` slot of an [obs-class] object.
#' Objects are created via [LifeHistoryObs()], which documents the
#' specification of each component.
#'
#' @slot Ages `list`. Not used.
#' @slot Length `list`. Observation error of growth: `list(Bias = , CV = )`.
#' @slot Weight `list`. Observation error of weight.
#' @slot NaturalMortality `list`. Observation error of natural mortality.
#' @slot Maturity `list`. Observation error of maturity.
#' @slot Fecundity `list`. Observation error of fecundity.
#' @slot SRR `list`. Observation error of the stock-recruit relationship.
#' @slot Spatial `list`. Not used.
#' @slot Depletion `list`. Observation error of the final depletion.
#' @slot Misc `list`. Miscellaneous additional objects.
#'
#' @details
#' A component with a specification is observed and stored in
#' `Data@LifeHistory`; a component with an empty list is not. After
#' [Simulate()] conditions on real data, the `Stock` element of a component
#' holds the `Bias` and `CV` of each stock. See [LifeHistoryObs()].
#'
#' @seealso
#' - [LifeHistoryObs()] for the constructor.
#' - [obs-class] for the enclosing object.
#' - [lifehistorydata-class] for the observed values.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name lifehistoryobs-class
setClass(
  "lifehistoryobs",
  slots = c(
    Ages             = "list",
    Length           = "list",
    Weight           = "list",
    NaturalMortality = "list",
    Maturity         = "list",
    Fecundity        = "list",
    SRR              = "list",
    Spatial          = "list",
    Depletion        = "list",
    Misc             = "list"
  )
)


#' The `exploitationobs` S4 Class
#'
#' Defines the observation error of the exploitation pattern of a fleet
#' (selectivity, retention and discard mortality). Used in the `Exploitation`
#' slot of an [obs-class] object. Objects are created via [ExploitationObs()],
#' which documents the specification of each component.
#'
#' @slot Selectivity `list`. Observation error of selectivity:
#'   `list(Bias = , CV = )`.
#' @slot Retention `list`. Observation error of retention.
#' @slot DiscardMortality `list`. Observation error of discard mortality.
#' @slot Misc `list`. Miscellaneous additional objects.
#'
#' @details
#' A component with a specification is observed and stored in
#' `Data@Exploitation`; a component with an empty list is not. After
#' [Simulate()] conditions on real data, the `Stock` element of a component
#' holds the `Bias` and `CV` of each stock. See [ExploitationObs()].
#'
#' @seealso
#'  - [ExploitationObs()] for the constructor.
#'  - [obs-class] for the enclosing object.
#'  - [exploitationdata-class] for the observed values.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name exploitationobs-class
setClass(
  "exploitationobs",
  slots = c(
    Selectivity      = "list",
    Retention        = "list",
    DiscardMortality = "list",
    Misc             = "list"
  )
)


#' The `effortobs` S4 Class
#'
#' Defines the observation error structure for fishing effort data. Used in the
#' `Effort` slot of an [obs-class] object. Objects are typically created via
#' [EffortObs()], which documents all parameters in detail.
#'
#' @slot CV `numeric` or `NULL`. Coefficient of variation of effort observation
#'   error. See [EffortObs()].
#' @slot Error `numeric` array or `NULL`. Realised lognormal observation error
#'   multipliers (`nSim x nYear`). Populated internally during simulation;
#'   see [EffortObs()].
#' @slot Bias `numeric` or `NULL`. Multiplicative observation bias. See
#'   [EffortObs()].
#' @slot Years `numeric` or `NULL`. Calendar years over which the observation
#'   error is conditioned. See [EffortObs()].
#' @slot Units `character` or `NULL`. Units of fishing effort
#'   (e.g., `"hours"`, `"trips"`). See [EffortObs()].
#' @slot Ref `numeric` array or `NULL`. Reference effort values, one per
#'   simulation. See [EffortObs()].
#' @slot DataCV `numeric` or `NULL`. Coefficient of variation reported with
#'   the generated data. See [EffortObs()].
#' @slot ByArea `logical`. `TRUE` to simulate data by area. See [EffortObs()].
#' @slot Misc `list`. Miscellaneous additional objects. `Misc$UserSupplied`
#'   names the slots set by the user.
#'
#' @seealso [EffortObs()] for the constructor and full parameter documentation.
#'   [obs-class] for the enclosing observation model object.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name effortobs-class
setClass(
  "effortobs",
  slots = c(
    CV    = "num.array.null",
    Error = "num.array.null",
    Bias  = "num.array.null",
    Years = "num.null",
    Units = "char.null",
    Ref   = "num.array.null",
    DataCV = "num.null",
    ByArea = "logical",
    Misc  = "list"
  ),
  prototype = list(ByArea = FALSE)
)

setValidity("effortobs", function(object) {
  errors <- character()

  if (!is.null(object@CV) && any(object@CV < 0, na.rm = TRUE))
    errors <- c(errors, "`CV` must be non-negative")

  if (!is.null(object@Bias) && any(object@Bias <= 0, na.rm = TRUE))
    errors <- c(errors, "`Bias` must be positive")

  if (!is.null(object@Error) && any(object@Error <= 0, na.rm = TRUE))
    errors <- c(errors, "`Error` must be positive")

  errors <- c(errors, .CheckDataCV(object@DataCV))

  if (length(errors)) errors else TRUE
})


#' The `catchobs` S4 Class
#'
#' Defines the observation error structure for landed or discarded catch data.
#' Used in the `Landings` and `Discards` slots of an [obs-class] object.
#' Objects are typically created via [CatchObs()], which documents all
#' parameters in detail.
#'
#' @slot CV `numeric` or `NULL`. Coefficient of variation of catch observation
#'   error. See [CatchObs()].
#' @slot Error `numeric` array or `NULL`. Realised lognormal observation error
#'   multipliers (`nSim x nYear`). Populated internally during conditioning or
#'   simulation; see [CatchObs()].
#' @slot Bias `numeric` or `NULL`. Multiplicative observation bias. See
#'   [CatchObs()].
#' @slot Years `numeric` or `NULL`. Calendar years over which the observation
#'   error is conditioned. See [CatchObs()].
#' @slot Units `character` or `NULL`. Units of catch: `"Biomass"`, `"Number"`,
#'   or a mass or count unit (e.g. `"t"`, `"kg"`, `"n"`). See [CatchObs()].
#' @slot Ref `numeric` array or `NULL`. Reference catch values, one per
#'   simulation. See [CatchObs()].
#' @slot DataCV `numeric` or `NULL`. Coefficient of variation reported with
#'   the generated data. See [CatchObs()].
#' @slot ByArea `logical`. `TRUE` to simulate data by area. See [CatchObs()].
#' @slot Misc `list`. Miscellaneous additional objects. `Misc$UserSupplied`
#'   names the slots set by the user.
#'
#' @seealso
#' - [CatchObs()] for the constructor and full parameter documentation.
#' - [obs-class] for the enclosing observation model object.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name catchobs-class
setClass(
  "catchobs",
  slots = c(
    CV    = "num.array.null",
    Error = "num.array.null",
    Bias  = "num.array.null",
    Years = "num.null",
    Units = "char.null",
    Ref   = "num.array.null",
    DataCV = "num.null",
    ByArea = "logical",
    Misc  = "list"
  ),
  prototype = list(ByArea = FALSE)
)

setValidity("catchobs", function(object) {
  errors <- character()

  if (!is.null(object@CV) && any(object@CV < 0, na.rm = TRUE))
    errors <- c(errors, "`CV` must be non-negative")

  if (!is.null(object@Bias) && any(object@Bias <= 0, na.rm = TRUE))
    errors <- c(errors, "`Bias` must be positive")

  if (!is.null(object@Error) && any(object@Error <= 0, na.rm = TRUE))
    errors <- c(errors, "`Error` must be positive")

  if (!is.null(object@Units) && !all(.IsCatchUnit(object@Units)))
    errors <- c(errors, "`Units` must be `\"Biomass\"`, `\"Number\"`, or a mass or count unit")

  errors <- c(errors, .CheckDataCV(object@DataCV))

  if (length(errors)) errors else TRUE
})


#' The `indicesobs` S4 Class
#'
#' Defines the observation error structure for abundance or biomass indices
#' (CPUE or survey). Used in the `CPUE` and `Survey` slots of an [obs-class]
#' object. Objects are typically created via [IndicesObs()], which documents
#' all parameters in detail.
#'
#' @slot CV `numeric` or `NULL`. Coefficient of variation of index observation
#'   error. See [IndicesObs()].
#' @slot Error `numeric` array or `NULL`. Lognormal observation error
#'   multipliers (`nSim x nYear`). May be supplied directly via [IndicesObs()],
#'   generated stochastically from `CV`, or
#'   estimated from real data during [Simulate()]. See [IndicesObs()].
#' @slot Beta `numeric` array or `NULL`. Hyperstability/hyperdepletion
#'   parameter: `Observed_t = Efficiency * NomIndex_t^Beta * Error_t`. `NULL`
#'   (default) is `Beta = 1` (proportional). Any finite value is accepted; `0`
#'   is an index unrelated to the population, and negative values an index that
#'   moves in the opposite direction. Otherwise estimated per
#'   simulation when conditioned on real data and
#'   `SimControl(EstimateBeta = TRUE)`, unless already supplied. See
#'   [IndicesObs()].
#' @slot AC `numeric` array or `NULL`. Lag-1 autocorrelation of index
#'   residuals, one value per simulation, within (-1, 1) exclusive. When
#'   supplied by the user, used for projection years in place of the value
#'   estimated during conditioning. See [IndicesObs()].
#' @slot Years `numeric` or `NULL`. Calendar years over which the observation
#'   error is conditioned. See [IndicesObs()].
#' @slot Areas `numeric` or `NULL`. Integer indices of the spatial areas
#'   contributing to this index. See [IndicesObs()].
#' @slot Units `character` or `NULL`. Units of the index (`"Biomass"`,
#'   `"Number"`, or `"Recruitment"`). See [IndicesObs()].
#' @slot Selectivity `array`, `character`, `numeric`, or `list`.
#'   Selectivity-at-age of this index. See [IndicesObs()].
#' @slot Type `character`. Index type identifier. See [IndicesObs()].
#' @slot Ref `numeric` array or `NULL`. Multiplier on the reference index
#'   value, one per simulation. See [IndicesObs()].
#' @slot DataCV `numeric` or `NULL`. Coefficient of variation reported with
#'   the generated data. See [IndicesObs()].
#' @slot Efficiency `numeric` array or `NULL`. Catchability coefficient `q`
#'   relating the nominal index to the population quantity, one per
#'   simulation. Calculated internally when generating simulated index data
#'   or conditioning on real index data (see [IndicesObs()]); not set by the user.
#' @slot qInc `numeric` array or `NULL`. Annual percentage change in index
#'   catchability during projection years, one value per simulation. See
#'   [IndicesObs()].
#' @slot TruncSD `numeric(1)` or `NULL`. Number of standard deviations at
#'   which the log-scale innovations of the generated observation errors are
#'   truncated. `NULL` is `3`; `Inf` is no truncation. See [IndicesObs()].
#' @slot MaxGap `numeric(1)` or `NULL`. Largest number of calendar years
#'   between the last historical observation and the last historical year for
#'   which the index is generated in projection years. `NULL` is `5`. See
#'   [IndicesObs()].
#' @slot Stats `data.frame` or `NULL`. Residual statistics computed during
#'   conditioning by [CalcResidualStats()]. Contains columns `Sim`, `AC`
#'   (lag-1 autocorrelation), `SD` (standard deviation), and
#'   `NA_Season` (a list-column of seasons with no observations). Populated
#'   internally; not set by the user.
#' @slot Misc `list`. Miscellaneous additional objects. When `Beta` is
#'   conditioned on real data, `Misc$BetaFit` holds the per-simulation fit
#'   diagnostics from [EstimateBeta()]: `SE_Beta`, `CI_Lower`, `CI_Upper`,
#'   `R2`, `PValue`, `nPoints`, and `Status`. See [IndexFitTable()].
#'   `Misc$UserSupplied` names the slots set by the user.
#'
#' @seealso
#'  - [IndicesObs()] for the constructor and full parameter
#'   documentation.
#'  - [obs-class] for the enclosing observation model object.
#'  - [CalcResidualStats()] for how `Stats` is computed.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name indicesobs-class
setClass(
  "indicesobs",
  slots = c(
    CV          = "num.array.null",
    Error       = "num.array.null",
    Beta        = "num.array.null",
    AC          = "num.array.null",
    Years       = "num.array.null",
    Areas       = "num.null",
    Units       = "char.null",
    Selectivity = "array.char.num.list",
    Type        = "character",
    Ref         = "num.array.null",
    DataCV      = "num.null",
    Efficiency  = "num.array.null",
    qInc        = "num.array.null",
    TruncSD     = "num.null",
    MaxGap      = "num.null",
    Stats       = "df.null",
    Misc        = "list"
  )
)

setValidity("indicesobs", function(object) {
  errors <- character()

  if (!is.null(object@CV) && any(object@CV < 0, na.rm = TRUE))
    errors <- c(errors, "`CV` must be non-negative")

  if (!is.null(object@Error) && any(object@Error <= 0, na.rm = TRUE))
    errors <- c(errors, "`Error` must be positive")

  valid_Units <- c("Biomass", "Number", "Recruitment")
  if (!is.null(object@Units) && !all(object@Units %in% valid_Units))
    errors <- c(errors,
                paste0("`Units` must be one of: ", paste(valid_Units, collapse = ", ")))

  if (!is.null(object@TruncSD) && object@TruncSD <= 0)
    errors <- c(errors, "`TruncSD` must be positive")

  if (!is.null(object@Beta) && any(is.infinite(object@Beta)))
    errors <- c(errors, "`Beta` must be finite")

  if (!is.null(object@qInc) && any(object@qInc <= -100, na.rm = TRUE))
    errors <- c(errors, "`qInc` must be greater than -100")

  errors <- c(errors, .CheckMaxGap(object@MaxGap))

  errors <- c(errors, .CheckDataCV(object@DataCV))

  if (length(errors)) errors else TRUE
})


#' The `compobs` S4 Class
#'
#' Defines the observation error structure for age or length composition data
#' (catch-at-age, catch-at-length). Used in the `LandingsAtAge`,
#' `DiscardsAtAge`, `LandingsAtSize`, and `DiscardsAtSize` slots of an
#' [obs-class] object. Objects are typically created via [CompObs()], which
#' documents all parameters and accepted input forms in detail.
#'
#' @slot SampleSize `numeric` or `NULL`. Nominal sample size (number of fish
#'   aged or measured) applied when drawing the final multinomial sample.
#'   Accepted input forms are documented in [CompObs()]. After population by
#'   [PopulateCompObs()], stored as a named `[nSim x nYear]` array. A value of
#'   0 gives no composition sample in that year. `NULL` (default) suppresses composition data generation for this data
#'   type; [EmptyObject()] returns `TRUE` when `SampleSize` is `NULL`.
#'
#' @slot ESS `numeric` or `NULL`. Effective sample size: the generated
#'   proportions have the variance of a multinomial sample of `ESS` fish.
#'   Accepted input forms are the same as for `SampleSize`; see [CompObs()].
#'   After population, stored as a named `[nSim x nYear]` array. `NULL`
#'   (default) uses `SampleSize`, giving a multinomial sample.
#'
#' @slot Theta `numeric` or `NULL`. Multiplier on `ESS`, in `(0, 1]`; the
#'   effective sample size is `Theta * ESS`. `NULL` (default) is `1`.
#'   Accepted input forms are the same as for `SampleSize`; see [CompObs()].
#'   After population, stored as a named `[nSim x nYear]` array.
#'
#' @slot Years `numeric` vector or `NULL`. Calendar years of observed
#'   composition data to be used during the conditioning step.
#'   `NULL` (default) uses all available historical years during
#'   conditioning.
#'
#' @slot Shift `numeric` or `NULL`. Systematic per-bin offset on the log
#'   scale applied to the OM-predicted proportions before drawing, capturing
#'   directional bias between observed and OM-predicted compositions. Only
#'   differences in `Shift` between bins change the expected composition. After
#'   population by [PopulateCompObs()], stored as a named
#'   `[nSim x nYear x nBin]` array. `NULL` (default) applies no shift. When
#'   conditioning on real data, `Shift` is estimated from the observed and
#'   OM-predicted compositions, and a user-supplied `Shift` replaces it in
#'   all projection years. See [CompObs()].
#'
#' @slot MaxGap `numeric(1)` or `NULL`. Largest number of calendar years
#'   between the fleet's last historical observation and the last historical
#'   year for which compositions are generated in projection years. `NULL` is
#'   `5`. See [CompObs()].
#'
#' @slot Joint `logical(1)`. `TRUE` when the compositions this object
#'   generates for one stock are drawn as one sample with those of the other
#'   stocks of the complex whose objects are also `Joint` (for example,
#'   female and male compositions sampled together). Applies when the slot of
#'   the [obs-class] object is a list named by stock. Default `FALSE`.
#' @slot ByArea `logical(1)`. `TRUE` to simulate compositions by area. See
#'   [CompObs()]. Default `FALSE`.
#'
#' @slot Misc `list`. Reserved for internal use. `Misc$UserSupplied` names
#'   the slots set by the user.
#'
#' @details
#' ## Composition generation model
#'
#' A composition of `SampleSize` fish is drawn with expected proportions
#' proportional to \eqn{q_b \exp(\mathrm{Shift}_b)}, where \eqn{\mathbf{q}}
#' is the OM-predicted composition, and with the variance of a multinomial
#' sample of `Theta * ESS` fish: a multinomial draw when `Theta * ESS` is at
#' least `SampleSize`, and a Dirichlet-multinomial draw otherwise. See the
#' Details of [CompObs()] for the full model.
#'
#' ## Note on large compositional shifts
#'
#' When observed compositions differ substantially from OM-predicted
#' compositions (e.g. a length distribution shifted far left or right, or
#' with markedly different spread), conditioning will produce large
#' values in `Shift`. These are treated as observation error rather than model
#' mis-specification — an assumption that should be evaluated carefully.
#' See the technical manual for a full discussion of this assumption and its
#' implications for simulation performance.
#'
#'
#' @seealso
#' - [CompObs()] for the constructor and full parameter documentation.
#' - [PopulateCompObs()] for the population function.
#' - [Simulate()] for conditioning the observation model on real data.
#' - [obs-class] for the enclosing observation model object.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name compobs-class
#' @aliases CompObs-class
setClass(
  "compobs",
  slots = c(
    SampleSize = "num.array.null",
    ESS        = "num.array.null",
    Theta      = "num.array.null",
    Years      = "num.null",
    Shift      = "num.array.null",
    MaxGap     = "num.null",
    Joint      = "logical",
    ByArea     = "logical",
    Misc       = "list"
  ),
  prototype = list(Joint = FALSE, ByArea = FALSE)
)

.CheckDataCV <- function(DataCV) {
  if (is.null(DataCV)) return(character())
  if (any(is.na(DataCV) | DataCV < 0) || (length(DataCV) > 1 && is.null(names(DataCV))))
    return("`DataCV` must be a non-negative scalar, or values named by year")
  character()
}

.CheckMaxGap <- function(MaxGap) {
  if (is.null(MaxGap)) return(character())
  if (length(MaxGap) != 1 || (!is.na(MaxGap) && MaxGap < 0))
    return("`MaxGap` must be a single non-negative number or `NA`")
  character()
}

setValidity("compobs", function(object) {
  errors <- c(character(), .CheckMaxGap(object@MaxGap))

  if (!is.null(object@SampleSize) && any(object@SampleSize < 0, na.rm = TRUE))
    errors <- c(errors, "`SampleSize` must be non-negative")

  if (!is.null(object@ESS) && any(object@ESS <= 0, na.rm = TRUE))
    errors <- c(errors, "`ESS` must be positive")

  if (!is.null(object@Theta) && any(object@Theta <= 0 | object@Theta > 1, na.rm = TRUE))
    errors <- c(errors, "`Theta` must be in (0, 1]")

  if (length(errors)) errors else TRUE
})

## Deprecated alias — keeps existing CompObs objects valid
#' @export
setClass("CompObs", contains = "compobs")


methods::setClassUnion(name="compobs.CompObs", members=c('compobs', 'CompObs'))
methods::setClassUnion("CatchObsList", c("catchobs", "list"))
methods::setClassUnion("IndicesObsList", c("indicesobs", "list"))
methods::setClassUnion("CompObsList", c("compobs", "list"))

#' The `obs` S4 Class
#'
#' Defines the observation error structure applied to each data type in the
#' operating model. Each slot contains a sub-object specifying bias, CV, and
#' sampling structure for one category of observed data. Objects are typically
#' created via the [Obs()] constructor, which documents all parameters in
#' detail.
#'
#' @slot Name `character` or `NULL`. Unique identifier for this observation
#'   model. See [Obs()].
#' @slot LifeHistory A [lifehistoryobs-class] object. Observation error on
#'   life-history parameters (growth, maturity, natural mortality, etc.).
#'   See [LifeHistoryObs()].
#' @slot Exploitation An [exploitationobs-class] object. Observation error on
#'   exploitation processes (selectivity, retention, discard mortality).
#'   See [ExploitationObs()].
#' @slot Effort An [effortobs-class] object. Observation error on fishing
#'   effort. See [EffortObs()].
#' @slot Landings A [catchobs-class] object. Observation error on landed
#'   catch. See [CatchObs()].
#' @slot Discards A [catchobs-class] object. Observation error on dead
#'   discards. See [CatchObs()].
#' @slot CPUE An [indicesobs-class] object. Observation error on
#'   catch-per-unit-effort indices. See [IndicesObs()].
#' @slot Survey An [indicesobs-class] object. Observation error on
#'   fishery-independent survey indices. See [IndicesObs()].
#' @slot LandingsAtAge A [compobs-class] object. Observation error on
#'   landed catch-at-age composition. See [CompObs()].
#' @slot DiscardsAtAge A [compobs-class] object. Observation error on
#'   dead discards-at-age composition. See [CompObs()].
#' @slot LandingsAtSize A [compobs-class] object. Observation error on
#'   landed catch-at-length composition. See [CompObs()].
#' @slot DiscardsAtSize A [compobs-class] object. Observation error on
#'   dead discards-at-length composition. See [CompObs()].
#' @slot SurveyAtAge A [compobs-class] object. Observation error on survey
#'   age composition. Used in the `obs` object of a survey. See [CompObs()].
#' @slot SurveyAtSize A [compobs-class] object. Observation error on survey
#'   length composition. Used in the `obs` object of a survey. See
#'   [CompObs()].
#' @slot Misc `list`. Miscellaneous additional objects.
#'
#' @details
#' An `obs` object defines how each data type is observed, i.e., the error
#' structure (CV, bias, selectivity).
#' Observed values are held in [data-class] objects stored in `OM@Data`, `Hist@Data`,
#' and `MSE@PPD`.
#'
#' `OM@Obs` is a two-level named list indexed first by stock complex, then by
#' fleet or index name:
#' ```
#' OM@Obs[[stock_complex]][[fleet_name]]  →  obs-class object
#' ```
#' Stock complexes aggregate stocks whose data are reported together (e.g.,
#' combined landings across species). This indexing mirrors `OM@Data`.
#'
#' The slots `Effort`, `Landings`, `Discards`, `CPUE`, `Survey`,
#' `LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, and `DiscardsAtSize`
#' are populated with empty sub-objects by [Obs()] when not supplied. The
#' `LifeHistory` and `Exploitation` slots generate `Data@LifeHistory` and
#' `Data@Exploitation` when they are set; see [LifeHistoryObs()] and
#' [ExploitationObs()].
#'
#' The `Landings`, `Discards`, `CPUE`, `Survey`, and composition slots also
#' accept a list of objects named by the complex name and/or stock names,
#' matching stock-specific data in `OM@Data` (see [data-class]). With real
#' data, the observation model of each element is conditioned on that
#' element. Without real data, a list named by stock generates stock-specific
#' data and a single object generates data for all stocks combined.
#'
#' Direct construction via [methods::new()] is not recommended; use [Obs()]
#' instead, which initialises all sub-objects automatically.
#'
#' @seealso
#' - [Obs()] for the constructor and accessor.
#' - [CatchObs()], [EffortObs()], [IndicesObs()], [CompObs()] for
#'   sub-object constructors.
#' - [LifeHistoryObs()], [ExploitationObs()] for the life history and exploitation sub-objects.
#' - [data-class] and [Data()] for the complementary observed-values object.
#' - [OM()] for the operating model constructor.
#' - [ConvertObs()] for converting legacy [Obs-legacy-class] objects.
#'
#' @family obs
#'
#' @include class-unions.R
#' @name obs-class
#' @rdname obs-class
#' @seealso openMSE Technical Manual: [The Operating Model: Classes and Components](https://docs.openmse.com/start-objects.html), [Fishery Data and Observations](https://docs.openmse.com/tech-observations.html)
setClass(
  "obs",
  slots = c(
    Name           = "char.null",
    LifeHistory    = "lifehistoryobs",
    Exploitation   = "exploitationobs",
    Effort         = "effortobs",
    Landings       = "CatchObsList",
    Discards       = "CatchObsList",
    CPUE           = "IndicesObsList",
    Survey         = "IndicesObsList",
    LandingsAtAge  = "CompObsList",
    DiscardsAtAge  = "CompObsList",
    LandingsAtSize = "CompObsList",
    DiscardsAtSize = "CompObsList",
    SurveyAtAge    = "CompObsList",
    SurveyAtSize   = "CompObsList",
    Misc           = "list"
  ),
  prototype = list(
    Landings       = new("catchobs"),
    Discards       = new("catchobs"),
    CPUE           = new("indicesobs"),
    Survey         = new("indicesobs"),
    LandingsAtAge  = new("compobs"),
    DiscardsAtAge  = new("compobs"),
    LandingsAtSize = new("compobs"),
    DiscardsAtSize = new("compobs"),
    SurveyAtAge    = new("compobs"),
    SurveyAtSize   = new("compobs")
  )
)

setValidity("obs", function(object) {
  # Content validation lives on each sub-object's own class (catchobs,
  # effortobs, indicesobs, compobs); nothing further to check here.
  TRUE
})
