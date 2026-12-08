# Package index

## Build an Operating Model

Constructors, classes, and accessors for the components of an operating
model. Each constructor also acts as an accessor when called with an
object that contains the component, and its replacement function
(e.g. `Ages<-`) is documented on the same page.

### Operating Model

- [`OM()`](https://msetool.openmse.com/reference/OM.md)
  [`` `OM<-`() ``](https://msetool.openmse.com/reference/OM.md) : OM
  Constructor and Accessor

- [`om-class`](https://msetool.openmse.com/reference/om-class.md) :

  The `om` S4 Class

- [`pStar()`](https://msetool.openmse.com/reference/OMControl.md)
  [`` `pStar<-`() ``](https://msetool.openmse.com/reference/OMControl.md)
  [`maxF()`](https://msetool.openmse.com/reference/OMControl.md)
  [`` `maxF<-`() ``](https://msetool.openmse.com/reference/OMControl.md)
  [`Seed()`](https://msetool.openmse.com/reference/OMControl.md)
  [`` `Seed<-`() ``](https://msetool.openmse.com/reference/OMControl.md)
  [`Control()`](https://msetool.openmse.com/reference/OMControl.md)
  [`` `Control<-`() ``](https://msetool.openmse.com/reference/OMControl.md)
  : Operating Model Control Settings

- [`Name()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Name<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`CommonName()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `CommonName<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Species()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Species<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Agency()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Agency<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Author()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Author<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Email()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Email<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Region()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Region<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Latitude()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Latitude<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Longitude()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Longitude<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Sponsor()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Sponsor<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Source()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Source<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  [`Misc()`](https://msetool.openmse.com/reference/Metadata.md)
  [`` `Misc<-`() ``](https://msetool.openmse.com/reference/Metadata.md)
  : Object Metadata

- [`nSim()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`` `nSim<-`() ``](https://msetool.openmse.com/reference/Dimensions.md)
  [`nArea()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`` `nArea<-`() ``](https://msetool.openmse.com/reference/Dimensions.md)
  [`nAge()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`nLength()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`AgeClasses()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`LengthClasses()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`nComplex()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`nMP()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`nStock()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`nFleet()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`nReps()`](https://msetool.openmse.com/reference/Dimensions.md)
  [`` `nReps<-`() ``](https://msetool.openmse.com/reference/Dimensions.md)
  : Object Dimensions

- [`StockNames()`](https://msetool.openmse.com/reference/Names.md)
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md)
  [`IndexNames()`](https://msetool.openmse.com/reference/Names.md)
  [`ComplexNames()`](https://msetool.openmse.com/reference/Names.md)
  [`MPNames()`](https://msetool.openmse.com/reference/Names.md) : Stock,
  Fleet, Index, Complex, and MP Names

- [`CalcYears()`](https://msetool.openmse.com/reference/Years.md)
  [`Years()`](https://msetool.openmse.com/reference/Years.md)
  [`` `Years<-`() ``](https://msetool.openmse.com/reference/Years.md)
  [`nYear()`](https://msetool.openmse.com/reference/Years.md)
  [`` `nYear<-`() ``](https://msetool.openmse.com/reference/Years.md)
  [`pYear()`](https://msetool.openmse.com/reference/Years.md)
  [`` `pYear<-`() ``](https://msetool.openmse.com/reference/Years.md)
  [`CurrentYear()`](https://msetool.openmse.com/reference/Years.md)
  [`` `CurrentYear<-`() ``](https://msetool.openmse.com/reference/Years.md)
  [`Seasons()`](https://msetool.openmse.com/reference/Years.md)
  [`` `Seasons<-`() ``](https://msetool.openmse.com/reference/Years.md)
  : Time Steps of an Operating Model

- [`CalcTSUnits()`](https://msetool.openmse.com/reference/CalcTSUnits.md)
  [`CalcSeasons()`](https://msetool.openmse.com/reference/CalcTSUnits.md)
  : Convert Between Season Count and Time Unit Labels

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  : Return Valid Units

- [`DefaultAges()`](https://msetool.openmse.com/reference/DefaultAges.md)
  [`DefaultYears()`](https://msetool.openmse.com/reference/DefaultAges.md)
  : Default Ages and Years

- [`CheckOM()`](https://msetool.openmse.com/reference/CheckOM.md) :
  Check OM object is complete

### Stock

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md)
  [`` `Stock<-`() ``](https://msetool.openmse.com/reference/Stock.md) :
  Stock Constructor and Accessors

- [`stock-class`](https://msetool.openmse.com/reference/stock-class.md)
  :

  The `stock` S4 Class

- [`Ages()`](https://msetool.openmse.com/reference/Ages.md)
  [`` `Ages<-`() ``](https://msetool.openmse.com/reference/Ages.md)
  [`MaxAge()`](https://msetool.openmse.com/reference/Ages.md)
  [`` `MaxAge<-`() ``](https://msetool.openmse.com/reference/Ages.md)
  [`MinAge()`](https://msetool.openmse.com/reference/Ages.md)
  [`` `MinAge<-`() ``](https://msetool.openmse.com/reference/Ages.md)
  [`PlusGroup()`](https://msetool.openmse.com/reference/Ages.md)
  [`` `PlusGroup<-`() ``](https://msetool.openmse.com/reference/Ages.md)
  : Ages Constructor and Accessors

- [`ages-class`](https://msetool.openmse.com/reference/ages-class.md) :

  The `ages` S4 Class

- [`Length()`](https://msetool.openmse.com/reference/Length.md)
  [`` `Length<-`() ``](https://msetool.openmse.com/reference/Length.md)
  [`ALK()`](https://msetool.openmse.com/reference/Length.md)
  [`` `ALK<-`() ``](https://msetool.openmse.com/reference/Length.md) :
  Length Constructor and Accessors

- [`length-class`](https://msetool.openmse.com/reference/length-class.md)
  :

  The `length` S4 Class

- [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  [`` `Weight<-`() ``](https://msetool.openmse.com/reference/Weight.md)
  [`AWK()`](https://msetool.openmse.com/reference/Weight.md)
  [`` `AWK<-`() ``](https://msetool.openmse.com/reference/Weight.md) :
  Weight Constructor and Accessors

- [`weight-class`](https://msetool.openmse.com/reference/weight-class.md)
  :

  The `weight` S4 Class

- [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  [`` `NaturalMortality<-`() ``](https://msetool.openmse.com/reference/NaturalMortality.md)
  : NaturalMortality Constructor and Accessors

- [`naturalmortality-class`](https://msetool.openmse.com/reference/naturalmortality-class.md)
  :

  The `naturalmortality` S4 Class

- [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  [`Semelparous()`](https://msetool.openmse.com/reference/Maturity.md)
  [`` `Semelparous<-`() ``](https://msetool.openmse.com/reference/Maturity.md)
  [`` `Maturity<-`() ``](https://msetool.openmse.com/reference/Maturity.md)
  : Maturity Constructor and Accessors

- [`maturity-class`](https://msetool.openmse.com/reference/maturity-class.md)
  :

  The `maturity` S4 Class

- [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  [`` `Fecundity<-`() ``](https://msetool.openmse.com/reference/Fecundity.md)
  : Fecundity Constructor and Accessors

- [`fecundity-class`](https://msetool.openmse.com/reference/fecundity-class.md)
  :

  The `fecundity` S4 Class

- [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
  [`R0()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `R0<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`SPFrom()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `SPFrom<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`ShareSPFrom()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `ShareSPFrom<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`RecDevInit()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `RecDevInit<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`RecDevHist()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `RecDevHist<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`RecDevProj()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `RecDevProj<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`SpawnTimeFrac()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `SpawnTimeFrac<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`SpawnLag()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `SpawnLag<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`RelRecFun()`](https://msetool.openmse.com/reference/SRR.md)
  [`` `RelRecFun<-`() ``](https://msetool.openmse.com/reference/SRR.md)
  [`` `SRR<-`() ``](https://msetool.openmse.com/reference/SRR.md) : SRR
  Constructor and Accessors

- [`srr-class`](https://msetool.openmse.com/reference/srr-class.md) :

  The `srr` S4 Class

- [`GenRecDevs()`](https://msetool.openmse.com/reference/GenRecDevs.md)
  : Generate Stock-Recruitment Deviations

- [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)
  [`UnfishedDist()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `UnfishedDist<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`ProbStaying()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `ProbStaying<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`RelativeSize()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `RelativeSize<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`Movement()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `Movement<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`FracOther()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `FracOther<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`Arrangement()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `Arrangement<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`CVDist()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `CVDist<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`CVStay()`](https://msetool.openmse.com/reference/Spatial.md)
  [`` `CVStay<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  [`` `Spatial<-`() ``](https://msetool.openmse.com/reference/Spatial.md)
  : Spatial Constructor and Accessors

- [`spatial-class`](https://msetool.openmse.com/reference/spatial-class.md)
  :

  The `spatial` S4 Class

- [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  [`Initial()`](https://msetool.openmse.com/reference/Depletion.md)
  [`` `Initial<-`() ``](https://msetool.openmse.com/reference/Depletion.md)
  [`Final()`](https://msetool.openmse.com/reference/Depletion.md)
  [`` `Final<-`() ``](https://msetool.openmse.com/reference/Depletion.md)
  [`` `Depletion<-`() ``](https://msetool.openmse.com/reference/Depletion.md)
  : Depletion Constructor and Accessors

- [`depletion-class`](https://msetool.openmse.com/reference/depletion-class.md)
  :

  The `depletion` S4 Class

- [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  [`` `ProcessError<-`() ``](https://msetool.openmse.com/reference/ProcessError.md)
  [`NDevHist()`](https://msetool.openmse.com/reference/ProcessError.md)
  [`` `NDevHist<-`() ``](https://msetool.openmse.com/reference/ProcessError.md)
  [`NDevProj()`](https://msetool.openmse.com/reference/ProcessError.md)
  [`` `NDevProj<-`() ``](https://msetool.openmse.com/reference/ProcessError.md)
  : Process Error Constructor and Accessors

- [`processerror-class`](https://msetool.openmse.com/reference/processerror-class.md)
  :

  The `processerror` S4 Class

### Fleet

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)
  [`Closure()`](https://msetool.openmse.com/reference/Fleet.md)
  [`` `Closure<-`() ``](https://msetool.openmse.com/reference/Fleet.md)
  [`WeightFleetRetained()`](https://msetool.openmse.com/reference/Fleet.md)
  [`` `WeightFleetRetained<-`() ``](https://msetool.openmse.com/reference/Fleet.md)
  [`WeightFleetSelected()`](https://msetool.openmse.com/reference/Fleet.md)
  [`` `WeightFleetSelected<-`() ``](https://msetool.openmse.com/reference/Fleet.md)
  [`` `Fleet<-`() ``](https://msetool.openmse.com/reference/Fleet.md) :
  Fleet

- [`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md)
  :

  The `fleet` S4 Class

- [`Effort()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `Effort<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`Distribution()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `Distribution<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`Targeting()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `Targeting<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`ReleaseValue()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `ReleaseValue<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`Maximum()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `Maximum<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`Mode()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `Mode<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`TripsScalar()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `TripsScalar<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`AnglerPerTrip()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `AnglerPerTrip<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`Theta()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `Theta<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  [`StockTargetingLambda()`](https://msetool.openmse.com/reference/Effort.md)
  [`` `StockTargetingLambda<-`() ``](https://msetool.openmse.com/reference/Effort.md)
  : Effort Constructor and Accessors

- [`effort-class`](https://msetool.openmse.com/reference/effort-class.md)
  :

  The `effort` S4 Class

- [`GenHistEffort()`](https://msetool.openmse.com/reference/GenHistEffort.md)
  : Generate Stochastic Historical Effort Time Series

- [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  [`` `Catchability<-`() ``](https://msetool.openmse.com/reference/Catchability.md)
  [`Efficiency()`](https://msetool.openmse.com/reference/Catchability.md)
  [`` `Efficiency<-`() ``](https://msetool.openmse.com/reference/Catchability.md)
  [`qCV()`](https://msetool.openmse.com/reference/Catchability.md)
  [`` `qCV<-`() ``](https://msetool.openmse.com/reference/Catchability.md)
  [`qInc()`](https://msetool.openmse.com/reference/Catchability.md)
  [`` `qInc<-`() ``](https://msetool.openmse.com/reference/Catchability.md)
  : Catchability Constructor and Accessors

- [`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md)
  :

  The `catchability` S4 Class

- [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  [`isRel()`](https://msetool.openmse.com/reference/Selectivity.md)
  [`` `isRel<-`() ``](https://msetool.openmse.com/reference/Selectivity.md)
  [`` `Selectivity<-`() ``](https://msetool.openmse.com/reference/Selectivity.md)
  [`isAtLength()`](https://msetool.openmse.com/reference/Selectivity.md)
  [`` `isAtLength<-`() ``](https://msetool.openmse.com/reference/Selectivity.md)
  : Selectivity

- [`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
  :

  The `selectivity` S4 Class

- [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  [`` `Retention<-`() ``](https://msetool.openmse.com/reference/Retention.md)
  : Retention

- [`retention-class`](https://msetool.openmse.com/reference/retention-class.md)
  :

  The `retention` S4 Class

- [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  [`` `DiscardMortality<-`() ``](https://msetool.openmse.com/reference/DiscardMortality.md)
  : Discard Mortality

- [`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md)
  :

  The `discardmortality` S4 Class

- [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Bioeconomic<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`Revenue()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Revenue<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`Cost()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Cost<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`Investment()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Investment<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`Disinvestment()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Disinvestment<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`Depreciation()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Depreciation<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`Discount()`](https://msetool.openmse.com/reference/Bioeconomic.md)
  [`` `Discount<-`() ``](https://msetool.openmse.com/reference/Bioeconomic.md)
  : Bioeconomic

- [`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md)
  :

  The `bioeconomic` S4 Class

### Model Component Accessors

Accessors for the slots shared by the stock and fleet components.

- [`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Classes<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`CVatAge()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `CVatAge<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`Dist()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Dist<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`MeanAtAge()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `MeanAtAge<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`MeanAtLength()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `MeanAtLength<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`MeanAtWeight()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `MeanAtWeight<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`Model()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Model<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`Pars()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Pars<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`Random()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`SD()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `SD<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`Timing()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`TruncSD()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `TruncSD<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`Units()`](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Units<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Random<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  [`` `Timing<-`() ``](https://msetool.openmse.com/reference/Model-accessors.md)
  : Stock and Fleet Model Component Accessors

### Observation

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md)
  [`` `Obs<-`() ``](https://msetool.openmse.com/reference/Obs.md) : Obs
  Constructor and Accessor

- [`obs-class`](https://msetool.openmse.com/reference/obs-class.md) :

  The `obs` S4 Class

- [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) :
  CatchObs Constructor and Accessors

- [`catchobs-class`](https://msetool.openmse.com/reference/catchobs-class.md)
  :

  The `catchobs` S4 Class

- [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md) :
  EffortObs Constructor and Accessors

- [`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md)
  :

  The `effortobs` S4 Class

- [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
  [`Areas()`](https://msetool.openmse.com/reference/IndicesObs.md)
  [`` `Areas<-`() ``](https://msetool.openmse.com/reference/IndicesObs.md)
  [`Beta()`](https://msetool.openmse.com/reference/IndicesObs.md)
  [`` `Beta<-`() ``](https://msetool.openmse.com/reference/IndicesObs.md)
  [`Stats()`](https://msetool.openmse.com/reference/IndicesObs.md)
  [`` `Stats<-`() ``](https://msetool.openmse.com/reference/IndicesObs.md)
  [`Type()`](https://msetool.openmse.com/reference/IndicesObs.md)
  [`` `Type<-`() ``](https://msetool.openmse.com/reference/IndicesObs.md)
  : IndicesObs Constructor and Accessors

- [`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md)
  :

  The `indicesobs` S4 Class

- [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)
  [`ESS()`](https://msetool.openmse.com/reference/CompObs.md)
  [`` `ESS<-`() ``](https://msetool.openmse.com/reference/CompObs.md)
  [`SampleSize()`](https://msetool.openmse.com/reference/CompObs.md)
  [`` `SampleSize<-`() ``](https://msetool.openmse.com/reference/CompObs.md)
  [`Shift()`](https://msetool.openmse.com/reference/CompObs.md)
  [`` `Shift<-`() ``](https://msetool.openmse.com/reference/CompObs.md)
  : CompObs Constructor and Accessors

- [`compobs-class`](https://msetool.openmse.com/reference/compobs-class.md)
  [`CompObs-class`](https://msetool.openmse.com/reference/compobs-class.md)
  :

  The `compobs` S4 Class

- [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md)
  : LifeHistoryObs Constructor

- [`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  :

  The `lifehistoryobs` S4 Class

- [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md)
  : ExploitationObs Constructor

- [`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md)
  :

  The `exploitationobs` S4 Class

- [`AC()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`` `AC<-`() ``](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`Bias()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`` `Bias<-`() ``](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`CV()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`` `CV<-`() ``](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`DataCV()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`` `DataCV<-`() ``](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`Error()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`` `Error<-`() ``](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`MaxGap()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  [`` `MaxGap<-`() ``](https://msetool.openmse.com/reference/Obs-accessors.md)
  : Observation Error Accessors

### Observation Model Presets

- [`AgeStructuredObs`](https://msetool.openmse.com/reference/AgeStructuredObs.md)
  : Age-Structured Observation Model
- [`CatchAndSurveyObs`](https://msetool.openmse.com/reference/CatchAndSurveyObs.md)
  : Catch-and-Survey Observation Model
- [`CommercialFleetObs`](https://msetool.openmse.com/reference/CommercialFleetObs.md)
  : Commercial-Fleet Observation Model
- [`DataRichObs`](https://msetool.openmse.com/reference/DataRichObs.md)
  : Data-Rich Observation Model
- [`LengthStructuredObs`](https://msetool.openmse.com/reference/LengthStructuredObs.md)
  : Length-Structured Observation Model

### Abundance Indices

- [`AddIndex()`](https://msetool.openmse.com/reference/AddIndex.md)
  [`AddAgeIndices()`](https://msetool.openmse.com/reference/AddIndex.md)
  : Add an Abundance Index to an Operating Model
- [`IndexSelectivity()`](https://msetool.openmse.com/reference/IndexSelectivity.md)
  [`` `IndexSelectivity<-`() ``](https://msetool.openmse.com/reference/IndexSelectivity.md)
  : Get or Set the Selectivity of an Index
- [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md)
  : Estimate (or Fix) the Hyperstability Parameter Beta
- [`CalcIndexResiduals()`](https://msetool.openmse.com/reference/CalcIndexResiduals.md)
  : Calculate log residuals for standardized index, fitting
  hyperstability (beta)
- [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)
  : Calculate residual statistics for log-space index residuals
- [`IndexFitTable()`](https://msetool.openmse.com/reference/IndexFitTable.md)
  : Summarize Fitted/Estimated Index Observation Error Parameters
- [`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md)
  : Generate log-normally distributed multiplicative residuals with
  optional AR(1)-autocorrelation

### Conditioning Diagnostics

Summarize the observation error conditioned on real data and compare the
data generated in projections with the historical data.

- [`ConditioningTable()`](https://msetool.openmse.com/reference/ConditioningTable.md)
  : Summarize Observation Error Conditioned on Real Data
- [`PlotConditioning()`](https://msetool.openmse.com/reference/PlotConditioning.md)
  : Plot How Observation Error Was Conditioned on Real Data
- [`ConditioningReport()`](https://msetool.openmse.com/reference/ConditioningReport.md)
  : Report of the Observation Error Conditioned on Real Data

### Implementation

- [`Imp()`](https://msetool.openmse.com/reference/Imp.md)
  [`` `Imp<-`() ``](https://msetool.openmse.com/reference/Imp.md)
  [`TACImp()`](https://msetool.openmse.com/reference/Imp.md)
  [`` `TACImp<-`() ``](https://msetool.openmse.com/reference/Imp.md)
  [`Size()`](https://msetool.openmse.com/reference/Imp.md)
  [`` `Size<-`() ``](https://msetool.openmse.com/reference/Imp.md) : Imp
  Constructor and Accessor
- [`imp-class`](https://msetool.openmse.com/reference/imp-class.md) :
  Implementation Error
- [`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md)
  [`Compliance()`](https://msetool.openmse.com/reference/ImpSlot.md)
  [`` `Compliance<-`() ``](https://msetool.openmse.com/reference/ImpSlot.md)
  : ImpSlot Constructor and Accessors

### Management Schedule

When MPs are applied, and how their advice is allocated among fleets and
seasons.

- [`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md)
  [`` `MPStartYear<-`() ``](https://msetool.openmse.com/reference/MPStartYear.md)
  : MP Start Year for OM Objects
- [`Interval()`](https://msetool.openmse.com/reference/Interval.md)
  [`` `Interval<-`() ``](https://msetool.openmse.com/reference/Interval.md)
  : Management Interval for OM Objects
- [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md)
  [`` `DataLag<-`() ``](https://msetool.openmse.com/reference/DataLag.md)
  : Data Lag for OM Objects
- [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
  [`` `InterimAdvice<-`() ``](https://msetool.openmse.com/reference/InterimAdvice.md)
  : Interim Advice for OM Objects
- [`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
  : Build a markdown table of the TAC calculation/implementation
  schedule
- [`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md)
  [`` `CatchFrac<-`() ``](https://msetool.openmse.com/reference/FleetAllocation.md)
  [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md)
  [`` `FleetAllocation<-`() ``](https://msetool.openmse.com/reference/FleetAllocation.md)
  : Fleet Allocation of TAC for OM Objects
- [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md)
  [`` `EffortAllocation<-`() ``](https://msetool.openmse.com/reference/EffortAllocation.md)
  : Fleet Allocation of Absolute Effort for OM Objects
- [`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md)
  [`` `HistoricalWeight<-`() ``](https://msetool.openmse.com/reference/SeasonalAllocation.md)
  [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md)
  [`` `SeasonalAllocation<-`() ``](https://msetool.openmse.com/reference/SeasonalAllocation.md)
  : Seasonal Allocation of TAC/Effort for OM Objects
- [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md)
  [`` `RefSeason<-`() ``](https://msetool.openmse.com/reference/RefSeason.md)
  [`RefEffortYears()`](https://msetool.openmse.com/reference/RefSeason.md)
  [`` `RefEffortYears<-`() ``](https://msetool.openmse.com/reference/RefSeason.md)
  : Reference Point Season Handling for OM Objects

### Multiple Stocks

- [`Complexes()`](https://msetool.openmse.com/reference/Complexes.md)
  [`` `Complexes<-`() ``](https://msetool.openmse.com/reference/Complexes.md)
  [`Relations()`](https://msetool.openmse.com/reference/Complexes.md)
  [`` `Relations<-`() ``](https://msetool.openmse.com/reference/Complexes.md)
  : Stock Complexes and Relations

- [`Herm()`](https://msetool.openmse.com/reference/Herm.md)
  [`` `Herm<-`() ``](https://msetool.openmse.com/reference/Herm.md) :
  Stock Transition Constructor

- [`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)
  :

  The `stocktransition` S4 Class

- [`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md)
  [`` `StockTargeting<-`() ``](https://msetool.openmse.com/reference/StockTargeting.md)
  [`Covariance()`](https://msetool.openmse.com/reference/StockTargeting.md)
  [`` `Covariance<-`() ``](https://msetool.openmse.com/reference/StockTargeting.md)
  : Stock Targeting Constructor and Accessors

- [`stocktargeting-class`](https://msetool.openmse.com/reference/stocktargeting-class.md)
  :

  The `stocktargeting` S4 Class

- [`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md)
  : Generate Stochastic Stock Targeting Trajectories

- [`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)
  : Fit statistical properties of historical stock targeting

- [`GenMultiStockRecDevs()`](https://msetool.openmse.com/reference/GenMultiStockRecDevs.md)
  : Generate Multi-Stock Recruitment Deviations

- [`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md)
  : Standardize fishing effort across stocks for each fleet

### Combine and Subset

- [`AddFleet()`](https://msetool.openmse.com/reference/AddFleet.md) :
  Add a Fleet to an Operating Model
- [`CombineFleets()`](https://msetool.openmse.com/reference/CombineFleets.md)
  : Combine Multiple Fleets into a Single Fleet
- [`CombineOMs()`](https://msetool.openmse.com/reference/CombineOMs.md)
  : Combine Multiple Operating Models into One
- [`CollapseSeasons()`](https://msetool.openmse.com/reference/CollapseSeasons.md)
  **\[experimental\]** : Collapse a Seasonal Operating Model to an
  Annual Operating Model
- [`Subset()`](https://msetool.openmse.com/reference/Subset.md) : Subset
  an object by simulation, year, age, MP, and/or fleet
- [`ReduceNSim()`](https://msetool.openmse.com/reference/ReduceNSim.md)
  : Reduce the number of simulations

## Import Operating Models

Import operating model parameters from stock assessment software.

### General

- [`Import()`](https://msetool.openmse.com/reference/Import.md) : Import
  a Stock Assessment into an Operating Model
- [`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)
  : Compare an Imported Operating Model with the Assessment
- [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md)
  : Import Age-Structured Assessment Output into an Operating Model

### Beaufort Assessment Model (BAM)

- [`GetBAMFleetNames()`](https://msetool.openmse.com/reference/BAMFleetNames.md)
  [`FixFleetNames()`](https://msetool.openmse.com/reference/BAMFleetNames.md)
  : Get and Fix BAM Fleet Names
- [`CompareBAM()`](https://msetool.openmse.com/reference/CompareBAM.md)
  : Compare BAM and OM Output
- [`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md)
  [`GetBAMOutput()`](https://msetool.openmse.com/reference/ImportBAM.md)
  [`ListBAMStocks()`](https://msetool.openmse.com/reference/ImportBAM.md)
  : Import BAM Output into an Operating Model
- [`ImportBAMData()`](https://msetool.openmse.com/reference/ImportBAMData.md)
  : Import BAM Assessment Data into an Operating Model

### Stock Synthesis 3 (SS3)

- [`CompareSS()`](https://msetool.openmse.com/reference/CompareSS.md)
  [`CompareSS_Number()`](https://msetool.openmse.com/reference/CompareSS.md)
  [`CompareSS_Biomass()`](https://msetool.openmse.com/reference/CompareSS.md)
  [`CompareSS_Landings()`](https://msetool.openmse.com/reference/CompareSS.md)
  [`CompareSS_Discards()`](https://msetool.openmse.com/reference/CompareSS.md)
  : Compare SS3 and OM fishery dynamics
- [`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md) :
  Import a Stock Synthesis Model into an Operating Model
- [`ImportSSData()`](https://msetool.openmse.com/reference/ImportSSData.md)
  : Import SS3 data into a Data object
- [`ImportSSReport()`](https://msetool.openmse.com/reference/ImportSSReport.md)
  : Import SS3 Report directories with optional parallel processing
- [`GetSSRefPoints()`](https://msetool.openmse.com/reference/GetSSRefPoints.md)
  : Get Reference Points from Stock Synthesis Output

### iSCAM

- [`CompareiSCAM()`](https://msetool.openmse.com/reference/CompareiSCAM.md)
  : Compare iSCAM and OM Output
- [`ImportiSCAM()`](https://msetool.openmse.com/reference/ImportiSCAM.md)
  : Import an iSCAM Model into an Operating Model
- [`ImportiSCAMData()`](https://msetool.openmse.com/reference/ImportiSCAMData.md)
  : Import iSCAM Data into a Data Object

### WHAM

- [`ImportWHAM()`](https://msetool.openmse.com/reference/ImportWHAM.md)
  : Import a WHAM Assessment into an Operating Model

### frasam

- [`ImportFRASAM()`](https://msetool.openmse.com/reference/ImportFRASAM.md)
  : Import a frasam Assessment into an Operating Model

### JJM

- [`ImportJJM()`](https://msetool.openmse.com/reference/ImportJJM.md)
  [`ReadJJM()`](https://msetool.openmse.com/reference/ImportJJM.md) :
  Import a JJM Assessment into an Operating Model

## Data

Construct, read, and access fishery data for conditioning operating
models and for MPs.

- [`Data()`](https://msetool.openmse.com/reference/Data.md)
  [`` `Data<-`() ``](https://msetool.openmse.com/reference/Data.md)
  [`YearLH()`](https://msetool.openmse.com/reference/Data.md)
  [`` `YearLH<-`() ``](https://msetool.openmse.com/reference/Data.md) :

  Constructor and Accessor for `Data`

- [`data-class`](https://msetool.openmse.com/reference/data-class.md) :

  The `data` S4 Class

- [`CPUE()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `CPUE<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`Survey()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `Survey<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`LifeHistory()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `LifeHistory<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`Exploitation()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `Exploitation<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`LandingsAtAge()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `LandingsAtAge<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`LandingsAtSize()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `LandingsAtSize<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`DiscardsAtAge()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `DiscardsAtAge<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`DiscardsAtSize()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `DiscardsAtSize<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`SurveyAtAge()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `SurveyAtAge<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`SurveyAtSize()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `SurveyAtSize<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`Value()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `Value<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`Ref()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `Ref<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`RefCV()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `RefCV<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  [`Reference()`](https://msetool.openmse.com/reference/Data-accessors.md)
  [`` `Reference<-`() ``](https://msetool.openmse.com/reference/Data-accessors.md)
  : Data Slot Accessors

- [`ReadDataCSV()`](https://msetool.openmse.com/reference/ReadDataCSV.md)
  [`WriteDataCSV()`](https://msetool.openmse.com/reference/ReadDataCSV.md)
  :

  Read and Write a `data` Object as a CSV File

- [`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md)
  [`LastHistYearInd()`](https://msetool.openmse.com/reference/DataHelpers.md)
  [`ProjectionYear()`](https://msetool.openmse.com/reference/DataHelpers.md)
  [`SeasonOfYear()`](https://msetool.openmse.com/reference/DataHelpers.md)
  : Data Helper Functions

- [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)
  : Aggregate Seasonal Data to Annual Time Steps

- [`DataTrim()`](https://msetool.openmse.com/reference/DataTrim.md) :
  Trim Data Object by Final Year

- [`CatchData()`](https://msetool.openmse.com/reference/CatchData.md) :
  CatchData Constructor

- [`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md)
  :

  The `catchdata` S4 Class

- [`EffortData()`](https://msetool.openmse.com/reference/EffortData.md)
  : EffortData Constructor and Accessors

- [`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md)
  :

  The `effortdata` S4 Class

- [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md)
  : IndicesData Constructor

- [`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)
  :

  The `indicesdata` S4 Class

- [`CompData()`](https://msetool.openmse.com/reference/CompData.md) :
  CompData Constructor

- [`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md)
  :

  The `compdata` S4 Class

- [`LifeHistoryData()`](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  :

  `lifehistorydata` Class

- [`ExploitationData()`](https://msetool.openmse.com/reference/exploitationdata-class.md)
  :

  `exploitationdata` Class

- [`ReferenceData()`](https://msetool.openmse.com/reference/referencedata-class.md)
  :

  `referencedata` Class

- [`AdviceData()`](https://msetool.openmse.com/reference/advicedata-class.md)
  :

  The `advicedata` S4 Class

## Simulate and Project

Run the operating model over the historical and projection periods.

- [`runMSE()`](https://msetool.openmse.com/reference/runMSE.md) : Run a
  Management Strategy Evaluation

- [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) :
  Simulate Operating Model Dynamics

- [`Hist()`](https://msetool.openmse.com/reference/Hist.md) :

  `hist` Class and Accessor

- [`hist-class`](https://msetool.openmse.com/reference/hist-class.md) :

  `hist` Class

- [`Project()`](https://msetool.openmse.com/reference/Project.md) :
  Project an Operating Model Over the Projection Period

- [`Backtest()`](https://msetool.openmse.com/reference/Backtest.md)
  [`RealisedMP()`](https://msetool.openmse.com/reference/Backtest.md) :
  Backtest Management Procedures over the Historical Period

- [`mse-class`](https://msetool.openmse.com/reference/mse-class.md) :

  `mse` Class

- [`SimControl()`](https://msetool.openmse.com/reference/SimControl.md)
  : Simulation Control Options

- [`CombineMSE()`](https://msetool.openmse.com/reference/CombineMSE.md)
  [`CombineMP()`](https://msetool.openmse.com/reference/CombineMSE.md) :

  Combine Multiple `mse` Objects Across Simulations or MPs

- [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
  [`DisableParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
  [`CheckParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
  : Set Up Parallel Processing for openMSE Workflows

- [`ListParallelWorkers()`](https://msetool.openmse.com/reference/ListParallelWorkers.md)
  [`CleanupOrphanWorkers()`](https://msetool.openmse.com/reference/ListParallelWorkers.md)
  : List and Clean Up Parallel Worker Processes

## Management Procedures

Management advice, built-in management procedures and their components,
and tools for defining MP variants.

### Advice

- [`Advice()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `TAC<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`TACType()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `TACType<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`TACUnit()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `TACUnit<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`EffType()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `EffType<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`BagLimit()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `BagLimit<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`LimitType()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `LimitType<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`ClosureMode()`](https://msetool.openmse.com/reference/Advice.md)
  [`` `ClosureMode<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  [`` `Advice<-`() ``](https://msetool.openmse.com/reference/Advice.md)
  : Management Advice Constructor and Accessors

- [`advice-class`](https://msetool.openmse.com/reference/advice-class.md)
  :

  The `advice` S4 Class

- [`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md)
  : Aggregate Bag Limit Constructor

- [`aggbaglimit-class`](https://msetool.openmse.com/reference/aggbaglimit-class.md)
  :

  The `aggbaglimit` S4 Class

### Built-in MPs

- [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md)
  [`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md) :
  Empirical Index-Based Management Procedures
- [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
  : Surplus Production Model Management Procedure
- [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md) : Fit a
  Surplus Production Model to Catch and Index Data
- [`SPControl()`](https://msetool.openmse.com/reference/SPControl.md) :
  Numerical Settings for the Internal Surplus Production Model
- [`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)
  : Settings for the SPiCT Surplus Production Model
- [`SPEstimates()`](https://msetool.openmse.com/reference/SPEstimates.md)
  : Extract Surplus Production Model Estimates from an MSE
- [`CurrentEffort()`](https://msetool.openmse.com/reference/ExampleMPs.md)
  [`CurrentCatch()`](https://msetool.openmse.com/reference/ExampleMPs.md)
  [`CurrentLandings()`](https://msetool.openmse.com/reference/ExampleMPs.md)
  [`AverageCatch()`](https://msetool.openmse.com/reference/ExampleMPs.md)
  [`ExampleMPs()`](https://msetool.openmse.com/reference/ExampleMPs.md)
  : Example Management Procedures
- [`refFMSY()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`refFMSY75()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`refFMSY50()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`refMSY()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`refMSY75()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`refMSY50()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`refFCurr()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`NoFishing()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  [`ReferenceMPs()`](https://msetool.openmse.com/reference/ReferenceMPs.md)
  : Reference Management Procedures

### MP Components

- [`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md)
  : Hockey-Stick Harvest Control Rule

- [`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md)
  : Constrain a TAC Change Between Management Cycles

- [`FilterTAC()`](https://msetool.openmse.com/reference/FilterTAC.md) :

  Filter a TAC Recommendation for `data`/`mp`-Style Management
  Procedures

- [`SmoothSeries()`](https://msetool.openmse.com/reference/SmoothSeries.md)
  : Smooth a Time Series with a Loess Polynomial Smoother

- [`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md) :
  Set Argument Values of a Management Procedure

### Debugging MPs

- [`Log()`](https://msetool.openmse.com/reference/Log.md) : Display Log
  Messages
- [`DebugMP()`](https://msetool.openmse.com/reference/DebugMP.md) :
  Debug a Failed Management Procedure
- [`DeleteLogs()`](https://msetool.openmse.com/reference/DeleteLogs.md)
  : Delete the Log Directory
- [`RecordMP()`](https://msetool.openmse.com/reference/RecordMP.md)
  [`RecordHCR()`](https://msetool.openmse.com/reference/RecordMP.md)
  [`RecordSpec()`](https://msetool.openmse.com/reference/RecordMP.md)
  [`RecordIndex()`](https://msetool.openmse.com/reference/RecordMP.md)
  [`RecordBiomass()`](https://msetool.openmse.com/reference/RecordMP.md)
  : Record the Calculations of an MP for ReplayMP()
- [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) :
  Replay the Decisions of an MP in an MSE
- [`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md)
  [`plot(`*`<mpreplay>`*`)`](https://msetool.openmse.com/reference/ReplayPlot.md)
  : Plot One Year of an MP Replay
- [`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md)
  : Panels of One Year of an MP Replay
- [`ReplayAnimate()`](https://msetool.openmse.com/reference/ReplayAnimate.md)
  : Animate the Plots of an MP Replay
- [`MPFailureRate()`](https://msetool.openmse.com/reference/MPFailureRate.md)
  : Per-MP Effort/TAC Solver Failure Rate
- [`SummarizeConvergence()`](https://msetool.openmse.com/reference/SummarizeConvergence.md)
  : Summarize Effort/TAC Solver Convergence

## Extract Results

Extract simulated time series, management outcomes, and posterior
predicted data from `hist` and `mse` objects.

- [`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md)
  [`SBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md)
  [`SProduction()`](https://msetool.openmse.com/reference/bio_timeseries.md)
  [`VBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md)
  : Extract Biological Time Series

- [`Interactions()`](https://msetool.openmse.com/reference/catch_timeseries.md)
  [`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)
  [`` `Landings<-`() ``](https://msetool.openmse.com/reference/catch_timeseries.md)
  [`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md)
  [`` `Discards<-`() ``](https://msetool.openmse.com/reference/catch_timeseries.md)
  [`Removals()`](https://msetool.openmse.com/reference/catch_timeseries.md)
  : Extract or Assign Catch Time Series

- [`FInteract()`](https://msetool.openmse.com/reference/F_timeseries.md)
  [`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md)
  [`FRetain()`](https://msetool.openmse.com/reference/F_timeseries.md) :
  Extract Fishing Mortality Time Series

- [`Number()`](https://msetool.openmse.com/reference/Number.md) :
  Extract Number-at-Age time series

- [`Recruits()`](https://msetool.openmse.com/reference/Recruits.md) :
  Extract Recruitment Time Series

- [`TACs()`](https://msetool.openmse.com/reference/TACs.md) : Extract
  TAC Recommendations from an MSE Object

- [`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md)
  : Extract TAC Attainment from an MSE Object

- [`EffortAttainment()`](https://msetool.openmse.com/reference/EffortAttainment.md)
  : Extract Effort Attainment from an MSE Object

- [`MaxFEffect()`](https://msetool.openmse.com/reference/MaxFEffect.md)
  : Extract Where the Fishing Mortality Cap Reduced Fishing

- [`BagLimitEffect()`](https://msetool.openmse.com/reference/BagLimitEffect.md)
  : Extract the Effect of Bag Limits from an MSE Object

- [`PPD()`](https://msetool.openmse.com/reference/PPD.md) : Extract and
  Reconstruct Posterior Predicted Data (PPD)

- [`timeseries-class`](https://msetool.openmse.com/reference/timeseries-class.md)
  :

  `Timeseries` Class

- [`popdynamics-class`](https://msetool.openmse.com/reference/popdynamics-class.md)
  [`popdynamics`](https://msetool.openmse.com/reference/popdynamics-class.md)
  :

  `popdynamics` Class

## Reference Points

Calculate and access MSY, per-recruit, and unfished reference points.

- [`MSYRefs()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`MSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`FMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `FMSY<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`BMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `BMSY<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SBMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `SBMSY<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SPMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `SPMSY<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SPRMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `SPRMSY<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`MSYLandings()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `MSYLandings<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`MSYDiscards()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`` `MSYDiscards<-`() ``](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`F01()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`FMax()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`FSPR()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`FMed()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`FCrash()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SPRcrash()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`BLow()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SPR0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`MGT()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`B0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SB0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`SP0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  [`N0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  : Reference Point Accessors

- [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md) :
  Calculate MSY Reference Points

- [`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md)
  : Calculate Per-Recruit and Replacement-Line Reference Points

- [`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md) :
  Calculate the BLow Reference Point

- [`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md)
  : Calculate Per-Recruit Quantities

- [`CalcMGT()`](https://msetool.openmse.com/reference/CalcMGT.md) : Mean
  Generation Time

- [`B_B0()`](https://msetool.openmse.com/reference/relative_ref.md)
  [`SB_SB0()`](https://msetool.openmse.com/reference/relative_ref.md)
  [`SP_SP0()`](https://msetool.openmse.com/reference/relative_ref.md)
  [`B_BMSY()`](https://msetool.openmse.com/reference/relative_ref.md)
  [`SB_SBMSY()`](https://msetool.openmse.com/reference/relative_ref.md)
  [`SP_SPMSY()`](https://msetool.openmse.com/reference/relative_ref.md)
  [`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md) :
  Biomass and Fishing Mortality Relative to Reference Points

- [`CalcInnovationCov()`](https://msetool.openmse.com/reference/CalcInnovationCov.md)
  : Calculate Innovation Covariance Matrix for Multivariate AR(1)

- [`RefChangeYears()`](https://msetool.openmse.com/reference/RefChangeYears.md)
  [`print(`*`<RefChangeYears>`*`)`](https://msetool.openmse.com/reference/RefChangeYears.md)
  : Years Where Reference Point Inputs Change

- [`reference-class`](https://msetool.openmse.com/reference/reference-class.md)
  : Reference Points Object

- [`refpointsMSY-class`](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  :

  The `refpointsMSY` S4 Class

- [`Unfished()`](https://msetool.openmse.com/reference/unfished-class.md)
  [`Equilibrium()`](https://msetool.openmse.com/reference/unfished-class.md)
  [`Dynamic()`](https://msetool.openmse.com/reference/unfished-class.md)
  :

  `unfished` Class

- [`equilibrium-class`](https://msetool.openmse.com/reference/equilibrium-class.md)
  :

  The `equilibrium` S4 Class

- [`perrecruit-class`](https://msetool.openmse.com/reference/perrecruit-class.md)
  :

  The `perrecruit` S4 Class

## Performance Metrics

Built-in performance metrics for evaluating MSE results.

- [`P10()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`P50()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`P100()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`PNOF()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`LTY()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`STY()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`Yield()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`PGK()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`AAVY()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  [`AAVE()`](https://msetool.openmse.com/reference/PerformanceMetric.md)
  : Performance Metrics Methods

- [`PM_FFMSY()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_SBSBMSY()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_SPSPMSY()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_SBSB0()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_SPSP0()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Kobe()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Status()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Red()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_MinStatus()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_SBSBlim()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_SPSPlim()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Safety()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Rebuild()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Removals()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Landings()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Yield()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_LogYield()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_RelYield()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_AAVY()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_AAVE()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_Stability()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_TACLimited()`](https://msetool.openmse.com/reference/PM.md)
  [`PM_TACAttained()`](https://msetool.openmse.com/reference/PM.md) :
  Performance Metrics

- [`pm-class`](https://msetool.openmse.com/reference/pm-class.md) :

  `pm` Class

- [`Caption()`](https://msetool.openmse.com/reference/PM-accessors.md)
  [`` `Caption<-`() ``](https://msetool.openmse.com/reference/PM-accessors.md)
  [`Mean()`](https://msetool.openmse.com/reference/PM-accessors.md)
  [`` `Mean<-`() ``](https://msetool.openmse.com/reference/PM-accessors.md)
  [`MPs()`](https://msetool.openmse.com/reference/PM-accessors.md)
  [`` `MPs<-`() ``](https://msetool.openmse.com/reference/PM-accessors.md)
  [`Prob()`](https://msetool.openmse.com/reference/PM-accessors.md)
  [`` `Prob<-`() ``](https://msetool.openmse.com/reference/PM-accessors.md)
  [`Stat()`](https://msetool.openmse.com/reference/PM-accessors.md)
  [`` `Stat<-`() ``](https://msetool.openmse.com/reference/PM-accessors.md)
  : Performance Metric Accessors

- [`PM-equations`](https://msetool.openmse.com/reference/PM-equations.md)
  : Performance Metric Equations

- [`NewPM()`](https://msetool.openmse.com/reference/NewPM.md) : Create a
  Custom Performance Metric

- [`PMYears()`](https://msetool.openmse.com/reference/PMYears.md) :
  Years in Which the Management Procedures Are Active

### Slick

Export MSE results to the Slick interactive viewer.

- [`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md) :

  Convert an `mse` Object to a Slick Object

- [`DefaultSlickPMs()`](https://msetool.openmse.com/reference/DefaultSlickPMs.md)
  :

  Default Performance Metrics for
  [`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md)

## Tuning

Tune a management procedure to maximise an objective subject to
performance constraints.

- [`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md) : Tune a
  Management Procedure to Meet Management Objectives

- [`TuneObjective()`](https://msetool.openmse.com/reference/TuneObjective.md)
  [`TuneConstraint()`](https://msetool.openmse.com/reference/TuneObjective.md)
  : Specify the Objective and Constraints for Tuning an MP

- [`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md)
  : Settings for Tuning an MP

- [`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md) :
  Tables from a Tuned MP

- [`show(`*`<tunemp>`*`)`](https://msetool.openmse.com/reference/tunemp-class.md)
  :

  The `tunemp` S4 Class

## Plotting

### Operating Model Components

- [`PlotOM()`](https://msetool.openmse.com/reference/PlotOM.md)
  [`plot(`*`<om>`*`,`*`<ANY>`*`)`](https://msetool.openmse.com/reference/PlotOM.md)
  : Plot an Operating Model Summary

- [`PlotStock()`](https://msetool.openmse.com/reference/PlotStock.md)
  [`plot(`*`<stock>`*`,`*`<ANY>`*`)`](https://msetool.openmse.com/reference/PlotStock.md)
  : Plot All Biological Schedules for a Stock

- [`PlotFleet()`](https://msetool.openmse.com/reference/PlotFleet.md)
  [`plot(`*`<fleet>`*`,`*`<ANY>`*`)`](https://msetool.openmse.com/reference/PlotFleet.md)
  : Plot All Fishery Schedules for a Fleet

- [`print(`*`<PlotStockList>`*`)`](https://msetool.openmse.com/reference/print.PlotStockList.md)
  :

  Print a `PlotStockList` object

- [`print(`*`<PlotFleetList>`*`)`](https://msetool.openmse.com/reference/print.PlotFleetList.md)
  :

  Print a `PlotFleetList` object

- [`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md)
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)
  : Plot the Length-at-Age Schedule

- [`PlotWeight()`](https://msetool.openmse.com/reference/PlotWeight.md)
  [`PlotWeightCurve()`](https://msetool.openmse.com/reference/PlotWeight.md)
  : Plot the Weight-at-Age Schedule

- [`PlotMaturity()`](https://msetool.openmse.com/reference/PlotMaturity.md)
  [`PlotMaturityCurve()`](https://msetool.openmse.com/reference/PlotMaturity.md)
  : Plot the Maturity-at-Age Schedule

- [`PlotNaturalMortality()`](https://msetool.openmse.com/reference/PlotNaturalMortality.md)
  [`PlotNaturalMortalityCurve()`](https://msetool.openmse.com/reference/PlotNaturalMortality.md)
  : Plot the Natural Mortality-at-Age Schedule

- [`PlotFecundity()`](https://msetool.openmse.com/reference/PlotFecundity.md)
  [`PlotFecundityCurve()`](https://msetool.openmse.com/reference/PlotFecundity.md)
  : Plot the Fecundity-at-Age Schedule

- [`PlotSRR()`](https://msetool.openmse.com/reference/PlotSRR.md)
  [`PlotSRRCurve()`](https://msetool.openmse.com/reference/PlotSRR.md) :
  Plot the Stock-Recruit Relationship

- [`PlotRecDevs()`](https://msetool.openmse.com/reference/PlotRecDevs.md)
  : Plot Recruitment Deviations

- [`PlotSpatial()`](https://msetool.openmse.com/reference/PlotSpatial.md)
  : Plot Spatial Structure

- [`PlotHerm()`](https://msetool.openmse.com/reference/PlotHerm.md) :
  Plot Stock Transitions (Hermaphroditism)

- [`PlotDepletion()`](https://msetool.openmse.com/reference/PlotDepletion.md)
  : Plot Initial/Final Depletion

- [`PlotALK()`](https://msetool.openmse.com/reference/PlotALK.md) : Plot
  the Age-Length Key

- [`PlotAWK()`](https://msetool.openmse.com/reference/PlotAWK.md) : Plot
  the Age-Weight Key

- [`PlotSelectivity()`](https://msetool.openmse.com/reference/PlotSelectivity.md)
  [`PlotSelectivityCurve()`](https://msetool.openmse.com/reference/PlotSelectivity.md)
  : Plot the Selectivity Schedule

- [`PlotRetention()`](https://msetool.openmse.com/reference/PlotRetention.md)
  [`PlotRetentionCurve()`](https://msetool.openmse.com/reference/PlotRetention.md)
  : Plot the Retention Schedule

- [`PlotDiscardMortality()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md)
  [`PlotDiscardMortalityCurve()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md)
  : Plot the Discard Mortality Schedule

- [`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md)
  [`PlotEffortCurve()`](https://msetool.openmse.com/reference/PlotEffort.md)
  : Plot Fishing Effort

- [`PlotCatchability()`](https://msetool.openmse.com/reference/PlotCatchability.md)
  : Plot Catchability

- [`PlotClosure()`](https://msetool.openmse.com/reference/PlotClosure.md)
  : Plot Spatial Closures

- [`plot_schedule`](https://msetool.openmse.com/reference/plot_schedule.md)
  : Plot Biological and Gear Schedules

### Simulation Output and Data

Plot the simulated dynamics of `hist` and `mse` objects and the observed
fishery time series of a `data` object.

- [`PlotNumber()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotRecruits()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotBiomass()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotSBiomass()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotSProduction()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotF()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotVBiomass()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotLandings()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotDiscards()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotInteractions()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotRemovals()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotCatch()`](https://msetool.openmse.com/reference/plot_hist.md)
  [`PlotDynamics()`](https://msetool.openmse.com/reference/plot_hist.md)
  : Plot Historical and Projected Dynamics

- [`PlotCPUE()`](https://msetool.openmse.com/reference/plot_data.md)
  [`PlotSurvey()`](https://msetool.openmse.com/reference/plot_data.md)
  [`PlotData()`](https://msetool.openmse.com/reference/plot_data.md)
  [`plot(`*`<data>`*`,`*`<ANY>`*`)`](https://msetool.openmse.com/reference/plot_data.md)
  : Plot Observed Fishery Data

- [`PlotLandingsAtAge()`](https://msetool.openmse.com/reference/plot_comp.md)
  [`PlotDiscardsAtAge()`](https://msetool.openmse.com/reference/plot_comp.md)
  [`PlotLandingsAtSize()`](https://msetool.openmse.com/reference/plot_comp.md)
  [`PlotDiscardsAtSize()`](https://msetool.openmse.com/reference/plot_comp.md)
  [`PlotSurveyAtAge()`](https://msetool.openmse.com/reference/plot_comp.md)
  [`PlotSurveyAtSize()`](https://msetool.openmse.com/reference/plot_comp.md)
  : Plot Age and Size Composition Data

- [`PlotIndexFit()`](https://msetool.openmse.com/reference/PlotIndexFit.md)
  : Plot Observed/Simulated Index Against the Underlying Population
  Trend

- [`PlotCompShift()`](https://msetool.openmse.com/reference/PlotCompShift.md)
  :

  Validate `Shift` for Composition Data

### MSE Performance

Plot management procedure performance with the Slick plotting functions.

- [`PlotKobe()`](https://msetool.openmse.com/reference/plot_performance.md)
  [`PlotTradeoff()`](https://msetool.openmse.com/reference/plot_performance.md)
  [`PlotPMBoxplot()`](https://msetool.openmse.com/reference/plot_performance.md)
  [`PlotQuilt()`](https://msetool.openmse.com/reference/plot_performance.md)
  [`PlotSpider()`](https://msetool.openmse.com/reference/plot_performance.md)
  [`PlotPMTimeseries()`](https://msetool.openmse.com/reference/plot_performance.md)
  : Plot MSE Performance

## Models

Statistical models for life-history schedules, selectivity, retention,
natural mortality, and stock-recruit relationships.

- [`vonBert()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  [`Brody()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  [`Gompertz()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  [`Richards()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  [`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  : Length-at-Age Growth Models
- [`WeightatAge()`](https://msetool.openmse.com/reference/Weight-Models.md)
  [`WeightatLength()`](https://msetool.openmse.com/reference/Weight-Models.md)
  [`WeightatMeanLength()`](https://msetool.openmse.com/reference/Weight-Models.md)
  [`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)
  : Weight-at-Age and Weight-at-Length Models
- [`MaturityModelsWeight()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  [`MaturityAtAge()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  [`MaturityAtLength()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  [`MaturityAtWeight()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  [`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  [`MaturityModelsLength()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  [`MaturityModelsAge()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  : Maturity Models: Age, Length, and Weight
- [`FecundityAtAge()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  [`FecundityAtLength()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  [`FecundityAtWeight()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  [`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  [`FecundityModelsLength()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  [`FecundityModelsAge()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  [`FecundityModelsWeight()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  : Fecundity Models
- [`MortalityAtAge()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  [`LorenzenMortalityLength()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  [`LorenzenMortalityWeight()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  [`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  : Natural Mortality Models
- [`SelectivityAtAge()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityKnifeEdgeAge()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityAtLength()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityKnifeEdgeLength()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityAtWeight()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`DoubleNormal()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`DoubleNormalWeight()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityModelsLength()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityModelsAge()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  [`SelectivityModelsWeight()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  : Selectivity Models
- [`RetentionAtAge()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionKnifeEdgeAge()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionAtLength()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionKnifeEdgeLength()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionAtWeight()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`DoubleNormalRetention()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`DoubleNormalRetentionWeight()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionModelsLength()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionModelsAge()`](https://msetool.openmse.com/reference/Retention-Models.md)
  [`RetentionModelsWeight()`](https://msetool.openmse.com/reference/Retention-Models.md)
  : Retention Models
- [`BevertonHolt()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`BevertonHolt_RelRec()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`Ricker()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`Ricker_RelRec()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`HockeyStick()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`HockeyStick_RelRec()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`SurvivalSRR()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`SurvivalSRR_RelRec()`](https://msetool.openmse.com/reference/SRRModels.md)
  [`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md) :
  Stock–Recruitment Relationships (SRR)
- [`SRRSteepness()`](https://msetool.openmse.com/reference/SRRSteepness.md)
  [`SRRAlphaBeta()`](https://msetool.openmse.com/reference/SRRSteepness.md)
  : Convert Between Steepness and Alpha-Beta SRR Parameters
- [`allometric()`](https://msetool.openmse.com/reference/model-helpers.md)
  [`dnormal()`](https://msetool.openmse.com/reference/model-helpers.md)
  [`double_normal()`](https://msetool.openmse.com/reference/model-helpers.md)
  [`logistic_50_95()`](https://msetool.openmse.com/reference/model-helpers.md)
  : Selectivity, Retention, Weight, Fecundity, and Maturity Model
  Helpers
- [`GenMeanAtAge()`](https://msetool.openmse.com/reference/GenMeanAtLength.md)
  [`GenMeanAtLength()`](https://msetool.openmse.com/reference/GenMeanAtLength.md)
  [`GenMeanAtWeight()`](https://msetool.openmse.com/reference/GenMeanAtLength.md)
  : Generate Mean-at-Age, Length, or Weight Arrays

## Population Dynamics

Functions for calculating unfished state, survival, per-recruit
quantities, age-length keys, and spatial distribution.

### Unfished

- [`CalcUnfished_Dynamic()`](https://msetool.openmse.com/reference/CalcUnfished_Dynamic.md)
  : Calculate Dynamic Unfished Population Dynamics
- [`CalcUnfished_Equilibrium()`](https://msetool.openmse.com/reference/CalcUnfished_Equilibrium.md)
  : Calculate Equilibrium Unfished Population Dynamics
- [`CalcUnfishedNumber()`](https://msetool.openmse.com/reference/CalcUnfishedNumber.md)
  : Calculate Equilibrium Unfished Number-at-Age
- [`CalcUnfishedSurvival()`](https://msetool.openmse.com/reference/CalcUnfishedSurvival.md)
  : Calculate Unfished Survival

### Per-Recruit and Survival

- [`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md) :
  Unfished Spawning Production Per Recruit
- [`CalcSurvival()`](https://msetool.openmse.com/reference/CalcSurvival.md)
  : Calculate Cumulative Survival-at-Age

### Equilibrium

- [`CalcEquilibrium()`](https://msetool.openmse.com/reference/CalcEquilibrium.md)
  : Calculate Absolute Equilibrium Quantities

### Age-Length Key

- [`CalcAgeClasses()`](https://msetool.openmse.com/reference/CalcAgeClasses.md)
  : Calculate Age Classes
- [`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md)
  : Calculate an Age-Size Key

### Spatial

- [`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md)
  : Calculate the Asymptotic Spatial Distribution of a Movement Matrix
- [`CalcUnfishedDist()`](https://msetool.openmse.com/reference/CalcUnfishedDist.md)
  : Calculate the Unfished Spatial Distribution
- [`FitMovement()`](https://msetool.openmse.com/reference/FitMovement.md)
  : Fit a Movement Matrix to Target Spatial Parameters

### Seasonal

- [`AdjustSeasonalFecundity()`](https://msetool.openmse.com/reference/AdjustSeasonalFecundity.md)
  : Adjust Fecundity to Reflect Seasonal Spawning Activity
- [`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md)
  : Set Seasonal R0 Using a Wrapped Normal Distribution
- [`WrappedNormal()`](https://msetool.openmse.com/reference/WrappedNormal.md)
  : Wrapped Normal Distribution

## Populate

Populate OM and component S4 object slots from parameter objects.

### General

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) :
  Populate Operating Model Components
- [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)
  : Populate an Operating Model

### Stock

- [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)
  : Populate a Stock Object
- [`PopulateDepletion()`](https://msetool.openmse.com/reference/PopulateDepletion.md)
  : Populate a Depletion Object
- [`PopulateProcessError()`](https://msetool.openmse.com/reference/PopulateProcessError.md)
  : Populate a Process Error Object
- [`PopulateFecundity()`](https://msetool.openmse.com/reference/PopulateFecundity.md)
  : Populate a Fecundity Object
- [`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)
  : Populate a Length Object
- [`PopulateMaturity()`](https://msetool.openmse.com/reference/PopulateMaturity.md)
  : Populate a Maturity Object
- [`PopulateNaturalMortality()`](https://msetool.openmse.com/reference/PopulateNaturalMortality.md)
  : Populate a Natural Mortality Object
- [`PopulateSpatial()`](https://msetool.openmse.com/reference/PopulateSpatial.md)
  : Populate a Spatial Object
- [`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md)
  : Populate an SRR Object
- [`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)
  : Populate a Weight-at-Age Object

### Fleet

- [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)
  : Populate a Fleet Object
- [`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)
  : Populate a Catchability Object
- [`PopulateClosure()`](https://msetool.openmse.com/reference/PopulateClosure.md)
  : Populate a Closure Object
- [`PopulateDiscardMortality()`](https://msetool.openmse.com/reference/PopulateDiscardMortality.md)
  : Populate a DiscardMortality Object
- [`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)
  : Populate an Effort Object
- [`PopulateRetention()`](https://msetool.openmse.com/reference/PopulateRetention.md)
  : Populate a Retention Object
- [`PopulateSelectivity()`](https://msetool.openmse.com/reference/PopulateSelectivity.md)
  : Populate a Selectivity Object

### Observation

- [`PopulateObs()`](https://msetool.openmse.com/reference/PopulateObs.md)
  : Populate an Obs Object
- [`PopulateCatchObs()`](https://msetool.openmse.com/reference/PopulateCatchObs.md)
  : Populate Catch Observation Error
- [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)
  : Populate Composition Observation Error
- [`PopulateEffortObs()`](https://msetool.openmse.com/reference/PopulateEffortObs.md)
  : Populate Effort Observation Error
- [`PopulateIndexObs()`](https://msetool.openmse.com/reference/PopulateIndexObs.md)
  : Populate Index Observation Error

### Implementation

- [`PopulateImp()`](https://msetool.openmse.com/reference/PopulateImp.md)
  : Populate an Imp Object
- [`PopulateImpSlot()`](https://msetool.openmse.com/reference/PopulateImpSlot.md)
  : Populate an ImpSlot Object

## Example Objects and Functions

Ready-to-use example stocks, fleets, and operating models for getting
started and testing.

### Stocks

- [`AlbacoreExStock`](https://msetool.openmse.com/reference/AlbacoreExStock.md)
  : Albacore Example Stock
- [`ButterfishExStock`](https://msetool.openmse.com/reference/ButterfishExStock.md)
  : Butterfish Example Stock
- [`SeasonalSpatialExStock`](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md)
  : Seasonal Spatial Example Stock
- [`GrouperFemaleExStock`](https://msetool.openmse.com/reference/GrouperExStock.md)
  [`GrouperMaleExStock`](https://msetool.openmse.com/reference/GrouperExStock.md)
  : Grouper Example Stocks (Female / Male)

### Fleets

- [`AsympExFleet`](https://msetool.openmse.com/reference/AsympExFleet.md)
  : Asymptotic Selectivity Example Fleet
- [`DomeExFleet`](https://msetool.openmse.com/reference/DomeExFleet.md)
  : Dome-Shaped Selectivity Example Fleet

### Implementation

- [`FullComplianceImp`](https://msetool.openmse.com/reference/FullComplianceImp.md)
  : Full-Compliance Implementation Error
- [`OverageImp`](https://msetool.openmse.com/reference/OverageImp.md) :
  Overage Implementation Error
- [`UnderageImp`](https://msetool.openmse.com/reference/UnderageImp.md)
  : Underage Implementation Error
- [`PartialSizeComplianceImp`](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md)
  : Partial Size-Regulation Compliance Implementation Error

### Operating Models

- [`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md)
  : Single Stock Example Operating Model
- [`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md) :
  Two-Fleet Example Operating Model
- [`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md)
  : Multi-Stock Multi-Fleet Example Operating Model
- [`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md) :
  Stock Complex Example Operating Model
- [`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md)
  : Seasonal Spatial Example Operating Model
- [`HermOM`](https://msetool.openmse.com/reference/HermOM.md) :
  Hermaphroditic Grouper Example Operating Model

## Convert Legacy Objects

Convert legacy class objects to the classes introduced in `v4.0`.

- [`Convert()`](https://msetool.openmse.com/reference/Convert.md) :
  Convert legacy S4 objects to new S4 object classes

- [`ConvertData()`](https://msetool.openmse.com/reference/ConvertData.md)
  :

  Convert Between Legacy `Data` and New `data` Classes

- [`ConvertFleet()`](https://msetool.openmse.com/reference/ConvertFleet.md)
  :

  Convert a Legacy Fleet Object to the Current `fleet` Class

- [`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md)
  : Convert a Legacy Imp Object to a New imp Class

- [`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md)
  : Convert Legacy MOM Object to New om Class

- [`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md)
  :

  Convert a Legacy Obs Object to the Current `obs` Class

- [`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md) :
  Convert Legacy OM Object to New om Class

- [`ConvertStock()`](https://msetool.openmse.com/reference/ConvertStock.md)
  :

  Convert a Legacy Stock Object to the Current `stock` Class

## Utilities

### Arrays

Create, reshape, and reduce named multi-dimensional arrays.

- [`AddDimension()`](https://msetool.openmse.com/reference/dimension-utils.md)
  [`DropDimension()`](https://msetool.openmse.com/reference/dimension-utils.md)
  : Add or Drop Named Dimensions of an Array
- [`Array2DF()`](https://msetool.openmse.com/reference/array_df_conversion.md)
  [`DF2Array()`](https://msetool.openmse.com/reference/array_df_conversion.md)
  : Convert Between Arrays and Data Frames
- [`List2Array()`](https://msetool.openmse.com/reference/list-array-conversion.md)
  [`Array2List()`](https://msetool.openmse.com/reference/list-array-conversion.md)
  : Convert Between Lists and Arrays
- [`ArraySum()`](https://msetool.openmse.com/reference/ArrayOperations.md)
  [`ArrayDivide()`](https://msetool.openmse.com/reference/ArrayOperations.md)
  [`ArrayMultiply()`](https://msetool.openmse.com/reference/ArrayOperations.md)
  [`ArraySubtract()`](https://msetool.openmse.com/reference/ArrayOperations.md)
  [`ArrayExtend()`](https://msetool.openmse.com/reference/ArrayOperations.md)
  [`` `ArrayFill<-`() ``](https://msetool.openmse.com/reference/ArrayOperations.md)
  : Perform Operations on Two Arrays
- [`Extend()`](https://msetool.openmse.com/reference/Extend.md)
  [`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md)
  [`ExtendAges()`](https://msetool.openmse.com/reference/Extend.md)
  [`ExtendClasses()`](https://msetool.openmse.com/reference/Extend.md)
  [`ExtendYears()`](https://msetool.openmse.com/reference/Extend.md)
  [`ExtendAreas()`](https://msetool.openmse.com/reference/Extend.md) :
  Extend an Array Along Named Dimensions
- [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
  : Reduce redundant Sim, Year, and Age dimensions in arrays
- [`SumOverAge()`](https://msetool.openmse.com/reference/SumOverDim.md)
  [`SumOverArea()`](https://msetool.openmse.com/reference/SumOverDim.md)
  [`SumOverClass()`](https://msetool.openmse.com/reference/SumOverDim.md)
  [`SumOverFleet()`](https://msetool.openmse.com/reference/SumOverDim.md)
  [`SumOverStock()`](https://msetool.openmse.com/reference/SumOverDim.md)
  [`SumOverYear()`](https://msetool.openmse.com/reference/SumOverDim.md)
  : Sum over named array dimensions

### Conversions and Distributions

- [`CR2h()`](https://msetool.openmse.com/reference/CR2h.md)
  [`h2CR()`](https://msetool.openmse.com/reference/CR2h.md) : Convert
  Between Steepness and Compensation Ratio
- [`logit()`](https://msetool.openmse.com/reference/logit.md)
  [`ilogit()`](https://msetool.openmse.com/reference/logit.md) : Logit
  and Inverse Logit (Sigmoid) Functions
- [`lb2kg()`](https://msetool.openmse.com/reference/unit-conversions.md)
  [`lb2mt()`](https://msetool.openmse.com/reference/unit-conversions.md)
  [`kg2lb()`](https://msetool.openmse.com/reference/unit-conversions.md)
  [`kg2mt()`](https://msetool.openmse.com/reference/unit-conversions.md)
  [`kg2_1000lb()`](https://msetool.openmse.com/reference/unit-conversions.md)
  [`inch2mm()`](https://msetool.openmse.com/reference/unit-conversions.md)
  [`mm2inch()`](https://msetool.openmse.com/reference/unit-conversions.md)
  : Unit Conversion Functions
- [`alphaconv()`](https://msetool.openmse.com/reference/alphaconv.md)
  [`betaconv()`](https://msetool.openmse.com/reference/alphaconv.md) :
  Calculate parameters for beta distribution from mean and standard
  deviation in normal space
- [`sdconv()`](https://msetool.openmse.com/reference/sdconv.md)
  [`mconv()`](https://msetool.openmse.com/reference/sdconv.md) :
  Lognormal moment conversion
- [`sample_steepness2()`](https://msetool.openmse.com/reference/sample_steepness2.md)
  [`derive_beta_par()`](https://msetool.openmse.com/reference/sample_steepness2.md)
  : Sample steepness given mean and cv
- [`trlnorm()`](https://msetool.openmse.com/reference/trlnorm.md)
  [`tdlnorm()`](https://msetool.openmse.com/reference/trlnorm.md) :
  Lognormal distribution
- [`calcMean()`](https://msetool.openmse.com/reference/calcMean.md) :
  Calculate Mean Probability
- [`calcProb()`](https://msetool.openmse.com/reference/calcProb.md) :
  Calculate Probability
- [`cv()`](https://msetool.openmse.com/reference/cv.md) : Calculate CV
  from vector of values
- [`rDirichletMultinomial()`](https://msetool.openmse.com/reference/rDirichletMultinomial.md)
  : Dirichlet-Multinomial Sampler
- [`ApplyAC()`](https://msetool.openmse.com/reference/ApplyAC.md) :
  Apply AR(1) autocorrelation to residuals

### Checks

- [`CheckCatch()`](https://msetool.openmse.com/reference/CheckCatch.md)
  : Check catch data availability and units
- [`CheckPackage()`](https://msetool.openmse.com/reference/CheckPackage.md)
  : Check that a required package is installed

### Objects

- [`Dim()`](https://msetool.openmse.com/reference/Dim.md) : Named
  Dimensions of an Object
- [`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
  : Test Whether an Object is Empty
- [`GetMetaData()`](https://msetool.openmse.com/reference/GetMetaData.md)
  : Retrieve Operating Model Metadata
- [`isNewObject()`](https://msetool.openmse.com/reference/isNewObject.md)
  : Test Whether an Object is a Default-Constructed Instance
- [`JoinYear()`](https://msetool.openmse.com/reference/JoinYear.md) :
  Join Two Objects Along the Year Dimension
- [`LoadArgs()`](https://msetool.openmse.com/reference/LoadArgs.md) :
  Load Function Arguments into an Environment
- [`MakeNamedList()`](https://msetool.openmse.com/reference/MakeNamedList.md)
  : Create a Named List
- [`NAor0()`](https://msetool.openmse.com/reference/NAor0.md) : Is a
  value NA or zero.
- [`Rename()`](https://msetool.openmse.com/reference/Rename.md) : Rename
  Stocks and Fleets in an OM
- [`Reorder()`](https://msetool.openmse.com/reference/Reorder.md) :
  Reorder Stocks and Fleets in an OM
- [`S4SlotSizes()`](https://msetool.openmse.com/reference/S4SlotSizes.md)
  : Summarise S4 Object Memory Usage by Slot
- [`Save()`](https://msetool.openmse.com/reference/Save.md) : Save an
  Object to Disk
- [`UpdateObject()`](https://msetool.openmse.com/reference/UpdateObject.md)
  [`UpdateSlots()`](https://msetool.openmse.com/reference/UpdateObject.md)
  : Update an S4 Object and Its Slots

## Legacy Classes & Functions

These classes, functions, and objects were developed prior to `v4.0`.
They are still included in the package for backwards compatibility, but
are no longer actively developed. Existing users should migrate to the
new structure.

### Legacy S4 Classes

- [`Data-legacy-class`](https://msetool.openmse.com/reference/Data-legacy-class.md)
  [`Data-class`](https://msetool.openmse.com/reference/Data-legacy-class.md)
  :

  Class `'Data'`

- [`Fleet-legacy-class`](https://msetool.openmse.com/reference/Fleet-legacy-class.md)
  [`Fleet-class`](https://msetool.openmse.com/reference/Fleet-legacy-class.md)
  :

  Class `'Fleet'`

- [`Hist-legacy-class`](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  [`Hist-class`](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  :

  Class `'Hist'`

- [`Imp-legacy-class`](https://msetool.openmse.com/reference/Imp-legacy-class.md)
  [`Imp-class`](https://msetool.openmse.com/reference/Imp-legacy-class.md)
  :

  Class `'Imp'`

- [`MMSE-legacy-class`](https://msetool.openmse.com/reference/MMSE-legacy-class.md)
  [`MMSE-class`](https://msetool.openmse.com/reference/MMSE-legacy-class.md)
  :

  Class `'MMSE'`

- [`MOM-legacy-class`](https://msetool.openmse.com/reference/MOM-legacy-class.md)
  [`MOM-class`](https://msetool.openmse.com/reference/MOM-legacy-class.md)
  :

  Class `'MOM'`

- [`MSE-legacy-class`](https://msetool.openmse.com/reference/MSE-legacy-class.md)
  [`MSE-class`](https://msetool.openmse.com/reference/MSE-legacy-class.md)
  :

  Class `'MSE'`

- [`Obs-legacy-class`](https://msetool.openmse.com/reference/Obs-legacy-class.md)
  [`Obs-class`](https://msetool.openmse.com/reference/Obs-legacy-class.md)
  :

  Class `'Obs'`

- [`OM-legacy-class`](https://msetool.openmse.com/reference/OM-legacy-class.md)
  [`OM-class`](https://msetool.openmse.com/reference/OM-legacy-class.md)
  :

  Class `'OM'`

- [`PMobj-class`](https://msetool.openmse.com/reference/PMobj-class.md)
  : An object for storing data for analysis using data-limited methods

- [`Rec-class`](https://msetool.openmse.com/reference/Rec-class.md) :

  Class `'Rec'`

- [`Stock-legacy-class`](https://msetool.openmse.com/reference/Stock-legacy-class.md)
  [`Stock-class`](https://msetool.openmse.com/reference/Stock-legacy-class.md)
  :

  Class `'Stock'`

### Legacy OM Functions

- [`testOM`](https://msetool.openmse.com/reference/OM-class-objects.md)
  : OM class objects
- [`MSEextra()`](https://msetool.openmse.com/reference/MSEextra.md) :
  Load more data from MSEextra package
- [`Replace()`](https://msetool.openmse.com/reference/Replace.md) :
  Replace an existing Stock, Fleet, Obs, or Imp object
- [`SubCpars()`](https://msetool.openmse.com/reference/SubCpars.md) :
  Subset the cpars slot in an operating model
- [`SubOM()`](https://msetool.openmse.com/reference/SubOM.md) : Subset a
  Stock, Fleet, Obs, or Imp object from an OM object
- [`validcpars()`](https://msetool.openmse.com/reference/validcpars.md)
  : Valid custom parameters (cpars)

### Legacy Objects

- [`DecE_Dom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`DecE_HDom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`DecE_NDom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`FlatE_Dom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`FlatE_HDom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`FlatE_NDom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Generic_DecE`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Generic_FlatE`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Generic_Fleet`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Generic_IncE`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`IncE_HDom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`IncE_NDom`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Low_Effort_Non_Target`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Target_All_Fish`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  [`Targeting_Small_Fish`](https://msetool.openmse.com/reference/Fleet-class-objects.md)
  : Fleet class objects
- [`Overages`](https://msetool.openmse.com/reference/Imp-class-objects.md)
  [`Perfect_Imp`](https://msetool.openmse.com/reference/Imp-class-objects.md)
  : Imp class objects
- [`Generic_Obs`](https://msetool.openmse.com/reference/Obs-class-objects.md)
  [`Imprecise_Biased`](https://msetool.openmse.com/reference/Obs-class-objects.md)
  [`Imprecise_Unbiased`](https://msetool.openmse.com/reference/Obs-class-objects.md)
  [`Perfect_Info`](https://msetool.openmse.com/reference/Obs-class-objects.md)
  [`Precise_Biased`](https://msetool.openmse.com/reference/Obs-class-objects.md)
  [`Precise_Unbiased`](https://msetool.openmse.com/reference/Obs-class-objects.md)
  : Obs class objects
- [`Albacore`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Blue_shark`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Bluefin_tuna`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Bluefin_tuna_WAtl`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Butterfish`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Herring`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Mackerel`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Porgy`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Rockfish`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Snapper`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Sole`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  [`Toothfish`](https://msetool.openmse.com/reference/Stock-class-objects.md)
  : Stock class objects

### Legacy Data Objects & Functions

Includes functions to import and export Data objects, data frames
describing slots, manipulate Data objects, and generate examples.

- [`boxplot(`*`<Data>`*`)`](https://msetool.openmse.com/reference/boxplot.Data.md)
  : Boxplot of TAC recommendations

- [`Atlantic_mackerel`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`China_rockfish`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`Cobia`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`Example_datafile`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`Gulf_blue_tilefish`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`ourReefFish`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`Red_snapper`](https://msetool.openmse.com/reference/Data-class-objects.md)
  [`Simulation_1`](https://msetool.openmse.com/reference/Data-class-objects.md)
  : Data class objects

- [`DataSlots`](https://msetool.openmse.com/reference/DataSlots.md) :
  DataSlots

- [`Lag_Data()`](https://msetool.openmse.com/reference/Lag_Data.md) :

  Lag the time-series slots in a `Data` object by a specified number of
  time-steps

- [`plot(`*`<Data>`*`)`](https://msetool.openmse.com/reference/plot.Data.md)
  : Plot Data object

- [`Report()`](https://msetool.openmse.com/reference/Report.md) :
  Generate a Data Report

- [`SimulatedData`](https://msetool.openmse.com/reference/SimulatedData.md)
  : SimulatedData Data

- [`summary(`*`<Data>`*`)`](https://msetool.openmse.com/reference/summary-Data.md)
  : Summary of Data object

### Legacy MP General Functions

- [`Can()`](https://msetool.openmse.com/reference/Can.md)
  [`Cant()`](https://msetool.openmse.com/reference/Can.md)
  [`DLMdiag()`](https://msetool.openmse.com/reference/Can.md)
  [`Needed()`](https://msetool.openmse.com/reference/Can.md) : Identify
  management procedures (MPs) based on data availability
- [`Input()`](https://msetool.openmse.com/reference/Input.md) : Function
  to run a set of input control methods
- [`MPtype()`](https://msetool.openmse.com/reference/MPtype.md) :
  Management Procedure Type
- [`Required()`](https://msetool.openmse.com/reference/Required.md) :
  What management procedures need what data
- [`runInMP()`](https://msetool.openmse.com/reference/runInMP.md) : Runs
  input control MPs on a Data object.
- [`runMP()`](https://msetool.openmse.com/reference/runMP.md) : Run a
  Management Procedure
- [`TAC()`](https://msetool.openmse.com/reference/TAC.md) : Calculate
  TAC recommendations for more than one MP
- [`TACfilter()`](https://msetool.openmse.com/reference/TACfilter.md) :
  TAC Filter
- [`Uses()`](https://msetool.openmse.com/reference/Uses.md) : Find the
  Management Procedures that use a particular data slot

### Legacy Reference Management Procedures

Management procedures reflecting idealized management, e.g., perfect
knowledge of stock productivity, no fishing scenario, etc.

- [`FMSYref()`](https://msetool.openmse.com/reference/FMSYref.md)
  [`FMSYref50()`](https://msetool.openmse.com/reference/FMSYref.md)
  [`FMSYref75()`](https://msetool.openmse.com/reference/FMSYref.md)
  [`NFref()`](https://msetool.openmse.com/reference/FMSYref.md)
  [`curEref()`](https://msetool.openmse.com/reference/FMSYref.md) :
  Reference management procedures

### Legacy Run MSE Simulation

- [`setup()`](https://msetool.openmse.com/reference/setup.md) : Setup
  parallel processing

### General and Diagnostic Functions

- [`Dom()`](https://msetool.openmse.com/reference/Dom.md) : Determine
  dominate MPs
- [`summary(`*`<MSE>`*`)`](https://msetool.openmse.com/reference/summary-MSE.md)
  : Summary of MSE object

### Legacy Plot MSE Output (General)

- [`plot(`*`<MSE>`*`)`](https://msetool.openmse.com/reference/plot.MSE.md)
  : Plot MSE object

### Legacy multiMSE

Multi-population (two-sex or multi-stock), multi-fleet operating models
(class MOM) and corresponding MSE object (class MMSE)

- [`Albacore_TwoFleet`](https://msetool.openmse.com/reference/MOM-class-objects.md)
  : MOM class objects
- [`SimulateMOM()`](https://msetool.openmse.com/reference/multiMSE.md)
  [`ProjectMOM()`](https://msetool.openmse.com/reference/multiMSE.md)
  [`multiMSE()`](https://msetool.openmse.com/reference/multiMSE.md) :
  Run a multi-fleet multi-stock Management Strategy Evaluation
- [`plot(`*`<MMSE>`*`)`](https://msetool.openmse.com/reference/plot.MMSE.md)
  : Standard plot for an object of class MMSE (multi MSE)
- [`plot(`*`<MOM>`*`,`*`<missing>`*`)`](https://msetool.openmse.com/reference/plot.MOM.md)
  : Standard plot for an object of class MOM
- [`summary(`*`<MMSE>`*`)`](https://msetool.openmse.com/reference/summary-MMSE.md)
  : Summary of MMSE object

### Legacy Miscellaneous

Convenient user functions to process various objects

- [`avail()`](https://msetool.openmse.com/reference/avail.md) : What
  objects of this class are available

- [`print(`*`<multiHist>`*`)`](https://msetool.openmse.com/reference/print.multiHist.md)
  :

  Print method for `multiHist` objects

- [`tinyErr()`](https://msetool.openmse.com/reference/tinyErr.md) :
  Remove observation, implementation, and process error

- [`writeCSV()`](https://msetool.openmse.com/reference/writeCSV.md) :
  Internal function to write CSVs for objects

### Legacy Data Functions

- [`CheckMPs()`](https://msetool.openmse.com/reference/CheckMPs.md) :
  Check that specified MPs are valid and will run on
  MSEtool::SimulatedData

### Legacy MP Functions

- [`CombineMMP()`](https://msetool.openmse.com/reference/CombineMMP.md)
  : Create a blank MP recommendations object (class Rec) of the right
  dimensions

### Legacy MSE Functions

- [`checkMSE()`](https://msetool.openmse.com/reference/checkMSE.md)
  [`addMPs()`](https://msetool.openmse.com/reference/checkMSE.md)
  [`joinMSE()`](https://msetool.openmse.com/reference/checkMSE.md)
  [`joinHist()`](https://msetool.openmse.com/reference/checkMSE.md)
  [`updateMSE()`](https://msetool.openmse.com/reference/checkMSE.md) :
  Utility functions for MSE objects
- [`joinData()`](https://msetool.openmse.com/reference/joinData.md) :
  Join Data objects present in a list
- [`Sub()`](https://msetool.openmse.com/reference/Sub.md) : Subset MSE
  object by management procedure (MP) or simulation.

### Legacy MMSE Functions

- [`addMMPs()`](https://msetool.openmse.com/reference/addMMPs.md) :
  Utility functions for multiMSE objects

### Legacy Internal Functions

Population dynamics functions and other processing functions

- [`applyMMP()`](https://msetool.openmse.com/reference/applyMMP.md) :
  Apply multi Management Procedures (class MMP) to a hierarchical list
  of Data class objects

- [`applyMP()`](https://msetool.openmse.com/reference/applyMP.md) :
  Apply Management Procedures to an object of class Data

- [`calcRefYield()`](https://msetool.openmse.com/reference/calcRefYield.md)
  : Calculate Reference Yield

- [`cparscheck()`](https://msetool.openmse.com/reference/cparscheck.md)
  :

  Internal function for checking that the `OM@cpars` is formatted
  correctly

- [`getmov2()`](https://msetool.openmse.com/reference/getmov2.md) :
  Optimization function to find a movement model that matches user
  specified movement characteristics modified for Rcpp.

- [`getsel()`](https://msetool.openmse.com/reference/getsel.md) :
  Calculate selectivity curve

- [`movestockCPP()`](https://msetool.openmse.com/reference/movestockCPP.md)
  : Apply the movement model to the stock for one time-step

- [`MSYCalcs()`](https://msetool.openmse.com/reference/MSYCalcs.md) :
  Internal function to calculate MSY Reference Points

- [`simCAA()`](https://msetool.openmse.com/reference/simCAA.md) :
  Simulate Catch-at-Age Data

- [`simCAL()`](https://msetool.openmse.com/reference/simCAL.md) :
  Simulate Catch-at-Length Data

- [`SampleCpars()`](https://msetool.openmse.com/reference/SampleCpars.md)
  : Sample custom pars

- [`SampleFleetPars()`](https://msetool.openmse.com/reference/SampleFleetPars.md)
  : Sample Fleet Parameters

- [`SampleImpPars()`](https://msetool.openmse.com/reference/SampleImpPars.md)
  : Sample Implementation Error Parameters

- [`SampleObsPars()`](https://msetool.openmse.com/reference/SampleObsPars.md)
  : Sample Observation Parameters

- [`SampleStockPars()`](https://msetool.openmse.com/reference/SampleStockPars.md)
  : Sample Stock parameters

### Legacy Internal multiMSE

- [`expandHerm()`](https://msetool.openmse.com/reference/Herm-int.md)
  [`checkHerm()`](https://msetool.openmse.com/reference/Herm-int.md)
  [`subsetHerm()`](https://msetool.openmse.com/reference/Herm-int.md) :
  Internal Herm functions
- [`multiData()`](https://msetool.openmse.com/reference/multiData.md) :
  Combine data among fleets
- [`multiDataS()`](https://msetool.openmse.com/reference/multiDataS.md)
  : Combine data among stocks

### Legacy Figures

- [`makeTransparent()`](https://msetool.openmse.com/reference/makeTransparent.md)
  : Make colors transparent

### Superseded Legacy Functions

Legacy functions superseded in MSEtool 4.0.0. They will be removed in a
future release.

- [`ASAP2OM()`](https://msetool.openmse.com/reference/ASAP2OM.md)
  [`ASAP2Data()`](https://msetool.openmse.com/reference/ASAP2OM.md) :
  Convert ASAP 3 assessments into an operating model

- [`Assess2MOM()`](https://msetool.openmse.com/reference/Assess2MOM.md)
  : Reads bootstrap estimates from a stock assessment model into a
  multi-fleet operating model.

- [`Assess2OM()`](https://msetool.openmse.com/reference/Assess2OM.md)
  [`VPA2OM()`](https://msetool.openmse.com/reference/Assess2OM.md) :

  Reads bootstrap estimates from a stock assessment model (including
  VPA) into an operating model. `Assess2OM` is identical to `VPA2OM`.

- [`Awatea2OM()`](https://msetool.openmse.com/reference/Awatea2OM.md) :
  Reads MCMC estimates from Awatea (Paul Starr) processed r file
  structure into an operating model

- [`BAM2MOM()`](https://msetool.openmse.com/reference/BAM2MOM.md) :
  Import a multi-stock, multi-fleet OM from a BAM object

- [`CalcAsymptoticDist()`](https://msetool.openmse.com/reference/CalcAsymptoticDist.md)
  : Calculates the asymptotic distribution from an initial distribution
  vector (V) and a markov movement matrix (M) (rows sum to 1)

- [`CALsimp()`](https://msetool.openmse.com/reference/CALsimp.md) :
  Simplifies the CAL slot of data object

- [`ChooseEffort()`](https://msetool.openmse.com/reference/Choose.md)
  [`ChooseM()`](https://msetool.openmse.com/reference/Choose.md)
  [`ChooseSelect()`](https://msetool.openmse.com/reference/Choose.md) :
  Manually map parameters for the historical period of operating model

- [`Converge()`](https://msetool.openmse.com/reference/Converge.md) :
  Check Convergence

- [`Cos_thresh_tab()`](https://msetool.openmse.com/reference/Cos_thresh_tab.md)
  : Current default thresholds for COSEWIC satisficing

- [`Cplot()`](https://msetool.openmse.com/reference/Cplot.md) : Plot the
  median biomass and yield relative to last historical year

- [`CSRA()`](https://msetool.openmse.com/reference/CSRA.md) : Catch at
  size reduction analysis

- [`Data2csv()`](https://msetool.openmse.com/reference/Data2csv.md) :
  Converts a Data object into a .csv data file

- [`Data_xl()`](https://msetool.openmse.com/reference/Data_xl.md) : Read
  in Data object from Excel spreadsheet

- [`DataInit()`](https://msetool.openmse.com/reference/DataInit.md) :
  Initialize Data Input Files

- [`DFO_bar()`](https://msetool.openmse.com/reference/DFO_bar.md) :
  Department of Fisheries and Oceans stock status bar plot

- [`DFO_hist()`](https://msetool.openmse.com/reference/DFO_hist.md) :
  Department of Fisheries and Oceans historical plot

- [`DFO_plot()`](https://msetool.openmse.com/reference/DFO_plot.md) :
  Department of Fisheries and Oceans trade-off plot

- [`DFO_plot2()`](https://msetool.openmse.com/reference/DFO_plot2.md) :
  Department of Fisheries and Oceans default plot 2

- [`DFO_proj()`](https://msetool.openmse.com/reference/DFO_proj.md) :
  Department of Fisheries and Oceans projection plot

- [`DFO_quant()`](https://msetool.openmse.com/reference/DFO_quant.md) :
  Department of Fisheries and Oceans biomass quantile plot

- [`DFO_report()`](https://msetool.openmse.com/reference/DFO_report.md)
  : Create a standard DFO MSE report

- [`DFO_spider()`](https://msetool.openmse.com/reference/DFO_spider.md)
  : DFO performance spider plot (top three MPs)

- [`DFO_tab()`](https://msetool.openmse.com/reference/DFO_tab.md) :
  Create a standard DFO performance table

- [`DFO_tab_formatted()`](https://msetool.openmse.com/reference/DFO_tab_formatted.md)
  : A formatted version of the standard DFO performance plot, color
  coded by thresholds

- [`doHCR()`](https://msetool.openmse.com/reference/doHCR.md) : Hockey
  Stick Harvest control rule that modifies TAC.

- [`doIfreq()`](https://msetool.openmse.com/reference/doIfreq.md) :
  Create indices that are sampled at various frequencies

- [`doRec()`](https://msetool.openmse.com/reference/doRec.md) :
  Calculate a management recommendation given constraints

- [`Emp()`](https://msetool.openmse.com/reference/Emp.md) : A flexible
  empirical management procedure.

- [`Fease()`](https://msetool.openmse.com/reference/Fease.md) : MP
  feasibility diagnostic

- [`hconv()`](https://msetool.openmse.com/reference/hconv.md)
  [`R0conv()`](https://msetool.openmse.com/reference/hconv.md)
  [`SRalphaconv()`](https://msetool.openmse.com/reference/hconv.md)
  [`SRbetaconv()`](https://msetool.openmse.com/reference/hconv.md) :
  Stock recruit parameterization

- [`iSCAM2OM()`](https://msetool.openmse.com/reference/iSCAM2OM.md)
  [`iSCAM2Data()`](https://msetool.openmse.com/reference/iSCAM2OM.md) :
  Reads MPD or MCMC estimates and data from iSCAM file structure into an
  operating model

- [`join_plots()`](https://msetool.openmse.com/reference/join_plots.md)
  : Plot several plots with a shared legend

- [`Kplot()`](https://msetool.openmse.com/reference/Kplot.md) : KOBE
  plot: a projection by projection plot of F/FMSY and B/BMSY

- [`LH2OM()`](https://msetool.openmse.com/reference/LH2OM.md)
  [`predictLH()`](https://msetool.openmse.com/reference/LH2OM.md) :
  Predict missing life-history parameters

- [`makeMOM()`](https://msetool.openmse.com/reference/makeMOM.md) :
  Utility for making multi-OMs

- [`makemov()`](https://msetool.openmse.com/reference/makemov.md) :
  Calculates movement matrices from user inputs for fraction in each
  area (fracs) and probability of staying in areas (prob)

- [`makeRel()`](https://msetool.openmse.com/reference/makeRel.md)
  [`print(`*`<Rel>`*`)`](https://msetool.openmse.com/reference/makeRel.md)
  [`predict(`*`<Rel>`*`)`](https://msetool.openmse.com/reference/makeRel.md)
  [`simulate(`*`<Rel>`*`)`](https://msetool.openmse.com/reference/makeRel.md)
  : MICE relationships for multi-OM

- [`ML2D()`](https://msetool.openmse.com/reference/ML2D.md) : Depletion
  and F estimation from mean length of catches

- [`MPurl()`](https://msetool.openmse.com/reference/MPurl.md) : Get help
  topic URL

- [`multidebug()`](https://msetool.openmse.com/reference/multidebug.md)
  : A basic comparison of runMSE output (MSE) and multiMSE (MMSE)

- [`NOAA_plot()`](https://msetool.openmse.com/reference/NOAA_plot.md) :
  National Oceanographic and Atmospheric Administration default plot 1

- [`OMdoc()`](https://msetool.openmse.com/reference/OMdoc.md) : Generate
  OM Documentation Report (deprecated)

- [`OneRep()`](https://msetool.openmse.com/reference/OneRep.md) : Make
  stochastic variables certain for only one rep

- [`plotFun()`](https://msetool.openmse.com/reference/plotFun.md) :
  Print out plotting functions

- [`plotmulti()`](https://msetool.openmse.com/reference/plotmulti.md) :
  A basic SSB plot for debugging runMSE output

- [`plotOFL()`](https://msetool.openmse.com/reference/plotOFL.md) : A
  generic OFL plot for NOAA use

- [`plotquant()`](https://msetool.openmse.com/reference/plotquant.md) :
  A fairly tidy time-series quantile plot

- [`plotRel()`](https://msetool.openmse.com/reference/plotRel.md) : Plot
  a relationship between stocks

- [`PMLimit()`](https://msetool.openmse.com/reference/PMLimit.md)
  [`PMObj()`](https://msetool.openmse.com/reference/PMLimit.md) : Create
  a table of Performance Limits and Performance Objectives

- [`Pplot()`](https://msetool.openmse.com/reference/Pplot.md) : A
  projection by projection plot of F/FMSY and B/BMSY

- [`Pplot2()`](https://msetool.openmse.com/reference/Pplot2.md) : A
  projection by projection plot of F/FMSY, B/BMSY, B/B0, and yield

- [`PWhisker()`](https://msetool.openmse.com/reference/PWhisker.md) :
  Performance Whisker Plot

- [`quantile_plot()`](https://msetool.openmse.com/reference/quantile_plot.md)
  : A quantile plot

- [`RealFease()`](https://msetool.openmse.com/reference/RealFease.md) :
  MP feasibility diagnostic using real data

- [`replic8()`](https://msetool.openmse.com/reference/replic8.md) :
  Enlarge (replicate) a DLM data object to create an additional
  dimension for simulation / sensitivity testing

- [`runCOSEWIC()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_Pplot()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_Dplot()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_Blow()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_Hplot()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_report()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_tab()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  [`COSEWIC_tab_formatted()`](https://msetool.openmse.com/reference/runCOSEWIC.md)
  : COSEWIC MSE run using the correct MPs and projected time horizon

- [`select_MP()`](https://msetool.openmse.com/reference/select_MP.md) :

  Select DataList for an MP from `MMSE@PPD`

- [`Sense()`](https://msetool.openmse.com/reference/Sense.md) :
  Sensitivity analysis

- [`simmov()`](https://msetool.openmse.com/reference/simmov.md)
  [`plot_mov()`](https://msetool.openmse.com/reference/simmov.md) :
  Calculates movement matrices from user inputs

- [`SketchFun()`](https://msetool.openmse.com/reference/SketchFun.md) :
  Manually map the historical relative fishing effort trajectory.

- [`smoothy()`](https://msetool.openmse.com/reference/smoothy.md) :
  General purpose polynomial smoother

- [`Splot()`](https://msetool.openmse.com/reference/Splot.md) : Standard
  MSE projection plot

- [`SS2Data()`](https://msetool.openmse.com/reference/SS2Data.md) :
  Reads data Stock Synthesis file structure into a Data object using
  package r4ss

- [`SS2DataMOM()`](https://msetool.openmse.com/reference/SS2DataMOM.md)
  : Reads data Stock Synthesis file structure into a nested Data object
  analogous with multiMSE

- [`SS2MOM()`](https://msetool.openmse.com/reference/SS2MOM.md)
  [`plot_SS2MOM()`](https://msetool.openmse.com/reference/SS2MOM.md)
  [`SS2OM()`](https://msetool.openmse.com/reference/SS2MOM.md)
  [`SSMOM2OM()`](https://msetool.openmse.com/reference/SS2MOM.md)
  [`plot_SS2OM()`](https://msetool.openmse.com/reference/SS2MOM.md)
  [`MOM_agg_fleets()`](https://msetool.openmse.com/reference/SS2MOM.md)
  : Import Stock Synthesis to MOM (2-sex multi-fleet) or OM (single-sex,
  single-fleet)

- [`SSBrefplot()`](https://msetool.openmse.com/reference/SSBrefplot.md)
  : Plot Spawning stock biomass and reference points for both historical
  and projected period

- [`Thresh_tab()`](https://msetool.openmse.com/reference/Thresh_tab.md)
  : Current default thresholds for DFO satisficing

- [`TradePlot()`](https://msetool.openmse.com/reference/TradePlot.md)
  [`Tplot()`](https://msetool.openmse.com/reference/TradePlot.md)
  [`Tplot2()`](https://msetool.openmse.com/reference/TradePlot.md)
  [`Tplot3()`](https://msetool.openmse.com/reference/TradePlot.md)
  [`NOAA_plot2()`](https://msetool.openmse.com/reference/TradePlot.md) :
  Generic Trade-Plot Function

- [`tune_MP()`](https://msetool.openmse.com/reference/tune_MP.md) : Tune
  MP

- [`Turing()`](https://msetool.openmse.com/reference/Turing.md)
  [`TuringMOM()`](https://msetool.openmse.com/reference/Turing.md) :
  Turing Test

- [`VOI()`](https://msetool.openmse.com/reference/VOI.md) : Calculate
  Value Of Information

- [`VOI2()`](https://msetool.openmse.com/reference/VOI2.md) : Calculate
  Value Of Information 2

- [`VOIplot()`](https://msetool.openmse.com/reference/VOIplot.md) : Yet
  another Value of Information Plot

- [`WHAM2OM()`](https://msetool.openmse.com/reference/WHAM2OM.md) :
  Takes a fitted SAM model and samples historical population and fishing
  dynamics from the MLE fit and variance-covariance matrix.

- [`wormplot()`](https://msetool.openmse.com/reference/wormplot.md) :
  Biomass wormplot

- [`XL2Data()`](https://msetool.openmse.com/reference/XL2Data.md) :
  Import a Data object from Excel file

- [`XL2Fleet()`](https://msetool.openmse.com/reference/XL2Fleet.md) :
  Import Fleet Object from Excel file

- [`XL2OM()`](https://msetool.openmse.com/reference/XL2OM.md) : Load OM
  from Excel file

- [`XL2Stock()`](https://msetool.openmse.com/reference/XL2Stock.md) :
  Import Stock Object from Excel file
