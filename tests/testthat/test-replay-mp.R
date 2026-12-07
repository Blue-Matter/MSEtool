# data of the first layer of a plot with all of Cols
.LayerData <- function(p, Cols) {
  for (L in p$layers)
    if (is.data.frame(L$data) && all(Cols %in% names(L$data))) return(L$data)
  NULL
}

test_that("ReplayMP() reproduces the recorded advice and builds the animations", {
  skip_on_cran()
  skip_if_not_installed('gganimate')
  HoldC <- function(Data) Advice(TAC = 0.9 * LastTAC(Data))
  class(HoldC) <- 'mp'
  Hist <- Simulate(SingleStockOM, nSim = 2, silent = TRUE)
  MSE  <- Project(Hist, list(IndexRate = IndexRate, SurplusProduction = SurplusProduction,
                             HoldC = HoldC,
                             SPLate = SetMPArgs(SurplusProduction, MinIndexYears = 23),
                             IR3 = structure(IndexRate, Interval = 3)), silent = TRUE)
  Proj <- Years(MSE@OM, 'Projection')

  R <- expect_no_warning(ReplayMP(MSE, 'IndexRate', Sim = 2))
  expect_s3_class(R, 'mpreplay')
  expect_equal(R$Table$Year, Proj)
  expect_equal(R$Table$Advice, R$Table$Recorded, tolerance = 1e-8)
  expect_named(R$Animations, c('Index', 'Status', 'HCR', 'Catch'))
  for (a in R$Animations) expect_s3_class(a, 'gganim')
  for (a in R$Animations[c('Index', 'Status', 'Catch')])
    expect_true(any(vapply(a$layers, \(L) inherits(L$geom, 'GeomVline'), logical(1))))
  Lines <- .LayerData(R$Animations$Status, c('Year', 'Value', 'Series', 'Frame'))
  expect_gt(nrow(Lines), 0)
  expect_true(all(as.numeric(Lines$Year) <= as.numeric(as.character(Lines$Frame))))
  OMS <- MSEtool:::.ReplayOMStatus(MSE, 'IndexRate', 2, R$Stock, 'SB')
  K <- attr(OMS, 'K')
  expect_true(K > 0 && K < 1)
  MSY <- MSEtool:::.ReplayOMRelative(MSE, 'IndexRate', 2, R$Stock, 'SB_SBMSY')
  Both <- merge(OMS, MSY, by = 'Year')
  expect_equal(Both$Value.x, Both$Value.y * K, tolerance = 0.05)
  OMI <- .LayerData(R$Animations$Index, c('Name', 'Year', 'Value', 'Frame'))
  expect_gt(nrow(OMI), 0)
  expect_true(all(OMI$Year < as.numeric(as.character(OMI$Frame))))
  CatchSeries <- unique(as.character(.LayerData(R$Animations$Catch, c('Series', 'Value'))$Series))
  expect_true(all(c('Landings', 'Past TACs') %in% CatchSeries))
  expect_named(ReplayMP(MSE, 'IndexRate', Sim = 2, Years = Proj[1:2], Status = NULL)$Animations,
               c('Index', 'HCR', 'Catch'))
  expect_error(ReplayMP(MSE, 1, Status = 'SB_SBMSY'), 'Status')

  Figs <- ReplayPanels(R, Proj[3])
  expect_named(Figs, c('Index', 'Status', 'HCR', 'Catch'))
  for (f in Figs) {
    expect_s3_class(f, 'ggplot')
    expect_false(inherits(f, 'gganim'))
  }
  expect_match(Figs$HCR$labels$title, as.character(Proj[3]))
  Pts <- Figs$HCR$layers[[length(Figs$HCR$layers) - 1]]$data
  expect_equal(unique(as.character(Pts$Frame)), as.character(Proj[3]))
  expect_length(unique(R$Animations$HCR$layers[[4]]$data$Frame), length(Proj))
  expect_s3_class(ReplayPanels(R, Proj[3], 'Catch'), 'ggplot')
  Full <- ReplayMP(MSE, 'IndexRate', Sim = 2, Years = Proj[1:2], IndexCap = Inf)$Animations$Index
  Cut  <- ReplayMP(MSE, 'IndexRate', Sim = 2, Years = Proj[1:2], IndexCap = 0.5)$Animations$Index
  First <- \(a) min(.LayerData(a, 'Observed')$Year)
  expect_gt(First(Cut), First(Full))
  expect_equal(min(diff(sort(unique(.LayerData(Cut, 'Observed')$Year)))), 1)
  expect_error(ReplayMP(MSE, 1, IndexCap = 0), 'IndexCap')
  expect_error(ReplayPanels(R, 1900), 'management years')

  # one-year figure with timeline, shading, and text
  Tm <- R$Timing
  expect_equal(Tm$Year, R$Table$Year)
  expect_equal(Tm$Calc, Tm$Year - 1)
  expect_equal(Tm$LastData, Tm$Year - DataLag(MSE@OM) - 1)
  expect_equal(Tm$Last[-nrow(Tm)], Tm$Year[-1] - 1)
  Fig <- ReplayPlot(R, Proj[3], IndexLabels = c(Foo = 'Not an index'))
  expect_s3_class(Fig, 'patchwork')
  expect_equal(Fig$patches$annotation$title, 'IndexRate')
  # advice in the subtitle, calculation details heading the timeline
  expect_match(Fig$patches$annotation$subtitle,
               sprintf('^TAC for %s = [^\n]*$', MSEtool:::.ReplaySpan(Proj[3], Tm$Last[3])))
  Detail <- sprintf('^Calculated in %d from the data up to %d\\.', Proj[3] - 1, Tm$LastData[3])
  expect_match(Fig$patches$plots[[1]]$labels$title, Detail)
  expect_match(Fig$patches$annotation$caption, '^Simulation 2\\.')
  expect_no_error(ggplot2::ggsave(tempfile(fileext = '.png'), Fig, width = 10, height = 9, dpi = 40))
  NoLine <- ReplayPlot(R, Proj[3], Timeline = FALSE)
  expect_match(NoLine$patches$plots[[1]]$labels$title, Detail)
  expect_equal(plot(R, Proj[3])$patches$annotation, Fig$patches$annotation)
  Bare <- ReplayPlot(R, Proj[3], Panels = c('Status', 'Catch'), Title = 'My MP', Subtitle = FALSE,
                       Caption = FALSE, Timeline = FALSE)
  expect_equal(Bare$patches$annotation$title, 'My MP')
  expect_null(Bare$patches$annotation$subtitle)
  expect_null(Bare$patches$annotation$caption)
  expect_length(Bare$patches$plots, 1)
  Relabel <- function(Panels, Year) {
    Panels$HCR <- Panels$HCR + ggplot2::labs(x = paste('Status in', Year))
    Panels
  }
  Mod <- ReplayPlot(R, Proj[3], Panels = c('HCR', 'Catch'), Timeline = FALSE, Subtitle = FALSE,
                    Modify = Relabel)
  expect_equal(Mod$patches$plots[[1]]$labels$x, paste('Status in', Proj[3]))
  expect_error(ReplayPlot(R, Proj[3], Modify = 'x'), 'Modify')
  expect_error(ReplayPlot(R, Proj[3], Modify = \(P, Y) NULL), 'list of')
  expect_error(ReplayPlot(R, Proj[3], Caption = 1), 'Caption')
  expect_error(ReplayPlot(R, Proj[3], IndexLabels = 'x'), 'IndexLabels')

  skip_if_not_installed('gifski')
  Short <- ReplayMP(MSE, 'IndexRate', Sim = 2, Years = Proj[1:3])
  File  <- tempfile(fileext = '.gif')
  G <- ReplayAnimate(Short, Panels = c('HCR', 'Catch'), fps = 4, width = 500, height = 250, file = File)
  expect_s3_class(G, 'gif_image')
  expect_true(file.exists(File))
  expect_error(ReplayAnimate(Short, Panels = 'Biomass'), 'No panel')
  expect_error(ReplayPanels(R, Proj[3], 'Biomass'), 'No panel')

  # the HCR is recorded only in years the fit converged, which varies across platforms
  Est <- SPEstimates(MSE)
  Conv <- Est$AdviceYear[Est$MP == 'SurplusProduction' & Est$Sim == 1 & Est$Converged]
  SPYears <- unique(c(Proj[1], Conv[1]))
  R <- expect_no_warning(ReplayMP(MSE, 2, Years = SPYears))
  expect_equal(R$Table$Year, SPYears)
  expect_equal(R$Table$Advice, R$Table$Recorded, tolerance = 1e-6)
  expect_named(R$Animations, c('Index', 'Biomass', 'Status', 'HCR', 'Catch'))

  expect_message(R <- ReplayMP(MSE, 'HoldC', Years = Proj[1:3]), 'only the')
  expect_named(R$Animations, c('Status', 'Catch'))
  expect_equal(R$Table$Advice, R$Table$Recorded)

  R <- expect_no_warning(ReplayMP(MSE, 'SPLate', Years = Proj[1:6]))
  expect_equal(R$Table$Fallback, Proj[1:6] < Proj[1] + 3)
  expect_equal(R$Table$Advice, R$Table$Recorded, tolerance = 1e-6)
  Now <- Filter(\(L) 'What' %in% names(L$data), R$Animations$Catch$layers)[[1]]$data
  Flagged <- unique(as.numeric(as.character(Now$Frame[Now$What == 'TAC (fit not used)'])))
  expect_equal(Flagged, Proj[1:3])
  expect_no_warning(for (y in Proj[c(1, 6)]) ggplot2::ggplot_build(ReplayPanels(R, y, 'Status')))

  R <- expect_no_warning(ReplayMP(MSE, 'IR3', Sim = 2))
  expect_equal(R$Table$Year, Proj[seq(1, length(Proj), by = 3)])
  Recorded <- PPD(MSE)[['IR3']][[2]][[1]]@Advice@TAC[, 1]
  Trail <- Filter(\(L) 'Series' %in% names(L$data), R$Animations$Catch$layers)[[1]]$data
  Trail <- Trail[Trail$Series == 'Past TACs' & as.character(Trail$Frame) == as.character(Proj[7]), ]
  expect_equal(Trail$Year, Proj[1:7])
  expect_equal(Trail$Value, unname(Recorded[as.character(Proj[1:7])]))
  expect_false('Fitted' %in% unlist(lapply(ReplayMP(MSE, 'SurplusProduction', Years = Proj[1:2])$Animations$Catch$layers,
                                           \(L) as.character(L$data$Series))))

  expect_error(ReplayMP(MSE, 'Nope'), 'MP')
  expect_error(ReplayMP(MSE, 1, Years = 1900), 'management years')
})

test_that(".TrimAdviceHistory keeps only earlier advice", {
  A <- Advice(TAC = array(1:3, c(3, 1), list(Year = c('2001', '2002', '2003'), Fleet = 'F1')))
  expect_equal(as.vector(MSEtool:::.TrimAdviceHistory(A, 2003)@TAC), 1:2)
  expect_null(MSEtool:::.TrimAdviceHistory(A, 2001)@TAC)
})

test_that("RecordMP() adds a custom MP's calculations to ReplayMP()", {
  skip_on_cran()
  skip_if_not_installed('gganimate')
  RatioMP <- function(Data, Target = 0.1) {
    Index  <- Data@Survey@Value[, 1]
    Years  <- Data@Years
    Recent <- utils::tail(seq_along(Index), 3)
    Status <- mean(Index[Recent], na.rm = TRUE)
    Mult   <- HockeyStickHCR(1, Est = Status, Ref = Target, ControlPointsIndex = c(0.2, 0.8))
    Trial  <- mean(utils::tail(rowSums(Data@Landings@Value, na.rm = TRUE), 3)) * Mult
    RecordMP(Values = list(Status = Status, Multiplier = Mult), TrialTAC = Trial,
             HCR = RecordHCR(Est = Status, Ref = Target, Value = Mult, ControlPointsIndex = c(0.2, 0.8),
                             xlab = 'Index / target', ylab = 'TAC multiplier'),
             Index = RecordIndex(Index, Years, Name = Data@Survey@Name[1], Status = Status,
                                 StatusYears = Years[Recent], IndexTarget = Target,
                                 ControlPointsIndex = c(0.2, 0.8)))
    Advice(TAC = ConstrainTAC(LastTAC(Data), Trial / LastTAC(Data), c(0.01, 0.2), c(0.01, 0.2), c(0, Inf)))
  }
  class(RatioMP) <- 'mp'

  # no effect outside ReplayMP()
  expect_null(RecordMP(Values = list(a = 1)))
  expect_null(RecordHCR(Est = 1, Value = 1))

  Hist <- Simulate(SingleStockOM, nSim = 1, silent = TRUE)
  MSE  <- Project(Hist, list(RatioMP = RatioMP), silent = TRUE)
  Proj <- Years(MSE@OM, 'Projection')
  R <- expect_no_warning(ReplayMP(MSE, 'RatioMP', Years = Proj[1:4]))
  expect_equal(R$Table$Advice, R$Table$Recorded, tolerance = 1e-8)
  expect_named(R$Table, c('Year', 'AdviceType', 'Advice', 'Recorded', 'Status', 'Multiplier', 'TrialTAC'))
  expect_named(R$Animations, c('Index', 'Status', 'HCR', 'Catch'))
  expect_equal(R$Animations$HCR$labels$x, 'Index / target')
  Pts <- Filter(\(L) all(c('x', 'y') %in% names(L$data)) && nrow(L$data) == 4, R$Animations$HCR$layers)[[1]]$data
  expect_equal(Pts$x, R$Table$Status / 0.1)
  expect_equal(Pts$y, R$Table$Multiplier)

  # invalid records are reported by ReplayMP() as failed replays
  BadMP <- function(Data) {
    RecordMP(HCR = list(x = 1))
    Advice(TAC = LastTAC(Data))
  }
  class(BadMP) <- 'mp'
  MSE2 <- Project(Hist, list(BadMP = BadMP), silent = TRUE)
  expect_error(suppressWarnings(ReplayMP(MSE2, 'BadMP', Years = Proj[1:2])), 'could not be replayed')
})

test_that("MPs stored before they called RecordMP() are recorded through .MPPlot()", {
  Hist <- Simulate(SingleStockOM, nSim = 1, silent = TRUE)
  D <- Hist@Data[[1]][[1]]
  Calc <- MSEtool:::.IndexMPCalc('Rate', D, NULL, 'auto', NULL, NULL, 2, TRUE, 0.3, 1, NULL, 1, 1, NULL,
                                 c(0, 0.5), c(0, 1), 1, c(0.01, 0.5), c(0.01, 0.5), NULL, 'Removals', NULL, 1)
  State <- MSEtool:::.MPReplayState
  State$Capture <- TRUE
  State$Record  <- NULL
  on.exit({ State$Capture <- FALSE; State$Record <- NULL })
  expect_null(MSEtool:::.MPPlot(TRUE, \() .PlotIndexMP(Calc, 'IndexRate', D)))
  expect_s3_class(State$Record$HCR, 'mprecord_hcr')
  expect_s3_class(State$Record$Index, 'mprecord_index')
  expect_equal(State$Record$TrialTAC, Calc$TrialTAC)
})

test_that("replay plots mark the end of the historical period and the MP start year", {
  B <- MSEtool:::.ReplayBoundaries(2026, 2030, 2027:2056)
  expect_equal(unname(B), c(2026.5, 2029.5))
  expect_equal(names(B), c('End of historical period', 'MP start year'))
  expect_length(MSEtool:::.ReplayBoundaries(2026, NULL, 2027:2056), 1)
  expect_length(MSEtool:::.ReplayBoundaries(2026, 2027, 2027:2056), 1)
  L <- MSEtool:::.ReplayBoundaryLayer(B)
  expect_length(L, 2)
  for (l in L) expect_s3_class(l$geom, 'GeomVline')
  expect_equal(vapply(L, \(l) l$aes_params$linetype, character(1)), c('solid', 'dashed'))
})

# two sexes in one complex named by both, as from ImportSS(), with 4 seasons, interim years, and a data lag
.ReplayTwoSexOM <- function() {
  om <- SingleStockOM
  om@nSim <- 2; om@pYear <- 6; om@Seasons <- 4
  Fe <- om@Stock[[1]]; Fe@Name <- 'Female'
  Ma <- Fe; Ma@Name <- 'Male'; Ma@SRR@SPFrom <- 'Female'
  om@Stock <- list(Female = Fe, Male = Ma)
  om@Fleet <- list(Female = om@Fleet[[1]], Male = om@Fleet[[1]])
  om@Complexes <- list('Female Male' = 1:2)
  om@Obs <- list('Female Male' = om@Obs[[1]])
  om@Imp <- list()
  TS <- Years(om, 'Historical')
  Season3 <- abs(TS - floor(TS) - 0.5) < 0.01
  om <- AddIndex(om, stats::setNames(ifelse(Season3, seq(1.5, 0.6, length.out = length(TS)), NA), TS),
                 Name = 'Annual', Selectivity = 'SBiomass', CV = 0.15)
  P1 <- floor(min(Years(om, 'Projection')))
  om@MPStartYear <- P1 + 2
  om@DataLag <- 1
  om@InterimAdvice <- data.frame(Year = P1:(P1 + 1), Type = 'TAC', Mean = 1500, EffType = NA)
  om
}

test_that("ReplayMP() replays a two-sex seasonal stock complex with interim years and a data lag", {
  skip_on_cran()
  skip_if_not_installed('gganimate')
  Hist <- Simulate(.ReplayTwoSexOM(), silent = TRUE)
  MPs  <- c('IndexRate', 'IndexTarget', 'SurplusProduction')
  MSE  <- suppressWarnings(Project(Hist, MPs, silent = TRUE))
  Cx   <- names(MSE@OM@Complexes)
  OM   <- MSE@OM
  expect_equal(MSEtool:::.ReplayStatusStocks(OM, c('Female', 'Male'), 'SB'), 'Female')
  expect_equal(MSEtool:::.ReplayStatusStocks(OM, c('Female', 'Male'), 'B'), c('Female', 'Male'))
  Annual <- TACs(MSE) |>
    dplyr::mutate(Year = floor(.data$Year + 1e-6)) |>
    dplyr::group_by(.data$MP, .data$Sim, .data$Year, .data$Fleet) |>
    dplyr::summarise(Value = mean(.data$Value), .groups = 'drop')

  for (mp in MPs) {
    R <- suppressWarnings(ReplayMP(MSE, mp, Sim = 1))
    expect_equal(R$Stock, Cx)
    expect_equal(R$Table$Advice, R$Table$Recorded, tolerance = 1e-8)
    expect_named(R$Animations, c('Index', if (mp == 'SurplusProduction') 'Biomass', 'Status', 'HCR', 'Catch'))
    Years <- R$Table$Year
    Last  <- as.character(max(Years))

    # past TACs: the annual TAC, not the sum over seasons
    Lines <- .LayerData(R$Animations$Catch, c('Series', 'Value', 'Frame'))
    Past  <- Lines[Lines$Series == 'Past TACs' & as.character(Lines$Frame) == Last, ]
    expect_equal(Past$Value[match(Years, Past$Year)], R$Table$Advice, tolerance = 1e-8)
    A <- Annual[Annual$MP == mp & Annual$Sim == 1, ]
    expect_equal(Past$Value[match(A$Year, Past$Year)], A$Value, tolerance = 1e-8)
    expect_equal(Past$Value[Past$Year < min(Years)], rep(1500, 2), tolerance = 1e-8)

    # operating model catch of both sexes, summed over seasons, before each decision
    Land <- Lines[Lines$Series == 'Landings', ]
    expect_gt(nrow(Land), 0)
    expect_true(all(Land$Year < as.numeric(as.character(Land$Frame))))
    Interim <- Land[as.character(Land$Frame) == Last & Land$Year %in% (min(Years) - 1:2), ]
    expect_equal(Interim$Value, rep(1500, 2), tolerance = 1e-3)

    # status for complete calendar years before each decision
    S <- .LayerData(R$Animations$Status, c('Year', 'Series', 'Value', 'Frame'))
    expect_setequal(unique(as.character(S$Series)), c('SB/SB0', 'B/B0'))
    expect_gt(nrow(S), 0)
    expect_true(all(S$Year < as.numeric(as.character(S$Frame))))
    expect_true(all(S$Year == round(S$Year)))
    OMS <- MSEtool:::.ReplayOMStatus(MSE, mp, 1, c('Female', 'Male'), 'SB')
    MSY <- MSEtool:::.ReplayOMRelative(MSE, mp, 1, 'Female', 'SB_SBMSY')
    Both <- merge(OMS, MSY, by = 'Year')
    expect_equal(Both$Value.x, Both$Value.y * attr(OMS, 'K'), tolerance = 1e-4)

    # operating model index ends at the last data year of each frame (DataLag = 1)
    OMI <- .LayerData(R$Animations$Index, c('Name', 'Year', 'Value', 'Frame'))
    Obs <- .LayerData(R$Animations$Index, 'Observed')
    LastObs <- tapply(Obs$Year, as.character(Obs$Frame), max)
    LastOM  <- tapply(OMI$Year, as.character(OMI$Frame), max)
    expect_equal(LastOM[names(LastObs)], LastObs, tolerance = 1e-3)
    expect_true(all(LastOM < as.numeric(names(LastOM)) - 1))

    for (f in ReplayPanels(R, Years[2])) expect_no_error(ggplot2::ggplot_build(f))
    # timing on calendar-year boundaries is labelled in calendar years
    Fig <- ReplayPlot(R, Years[2])
    expect_match(Fig$patches$annotation$subtitle, sprintf('^TAC for %d = ', Years[2]))
    expect_match(Fig$patches$annotation$caption, '^Simulation 1\\.')
    expect_no_error(suppressWarnings(ggplot2::ggsave(tempfile(fileext = '.png'), Fig, width = 10, height = 9, dpi = 40)))
  }
  skip_if_not_installed('gifski')
  expect_true(file.exists(ReplayAnimate(R, fps = 4, file = tempfile(fileext = '.gif'))))
})

test_that("ReplayMP() passes the MP the Data@Misc of the projection", {
  skip_on_cran()
  skip_if_not_installed('gganimate')
  om <- SingleStockOM
  om@nSim <- 2
  om@pYear <- 4
  Yr <- Years(om, 'Historical')
  om <- AddIndex(om, stats::setNames(seq(1.5, 0.6, length.out = length(Yr)), Yr), Name = 'Extra', Selectivity = 'Biomass')
  om@Data[[1]]@Misc$Key <- 7
  MiscMP <- function(Data)
    Advice(TAC = 100 + (Data@Misc$Key %||% 0) + 10 * isTRUE(Data@Misc$FirstAdvice) + Data@Misc$Sim)
  class(MiscMP) <- 'mp'
  MSE <- Project(Simulate(om, silent = TRUE), list(MiscMP = MiscMP), silent = TRUE)
  R <- expect_no_warning(suppressMessages(ReplayMP(MSE, 'MiscMP', Sim = 2)))
  expect_equal(R$Table$Advice, R$Table$Recorded)
  expect_equal(R$Table$Advice[1:2], c(119, 102))
})

.SecondaryAxis <- function(p, Aes = 'x') {
  Sc <- ggplot2::ggplot_build(p)$layout$panel_scales_x[[1]]
  if (Aes == 'y') Sc <- ggplot2::ggplot_build(p)$layout$panel_scales_y[[1]]
  inherits(Sc$secondary.axis, 'AxisSecondary')
}

test_that("RecordSpec() maps the HCR status level to specification units", {
  S <- RecordSpec('SB/SB0', Mult = 0.5, Names = c(NA, 'LRP', 'ThRP'))
  expect_s3_class(S, 'mprecord_spec')
  expect_equal(MSEtool:::.SpecFun(S)(c(0.6, 1)), c(0.3, 0.5))
  CP <- MSEtool:::.SpecControlPoints(S, c(0, 0.34, 0.6), c(0, 0, 1))
  expect_equal(CP$x, c(0.34, 0.6))
  expect_equal(CP$Spec, c(0.17, 0.3))
  expect_equal(CP$Name, c('LRP', 'ThRP'))
  expect_equal(MSEtool:::.SpecControlPoints(RecordSpec('B/K', Mult = 0.5), c(0, 0.5), c(0, 1))$Name, '')
  Sq <- RecordSpec('SB/SB0', Fun = \(x) sqrt(x))
  expect_equal(MSEtool:::.SpecFun(Sq)(c(0.25, 1)), c(0.5, 1))
  expect_true(MSEtool:::.SpecHasAxis(S, 'B / BMSY'))
  expect_false(MSEtool:::.SpecHasAxis(RecordSpec('Index / IndexTarget', Mult = 1), 'Index / IndexTarget'))
  expect_false(MSEtool:::.SpecHasAxis(NULL, 'B / BMSY'))

  expect_error(RecordSpec(Mult = -1), 'Mult')
  expect_error(RecordSpec(Mult = 1, Fun = sqrt), 'only one')
  expect_error(RecordSpec(Label = 1), 'Label')
  expect_error(MSEtool:::.ResolveHCRSpec(RecordSpec(Names = 'A'), 2, Label = 'B/K'), 'one name')
  expect_error(MSEtool:::.ResolveHCRSpec('x', 2, Label = 'B/K'), 'HCRSpec')
  expect_null(MSEtool:::.ResolveHCRSpec(NULL, 2))
  R <- MSEtool:::.ResolveHCRSpec(list(Label = 'SB/SB0'), 2, Label = 'B/K', Mult = 0.5)
  expect_equal(R[c('Label', 'Mult')], list(Label = 'SB/SB0', Mult = 0.5))
  Own <- MSEtool:::.ResolveHCRSpec(RecordSpec(Mult = 0.3), 2, Label = 'B/K', Mult = 0.5)
  expect_equal(Own$Mult, 0.3)
})

.TextLabels <- function(p)
  unlist(lapply(p$layers, \(L) if (inherits(L$geom, 'GeomText')) as.character(L$data$Label %||% L$data$Name)),
         use.names = FALSE)

test_that("HCR panels show specification units only when the MP records them", {
  Plain <- MSEtool:::.PlotHCRPanel(c(0, 0.5), c(0, 1), 'linear', 0.8, 1, xlab = 'B / BMSY', ylab = 'F / FMSY')
  expect_false(.SecondaryAxis(Plain))
  expect_length(Plain$layers, 6)
  expect_equal(Plain$layers[[5]]$data$Label, '(0.8, 1)')
  Spec <- MSEtool:::.PlotHCRPanel(c(0.34, 0.6), c(0, 1), 'linear', 0.8, 1, xlab = 'B / BMSY', ylab = 'F / FMSY',
                                  Spec = RecordSpec('SB/SB0', Mult = 0.5))
  expect_true(.SecondaryAxis(Spec))
  expect_length(Spec$layers, 6)
  Named <- MSEtool:::.PlotHCRPanel(c(0.34, 0.6), c(0, 1), 'linear', 0.8, 1, xlab = 'B / BMSY', ylab = 'F / FMSY',
                                   Spec = RecordSpec('SB/SB0', Mult = 0.5, Names = c('LRP', 'ThRP')))
  expect_true(all(c('LRP', 'ThRP') %in% .TextLabels(Named)))
  expect_no_error(ggplot2::ggplot_build(Named))
})

# the default seed gives sim 1 data the surplus production model cannot fit (Depletion on its bound)
.SPConvergedOM <- function() {
  om <- SingleStockOM
  om@Seed <- 1
  om
}

test_that("SurplusProduction() and IndexRate() record their specification units", {
  skip_on_cran()
  Hist <- Simulate(.SPConvergedOM(), nSim = 1, silent = TRUE)
  D <- Hist@Data[[1]][[1]]
  State <- MSEtool:::.MPReplayState
  State$Capture <- TRUE
  on.exit({ State$Capture <- FALSE; State$Record <- NULL })
  Rec <- function(MP, ...) {
    State$Record <- NULL
    MP(D, ...)
    State$Record
  }
  # Schaefer: B/K = 0.5 B/BMSY, so 0.6 B/BMSY is 0.3 K
  H <- Rec(SurplusProduction, HCRControlPointsBiomass = c(0.34, 0.6))$HCR
  expect_equal(H$Spec$Label, 'B/K')
  expect_equal(H$Spec$Mult, 0.5, tolerance = 1e-8)
  expect_null(H$Spec$Names)
  CP <- MSEtool:::.SpecControlPoints(H$Spec, H$ControlPointsIndex, H$ControlPointsRate)
  expect_equal(CP$Spec, c(0.17, 0.3), tolerance = 1e-8)
  # Shape 3: BMSY/K = 3^(1/(1 - 3))
  H <- Rec(SurplusProduction, Shape = 3, HCRSpec = RecordSpec('SB/SB0', Names = c('LRP', 'ThRP')))$HCR
  expect_equal(H$Spec$Mult, 3^(1 / (1 - 3)), tolerance = 1e-8)
  expect_equal(H$Spec$Label, 'SB/SB0')
  expect_equal(MSEtool:::.SpecFun(H$Spec)(0.6), 0.6 / sqrt(3), tolerance = 1e-8)
  expect_error(SurplusProduction(D, HCRSpec = RecordSpec(Names = 'ThRP')), 'one name')

  expect_null(Rec(IndexRate)$HCR$Spec)
  H <- Rec(IndexRate, HCRSpec = RecordSpec('SB/SB0', Mult = 0.4))$HCR
  expect_equal(H$Spec$Mult, 0.4)
  H <- Rec(IndexTarget, HCRSpec = list(Label = 'SB/SB0'))$HCR
  expect_equal(H$Spec$Mult, 1)
})

test_that("reference points and the operating model status on the HCR axis", {
  expect_error(MSEtool:::.ReplayCheckRefPoints(list(0.2)), 'RefPoints')
  expect_error(MSEtool:::.ReplayCheckRefPoints(list(LRP = c('SB/K' = 0.2))), 'RefPoints')
  expect_error(MSEtool:::.ReplayCheckRefPoints(list(LRP = c('SB/SB0' = -1))), 'RefPoints')
  expect_error(MSEtool:::.ReplayCheckRefPoints(list(LRP = 0.2)), 'RefPoints')
  expect_no_error(MSEtool:::.ReplayCheckRefPoints(list(LRP = c('SB / SB0' = 0.2))))

  OMS <- list(SB = structure(data.frame(Year = 1, Value = 1), K = 0.25))
  RP <- MSEtool:::.ReplayRefPoints(list(LRP = c('SB/SB0' = 0.2), TRP = c('SB/SBMSY' = 1),
                                        Lim = c('SB/SBMSY' = 0.5)), OMS)
  expect_equal(RP$Value, c(0.2, 0.25, 0.125))
  expect_equal(RP$Label, c('LRP (0.2 SB0)', 'TRP (SBMSY)', 'Lim (0.5 SBMSY)'))
  expect_warning(RP <- MSEtool:::.ReplayRefPoints(list(TRP = c('B/BMSY' = 1)), OMS), 'no MSY')
  expect_null(RP)

  expect_equal(MSEtool:::.SpecInverse(RecordSpec('SB/SB0', Mult = 0.5), 0.3), 0.6)
  expect_equal(MSEtool:::.SpecInverse(RecordSpec('SB/SB0', Fun = sqrt), 0.5), 0.25, tolerance = 1e-6)
  expect_equal(MSEtool:::.ReplayTrueBasis(list(xlab = 'B / BMSY')), 'B/BMSY')
  expect_equal(MSEtool:::.ReplayTrueBasis(list(xlab = 'Index / IndexTarget', Spec = RecordSpec('SB / SB0'))),
               'SB/SB0')
  expect_true(is.na(MSEtool:::.ReplayTrueBasis(list(xlab = 'Index / IndexTarget'))))
  expect_true(is.na(MSEtool:::.ReplayTrueBasis(list(xlab = 'Index / IndexTarget', Spec = RecordSpec('B/K')))))
})

test_that("ReplayMP() keeps the operating model status apart from the MP estimate", {
  skip_on_cran()
  skip_if_not_installed('gganimate')
  Hist <- Simulate(.SPConvergedOM(), nSim = 1, silent = TRUE)
  MSE  <- Project(Hist, list(SP = SurplusProduction,
                             SPSB0 = SetMPArgs(SurplusProduction, HCRControlPointsBiomass = c(0.1, 0.4) / 0.5,
                                               HCRSpec = RecordSpec('SB/SB0', Names = c('LRP', 'ThRP'))),
                             IR = SetMPArgs(IndexRate, HCRSpec = RecordSpec('SB/SB0', Mult = 0.4)),
                             IRPlain = IndexRate), silent = TRUE)
  Proj <- Years(MSE@OM, 'Projection')
  Yrs  <- Proj[1:3]
  OMPoints <- \(p) {
    D <- .LayerData(p, c('x', 'y', 'What', 'Frame'))
    D[D$What == 'Operating model status', ]
  }

  # Status: the operating model depletion only, with the reference points
  R <- expect_no_warning(ReplayMP(MSE, 'SP', Years = Yrs,
                                  RefPoints = list(LRP = c('SB/SB0' = 0.2), TRP = c('SB/SBMSY' = 1))))
  expect_named(R$Animations, c('Index', 'Biomass', 'Status', 'HCR', 'Catch'))
  Lines <- .LayerData(R$Animations$Status, c('Year', 'Value', 'Series', 'Frame'))
  expect_setequal(unique(as.character(Lines$Series)), c('SB/SB0', 'B/B0'))
  expect_equal(R$Animations$Status$labels$y, 'Depletion')
  K  <- attr(MSEtool:::.ReplayOMStatus(MSE, 'SP', 1, R$Stock, 'SB'), 'K')
  RP <- .LayerData(R$Animations$Status, c('Value', 'Label'))
  expect_equal(RP$Value, c(0.2, K))
  expect_equal(RP$Label, c('LRP (0.2 SB0)', 'TRP (SBMSY)'))
  expect_true(.SecondaryAxis(ReplayPanels(R, Yrs[3], 'Status'), 'y'))
  expect_false(.SecondaryAxis(ReplayPanels(ReplayMP(MSE, 'SP', Years = Yrs[1], StatusAxis = NULL),
                                           Yrs[1], 'Status'), 'y'))

  # Biomass: the estimate, with a right axis in B/K
  expect_true(.SecondaryAxis(ReplayPanels(R, Yrs[3], 'Biomass'), 'y'))

  # HCR: the operating model B/BMSY of the year of the estimate, on the curve
  OM <- OMPoints(R$Animations$HCR)
  BB <- MSEtool:::.ReplayOMRelative(MSE, 'SP', 1, R$Stock, 'B_BMSY')
  expect_equal(OM$x, BB$Value[match(Yrs, BB$Year)], tolerance = 1e-8)
  expect_true(all(OM$y >= 0 & OM$y <= 1))
  expect_true(.SecondaryAxis(ReplayPanels(R, Yrs[3], 'HCR')))
  expect_no_error(ggplot2::ggsave(tempfile(fileext = '.png'), ReplayPlot(R, Yrs[3]), width = 12, height = 9, dpi = 40))

  # named control points on the HCR plot only
  R <- expect_no_warning(ReplayMP(MSE, 'SPSB0', Years = Yrs))
  expect_true(all(c('LRP', 'ThRP') %in% .TextLabels(ReplayPanels(R, Yrs[3], 'HCR'))))
  expect_length(.TextLabels(R$Animations$Status), 0)

  # index MP in SB/SB0 units: the operating model SB/SB0 of the last data year through the inverse mapping
  R <- expect_no_warning(ReplayMP(MSE, 'IR', Years = Yrs, Status = 'SB'))
  expect_equal(R$Animations$Status$labels$y, 'SB/SB0')
  expect_false('Biomass' %in% names(R$Animations))
  OM <- OMPoints(R$Animations$HCR)
  SB <- MSEtool:::.ReplayOMRelative(MSE, 'IR', 1, R$Stock, 'SB_SB0')
  expect_equal(OM$x, SB$Value[match(R$Timing$LastData, SB$Year)] / 0.4, tolerance = 1e-8)
  expect_equal(OM$y, vapply(OM$x, \(x) HockeyStickHCR(1, Est = x, Ref = 1, ControlPointsIndex = c(0, 0.5)),
                            numeric(1)), tolerance = 1e-8)

  # no mapping: no top axis and no operating model point
  R <- expect_no_warning(ReplayMP(MSE, 'IRPlain', Years = Yrs, Status = NULL))
  expect_named(R$Animations, c('Index', 'HCR', 'Catch'))
  expect_true(all(vapply(R$HCRSpec, is.null, logical(1))))
  expect_length(R$Animations$HCR$layers, 5)
  HCR <- ReplayPanels(R, Yrs[2], 'HCR')
  expect_false(.SecondaryAxis(HCR))
  expect_length(.TextLabels(HCR), 0)

  expect_error(ReplayMP(MSE, 'SP', StatusAxis = 'SBMSY'), 'StatusAxis')
  expect_error(ReplayMP(MSE, 'SP', Status = c('SB', 'SB')), 'Status')
  expect_error(ReplayMP(MSE, 'SP', RefPoints = list(LRP = 0.2)), 'RefPoints')
})
