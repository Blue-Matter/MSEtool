# Absolute relative error (%) of the OM against the assessment, by year (and
# stock or fleet). With OM simulation ranges (`Lower`, `Upper`), the error
# where the simulations differ is the distance of the assessment value outside
# the range (0 inside it). OM rows with `Generated = TRUE` have no error.
.CompareMare <- function(df, assess_name, scale_tol = 0.01) {
  group_vars <- intersect(c('Year', 'Stock', 'Fleet'), colnames(df))
  scale_vars <- setdiff(group_vars, 'Year')

  HasRange <- all(c('Lower', 'Upper') %in% colnames(df))
  Range <- if (HasRange) {
    df |>
      dplyr::filter(.data$Model == 'OM') |>
      dplyr::select(dplyr::all_of(c(group_vars, 'Lower', 'Upper')))
  }
  Gen <- if ('Generated' %in% colnames(df)) {
    df |>
      dplyr::filter(.data$Model == 'OM') |>
      dplyr::select(dplyr::all_of(c(group_vars, 'Generated')))
  }
  HasTol <- 'Tolerance' %in% colnames(df)
  Tol <- if (HasTol) {
    df |>
      dplyr::filter(.data$Model == assess_name) |>
      dplyr::select(dplyr::all_of(c(group_vars, 'Tolerance')))
  }

  wide <- df |>
    dplyr::select(-dplyr::any_of(c('Lower', 'Upper', 'Generated', 'Tolerance'))) |>
    tidyr::pivot_wider(names_from = 'Model', values_from = 'Value')
  if (HasRange)
    wide <- dplyr::left_join(wide, Range, by = group_vars)
  wide$Tolerance <- 0
  if (HasTol) {
    wide$Tolerance <- dplyr::left_join(wide[group_vars], Tol, by = group_vars)$Tolerance
    wide$Tolerance[is.na(wide$Tolerance)] <- 0
  }
  wide$Generated <- FALSE
  if (!is.null(Gen))
    wide$Generated <- dplyr::left_join(wide[group_vars], Gen, by = group_vars)$Generated %in% TRUE

  .MaxAbs <- function(x) if (all(is.na(x))) NA_real_ else max(abs(x), na.rm = TRUE)

  if (length(scale_vars)) {
    wide <- wide |>
      dplyr::group_by(dplyr::across(dplyr::all_of(scale_vars))) |>
      dplyr::mutate(.scale = .MaxAbs(.data[[assess_name]])) |>
      dplyr::ungroup()
  } else {
    wide$.scale <- .MaxAbs(wide[[assess_name]])
  }

  MARE <- wide |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
    dplyr::summarise(
      MARE = dplyr::if_else(
        .data$Generated | abs(.data[[assess_name]]) < scale_tol * .data[['.scale']],
        NA_real_,
        .CompareAbsError(.data[['OM']], .data[[assess_name]],
                         if (HasRange) .data$Lower else NA_real_,
                         if (HasRange) .data$Upper else NA_real_,
                         .data$Tolerance) * 100
      ),
      .groups = 'drop'
    )

  list(df = df, MARE = MARE)
}

# relative error of `OM` against `Ref`; where the simulations differ
# (Upper > Lower), the distance of `Ref` outside [Lower, Upper]; 0 within
# the absolute `Tolerance` of `Ref` (e.g. rounding of reported values)
.CompareAbsError <- function(OM, Ref, Lower, Upper, Tolerance = 0) {
  Lower <- rep_len(Lower, length(OM))
  Upper <- rep_len(Upper, length(OM))
  Varies <- !is.na(Lower) & !is.na(Upper) & (Upper - Lower) > 1e-6 * pmax(abs(Upper), 1e-12)
  Dist <- ifelse(Varies, pmax(0, Lower - Ref, Ref - Upper), abs(OM - Ref))
  Within <- !is.na(Dist) & Dist <= rep_len(Tolerance, length(Dist))
  ifelse(Within, 0, Dist / abs(Ref))
}

# historical time steps whose recruitment deviations the OM generated, for the named stocks (NULL = all)
.CompareGenSteps <- function(Hist, Stocks = NULL) {
  HY <- Years(Hist@OM, 'H')
  Keep <- vapply(Hist@OM@Stock, \(x) is.null(Stocks) || x@Name %in% Stocks, logical(1))
  Gen <- lapply(Hist@OM@Stock[Keep], \(x) x@SRR@Misc$RecDevHistNA)
  Gen <- Filter(\(g) length(g) == length(HY), Gen)
  if (!length(Gen))
    return(numeric(0))
  HY[Reduce(`|`, Gen)]
}

# OM values set by generated recruitment deviations: 'In' recruitment in those
# time steps, 'After' totals from the first of them on, 'None'
.CompareGenFlag <- function(Hist, Year, Stocks = NULL, Type = c('After', 'In', 'None')) {
  Type <- match.arg(Type)
  Gen <- .CompareGenSteps(Hist, Stocks)
  if (Type == 'None' || !length(Gen))
    return(rep(FALSE, length(Year)))
  if (Type == 'In')
    return(round(Year, 6) %in% round(Gen, 6))
  Year >= min(Gen) - 1e-6
}

# numbers-at-age cells in cohorts recruited with generated deviations (incl. the plus group once one enters it)
.CompareGenCohort <- function(Hist, Year, Class, Stock) {
  HY <- Years(Hist@OM, 'H')
  Gen <- round(HY, 6) %in% round(.CompareGenSteps(Hist, Stock), 6)
  if (!any(Gen))
    return(rep(FALSE, length(Year)))
  Ages <- Hist@OM@Stock[[match(Stock, vapply(Hist@OM@Stock, \(x) x@Name, character(1)))]]@Ages
  Classes <- as.numeric(Ages@Classes %||% seq(Ages@MinAge, Ages@MaxAge))
  i <- match(round(as.numeric(Class), 6), round(Classes, 6)) - 1
  Birth <- match(round(Year, 6), round(HY, 6)) - i
  Born <- !is.na(Birth) & Birth >= 1
  Out <- Born & Gen[pmax(Birth, 1)]
  if (isTRUE(Ages@PlusGroup))
    Out <- Out | (Born & i == length(Classes) - 1 & Birth >= min(which(Gen)))
  Out
}

# ribbon of the OM simulation range (5th-95th percentiles), drawn under the lines
.CompareSimRibbon <- function(df) {
  if (!all(c('Lower', 'Upper') %in% names(df)))
    return(NULL)
  ggplot2::geom_ribbon(
    data = df[df$Model == 'OM' & !is.na(df$Lower), , drop = FALSE],
    ggplot2::aes(x = .data$Year, ymin = .data$Lower, ymax = .data$Upper, fill = .data$Model),
    inherit.aes = FALSE, alpha = 0.25, colour = NA, show.legend = FALSE
  )
}

.CompareSimRibbonCaption <- function(df) {
  if (!all(c('Lower', 'Upper') %in% names(df)))
    return(NULL)
  'Shaded: 5th-95th percentiles of the OM simulations. Line: the compared simulation.'
}

.CompareWrapDims <- function(n) {
  ncol <- ceiling(sqrt(n))
  nrow <- ceiling(n / ncol)
  list(nrow = nrow, ncol = ncol)
}

.CompareAutoDims <- function(dims) {
  list(width  = 3.5 + dims$ncol * 2.5,
       height = 2   + dims$nrow * 2)
}

.CompareSave <- function(plot, dir, filename, width, height, dims = list(nrow = 1L, ncol = 1L)) {
  if (is.null(width) || is.null(height)) {
    auto <- .CompareAutoDims(dims)
    if (is.null(width))  width  <- auto$width
    if (is.null(height)) height <- auto$height
  }
  ggplot2::ggsave(file.path(dir, filename), plot, width = width, height = height, create.dir = TRUE)
  invisible(NULL)
}


.ComparePrintPlot <- function(Out, name, title, plot = FALSE, thresh = 1,
                               save_plots = FALSE, figdir = NULL,
                               width = NULL, height = NULL) {
  if (is.null(Out[[name]]))
    return(Out)

  re <- Out[[name]]$MARE |>
    dplyr::mutate(MARE = abs(.data$MARE)) |>
    dplyr::filter(.data$MARE > thresh)

  exMARE <- nrow(re) > 0

  if (exMARE)
    cli::cli_alert_warning('{.val {name}:} Some Absolute Relative Error > {thresh}%')

  dims <- list(nrow = 1L, ncol = 1L)

  if (exMARE || plot || save_plots) {
    has_fleet <- 'Fleet' %in% names(Out[[name]]$df)
    has_stock <- !has_fleet && 'Stock' %in% names(Out[[name]]$df)

    p <- ggplot2::ggplot(Out[[name]]$df,
                         ggplot2::aes(x = .data$Year, y = .data$Value, color = .data$Model,
                                     linetype = .data$Model, shape = .data$Model)) +
      .CompareSimRibbon(Out[[name]]$df) +
      ggplot2::geom_line(na.rm = TRUE) +
      ggplot2::geom_point(na.rm = TRUE) +
      ggplot2::labs(x = 'Year', y = name, title = title,
                    caption = .CompareSimRibbonCaption(Out[[name]]$df)) +
      ggplot2::expand_limits(y = 0) +
      ggplot2::theme_bw()

    facetVar <- if (has_fleet) 'Fleet' else if (has_stock) 'Stock' else NULL
    if (!is.null(facetVar)) {
      dims <- .CompareWrapDims(length(unique(Out[[name]]$df[[facetVar]])))
      p <- p + ggplot2::facet_wrap(facetVar, scales = 'free_y', nrow = dims$nrow, ncol = dims$ncol)
    }

    if (plot || exMARE) print(p)

    if (save_plots)
      .CompareSave(p, figdir, paste0(name, '.png'), width, height, dims)

    Out[[name]]$plot <- p
  }

  if (!exMARE)
    cli::cli_alert('{.val {name}:} All Absolute Relative Error < {thresh}%')

  Out
}
