#' Fit statistical properties of historical stock targeting
#'
#' Estimates the covariance of log-targeting deviations from historical
#' targeting weights stored in `OM@StockTargeting@Targeting`, as produced
#' by [StandardizeEffort()].
#'
#' For each simulation, fleet, and year, the fleet-level log-effort is the
#' geometric mean of log-targeting weights over **active stocks at that time
#' step** (those with positive targeting weight):
#'
#' \deqn{
#'   \log \hat{E}_{f,t} = \frac{1}{|\mathcal{A}_{f,t}|}
#'     \sum_{s \in \mathcal{A}_{f,t}} \log T_{s,f,t}, \quad
#'   \mathcal{A}_{f,t} = \{s : T_{s,f,t} > 0\}
#' }
#'
#' Stock targeting deviations are the multiplicative departures from this
#' fleet mean:
#'
#' \deqn{
#'   \tilde{w}_{s,f,t} = \log T_{s,f,t} - \log \hat{E}_{f,t}
#' }
#'
#' The stationary covariance \eqn{\Sigma_f} is estimated from
#' \eqn{\tilde{w}_{s,f,t}} across historical years for stocks that are
#' consistently active (positive targeting in strictly more than
#' `active_thresh` proportion of years). Element \eqn{(\Sigma_f)_{s,s'}}
#' captures the co-variation in log-targeting deviations between stocks
#' \eqn{s} and \eqn{s'} for fleet \eqn{f}.
#'
#' Missing (`NULL` or `NA`) values of `@Mean` and `@Covariance` are fitted, and
#' values from an earlier fit are fitted again when the targeting weights have
#' changed. Values set by the user are kept; set them to `NA` to fit them. `OM`
#' is returned unchanged if `nStock == 1`.
#'
#' @param OM An operating model object ([om-class]) with a populated
#'   `@StockTargeting@Targeting` array of dimension
#'   `[nSim, nStock, nFleet, nYearHist]`, as produced by
#'   [StandardizeEffort()].
#' @param tol `numeric(1)`. Not currently used.
#' @param active_thresh `numeric(1)`. Minimum proportion of historical years
#'   with positive targeting weight for a stock-fleet combination to be
#'   included in covariance estimation (strictly greater than this value).
#'   Default `0.1`.
#'
#' @return The input `OM` object with the following slots populated:
#'   - `@StockTargeting@Mean`: temporal mean of log-targeting deviations,
#'     exponentiated to the natural scale. Array of dimension
#'     `[nSim, nStock, nFleet]`. Exactly 1 for inactive stocks.
#'   - `@StockTargeting@Covariance`: stationary covariance matrix of
#'     log-targeting deviations, array of dimension
#'     `[nSim, nStock, nStock, nFleet]`. Rows and columns for inactive stocks
#'     are zero.
#'
#' @seealso [StandardizeEffort()], [GenerateStockTargeting()]
#' @export
#' @seealso openMSE Technical Manual: [Stock Targeting](https://docs.openmse.com/tech-stock-targeting.html)
FitStockTargeting <- function(OM, tol = 1e-6, active_thresh = 0.1) {

  if (nStock(OM) == 1)
    return(OM)

  ST     <- .AlignStockTargeting(OM)
  Record <- ST@Misc$Standardized
  Hist   <- ST@Targeting[, , , seq_along(Years(OM, 'H')), drop = FALSE]
  Key    <- .TargetingKey(Hist)
  if (identical(Key, Record$Key) && !anyNA(ST@Mean) && !anyNA(ST@Covariance))
    return(OM)

  # values fitted to earlier weights are fitted again; values set by the user are kept
  ST@Mean[, , .FittedTargeting(ST, 'Mean')]               <- NA
  ST@Covariance[, , , .FittedTargeting(ST, 'Covariance')] <- NA

  ToFit <- which(apply(is.na(ST@Mean), 3, any) | apply(is.na(ST@Covariance), 4, any))
  Fit   <- .FitTargetingWeights(Hist, ToFit, active_thresh)

  for (sl in c('Mean', 'Covariance')) {
    Values <- slot(ST, sl)
    nd     <- length(dim(Values))
    User   <- apply(!is.na(Values), nd, any)
    Values[is.na(Values)] <- Fit[[sl]][is.na(Values)]
    slot(ST, sl) <- Values
    Values[slice.index(Values, nd) %in% which(User)] <- NA
    Record[[sl]] <- Values
  }
  Record$Key <- Key

  ST@Misc$Standardized <- Record
  OM@StockTargeting    <- ReduceDims(ST)
  OM
}

# mean and covariance of the log targeting weights `Targ` [Sim, Stock, Fleet, Year]
# for `fleets`; NA for the other fleets
.FitTargetingWeights <- function(Targ, fleets, active_thresh = 0.1) {
  DN          <- dimnames(Targ)
  nSim        <- dim(Targ)[1]
  n_stock     <- dim(Targ)[2]
  nYear       <- dim(Targ)[4]
  stock_names <- DN$Stock
  fleet_names <- DN$Fleet
  HistYears   <- DN$Year

  mu_arr  <- array(NA_real_, dim(Targ)[1:3], DN[1:3])
  cov_arr <- array(NA_real_, c(nSim, n_stock, n_stock, length(fleet_names)),
                   list(Sim = DN$Sim, Stock_i = stock_names, Stock_j = stock_names, Fleet = fleet_names))

  for (sim in seq_len(nSim)) {
    for (fl in fleets) {
      targ_mat <- t(Targ[sim, , fl, ])  # [nYear x nStock]
      
      # Active stocks for covariance estimation:
      # positive targeting in strictly more than active_thresh proportion of years.
      prop_active <- colMeans(targ_mat > 0, na.rm = TRUE)
      active_idx  <- which(prop_active > active_thresh)
      
      if (length(active_idx) == 0) {
        mu_arr[sim, , fl]    <- 1
        cov_arr[sim, , , fl] <- matrix(0, n_stock, n_stock)
        next
      }
      
      # Log-targeting for active stocks: [nYear x nActiveStock]
      # NA where targeting is zero (inactive at that time step)
      log_targ <- matrix(NA_real_, nrow = nYear, ncol = length(active_idx),
                         dimnames = list(Year  = HistYears,
                                         Stock = stock_names[active_idx]))
      
      for (j in seq_along(active_idx)) {
        x <- targ_mat[, active_idx[j]]
        x[x <= 0] <- NA_real_
        log_targ[, j] <- log(x)
      }
      
      # Fleet-level log-effort: geometric mean of log-targeting over active
      # stocks at each time step. 
      log_E_f_t <- rowMeans(log_targ, na.rm = TRUE)
      
      # Log-deviations: log(delta_{s,f,t}) = log(T_{s,f,t}) - log(E_{f,t})
      # Sum to zero over active stocks at each time step by construction
      dev_mat <- sweep(log_targ, 1, log_E_f_t, FUN = "-")
      
      # Temporal mean of log-deviations 
      mu_active <- colMeans(dev_mat, na.rm = TRUE)
      
      # Covariance across time
      complete_rows <- stats::complete.cases(dev_mat)
      if (sum(complete_rows) < 2) {
        cli::cli_alert_warning(
          "Insufficient data for Fleet {.val {fleet_names[fl]}}, \\
          simulation {sim}. Using zero covariance (targeting held at its mean)."
        )
        Sigma_active <- matrix(0, length(active_idx), length(active_idx))
      } else {
        Sigma_active <- stats::cov(dev_mat[complete_rows, , drop = FALSE])
      }
      
      mu_full <- rep(0, n_stock)
      mu_full[active_idx] <- mu_active
      
      Sigma_full <- matrix(0, n_stock, n_stock)
      Sigma_full[active_idx, active_idx] <- Sigma_active
      
      mu_arr[sim, , fl]    <- exp(mu_full)
      cov_arr[sim, , , fl] <- Sigma_full
    }
  }
  
  list(Mean = mu_arr, Covariance = cov_arr)
}
