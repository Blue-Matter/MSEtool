# Synthetic assessment outputs for the import tests: an annual age-structured
# population with a plus group, written in the JJM report and frasam fit formats

.Logistic <- function(x, x50, x95) 1 / (1 + exp(-log(19) * (x - x50) / (x95 - x50)))

# numbers, F and catch at age; recruits of year y come from the spawning output
# of year y - RecAge; ProcSD adds lognormal process error to survivors
.SynthPop <- function(Ages, Years, SRR, nFleet = 1, RecAge = Ages[1], SpawnTimeFrac = 0,
                      W = 0.9 * (1 - exp(-0.4 * (Ages + 0.5)))^3,
                      Mat = .Logistic(Ages, 2, 3.5), M = 0.4, ProcSD = 0, Seed = 1) {
  set.seed(Seed)
  nAge <- length(Ages)
  nYear <- length(Years)
  dn <- list(Age = Ages, Year = Years)
  Apical <- 0.05 + 0.5 * sin(seq(0, pi, length.out = nYear))^2
  Sel <- purrr::map(seq_len(nFleet), \(f) .Logistic(Ages, 1 + f, 2 + 1.5 * f))
  FAA <- simplify2array(purrr::map(seq_len(nFleet), \(f) outer(Sel[[f]], Apical / f)))
  dimnames(FAA) <- c(dn, list(Fleet = seq_len(nFleet)))
  MAA <- matrix(M, nAge, nYear, dimnames = dn)
  Z <- MAA + apply(FAA, 1:2, sum)

  RecDev <- exp(stats::rnorm(nYear, -0.02, 0.2))
  NAA <- matrix(0, nAge, nYear, dimnames = dn)
  NAA[, 1] <- 1000 * exp(-M * (seq_len(nAge) - 1)) * exp(stats::rnorm(nAge, 0, 0.2))
  NAA[nAge, 1] <- NAA[nAge, 1] / (1 - exp(-M))
  Spawn <- \(y) sum(NAA[, y] * exp(-Z[, y] * SpawnTimeFrac) * W * Mat)
  for (y in seq_len(nYear)) {
    if (y > 1) {
      Surv <- NAA[, y - 1] * exp(-Z[, y - 1]) * exp(stats::rnorm(nAge, 0, ProcSD))
      NAA[-1, y] <- Surv[-nAge]
      NAA[nAge, y] <- NAA[nAge, y] + Surv[nAge]
    }
    SpYear <- y - RecAge
    if (SpYear >= 1)
      NAA[1, y] <- SRR(Spawn(SpYear)) * RecDev[y]
  }
  SSB <- vapply(seq_len(nYear), Spawn, numeric(1))
  CAA <- sweep(FAA, 1:2, NAA * (1 - exp(-Z)) / Z, '*')
  list(Ages = Ages, Years = Years, NAA = NAA, FAA = FAA, MAA = MAA, W = W, Mat = Mat,
       CAA = CAA, SSB = SSB, Z = Z)
}

.WriteTable <- function(con, name, m) {
  writeLines(paste0('$', name), con)
  if (is.null(dim(m))) m <- matrix(m, 1)
  utils::write.table(signif(m, 10), con, row.names = FALSE, col.names = FALSE)
}

# synthetic JJM report (Beverton-Holt, two fleets, one biomass index); the path
.WriteSynthJJM <- function(file = file.path(tempdir(), 'synth_1_R.rep')) {
  alpha <- 400
  beta <- 0.5
  P <- .SynthPop(Ages = 1:8, Years = 1981:2020, nFleet = 2, RecAge = 1, SpawnTimeFrac = 0.4,
                 SRR = \(S) alpha * S / (1 + beta * S), Seed = 11)
  Y <- P$Years
  WFleet <- P$W * 1.05
  Sel <- .Logistic(P$Ages, 2.5, 4)
  Index <- 0.2 * colSums(P$NAA * Sel * P$W) * exp(stats::rnorm(length(Y), 0, 0.15))
  S <- seq(0, 1.5 * max(P$SSB), length.out = 20)

  con <- file(file, 'w')
  on.exit(close(con))
  .WriteTable(con, 'Yr', Y)
  .WriteTable(con, 'M', t(P$MAA))
  .WriteTable(con, 'N', cbind(Y, t(P$NAA)))
  .WriteTable(con, 'SSB', cbind(Y, P$SSB, 0.1 * P$SSB, 0.8 * P$SSB, 1.2 * P$SSB))
  .WriteTable(con, 'Stock_Rec', cbind(Y[-1], P$SSB[-length(Y)], P$NAA[1, -1], P$NAA[1, -1]))
  .WriteTable(con, 'stock_Rec_Curve_1', cbind(S, alpha * S / (1 + beta * S)))
  .WriteTable(con, 'SR_Curve_fit__in_styr_endyr_1', range(Y[-1]))
  writeLines(c('$Fshry_names', 'Trawl', 'Purse_seine', '', '$Index_names', 'Acoustic'), con)
  for (f in 1:2) {
    .WriteTable(con, paste0('F_age_', f), cbind(Y, t(P$FAA[, , f])))
    .WriteTable(con, paste0('C_fsh_', f), cbind(Y, t(P$CAA[, , f])))
    .WriteTable(con, paste0('wt_fsh_', f), cbind(Y, matrix(WFleet, length(Y), length(WFleet), byrow = TRUE)))
    .WriteTable(con, paste0('Obs_catch_', f), colSums(P$CAA[, , f] * WFleet))
  }
  .WriteTable(con, 'Obs_Survey_1', cbind(Y, Index, Index, 0.2 * Index))
  .WriteTable(con, 'sel_ind_1', cbind(1, Y, matrix(Sel, length(Y), length(Sel), byrow = TRUE)))
  .WriteTable(con, 'Q_power_Survey_1', c(0.2, 1, 1, 1.2))
  .WriteTable(con, 'wt_a_pop', P$W)
  .WriteTable(con, 'mature_a', P$Mat)
  file
}

# synthetic frasam fit (ages 0-6+, spawning at the start of the year, process
# error in numbers); SR 'BH' or 'Mesnil'
.SynthFRASAMFit <- function(SR = 'BH', Seed = 21) {
  scale <- 1000
  scaleN <- 1000
  gamma <- 10
  Pars <- if (SR == 'BH') c(a = 0.02, b = 0.02) else c(a = 1 / 150, b = 150)
  Rec <- if (SR == 'BH') {
    \(S) scaleN * Pars[['a']] * (S / scale) / (1 + Pars[['b']] * S / scale)
  } else {
    \(S) {
      S <- S / scale
      b <- Pars[['b']]
      scaleN * Pars[['a']] / 2 * (S + sqrt(b^2 + gamma^2 / 4) - sqrt((S - b)^2 + gamma^2 / 4))
    }
  }
  Ages <- 0:6
  W <- 1000 * 0.9 * (1 - exp(-0.5 * (Ages + 0.5)))^3
  P <- .SynthPop(Ages = Ages, Years = 1971:2020, SRR = Rec, RecAge = 0, W = W,
                 Mat = c(0, .Logistic(Ages[-1], 1.5, 3)), ProcSD = 0.05, Seed = Seed)
  Y <- P$Years
  dn <- list(as.character(Ages), as.character(Y))
  AgeYear <- \(m) `dimnames<-`(as.data.frame(m), dn)
  WAA <- matrix(W, length(Ages), length(Y))
  MAA <- matrix(P$Mat, length(Ages), length(Y))
  FAA <- P$FAA[, , 1]
  CAA <- P$CAA[, , 1]
  Noise <- \() exp(stats::rnorm(length(Y), 0, 0.2))
  Index <- rbind(0.001 * P$NAA[1, ] * Noise(),
                 0.002 * P$SSB * Noise(),
                 0.003 * colSums(P$NAA[Ages >= 1, ] * FAA[Ages >= 1, ] / colMeans(FAA[Ages >= 1, ]) *
                                   WAA[Ages >= 1, ]) * Noise())
  Index[3, 1:5] <- NA

  Fit <- list(naa = AgeYear(P$NAA), faa = AgeYear(FAA), caa = AgeYear(CAA),
              ssb = AgeYear(P$NAA * WAA * MAA), SR = SR, sigma = c(0.3, 0.25, 0.2), b = c(1, 1, 1),
              par_list = list(rec_loga = log(Pars[['a']]), rec_logb = log(Pars[['b']])),
              input = list(dat = list(M = AgeYear(P$MAA), waa = AgeYear(WAA), maa = AgeYear(MAA),
                                      waa.catch = AgeYear(WAA), caa = AgeYear(CAA), index = Index),
                           scale = scale, scale_number = scaleN, plus.group = TRUE,
                           abund = c('N', 'SSB', 'Bf'), min.age = c(0, 0, 1), max.age = c(0, 6, 6),
                           catch_prop = array(1, c(length(Ages), length(Y), 4)), sel.def = 'mean',
                           gamma = gamma))
  class(Fit) <- 'sam'
  Fit
}

# list of synthetic frasam fits saved to an .rds file; the path
.WriteSynthFRASAM <- function(file = file.path(tempdir(), 'synth_frasam.rds')) {
  saveRDS(list(BH = .SynthFRASAMFit('BH'), Mesnil = .SynthFRASAMFit('Mesnil')), file)
  file
}
