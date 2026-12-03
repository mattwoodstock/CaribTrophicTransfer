# ==============================================================================
# Out-of-sample validation
# ==============================================================================
# Data can be held out of calibration in three ways:
#   1. index rows with `role = "validate"` in indices.csv (e.g., NCRMP survey
#      biomass held entirely out of the fit);
#   2. all index observations from `settings$holdout_from_year` onward
#      (temporal hold-out / forecast skill);
#   3. benchmarks with `use_in_sir = FALSE` (or leave-one-benchmark-out).
# The SIR uses only the fitting data. Because the prior draws (Stage 1) are
# retained, alternative hold-out designs are evaluated by re-weighting the
# same draws, without new simulations.
# ==============================================================================

.fit_indices <- function(proj) {
  idx <- proj$indices
  if (is.null(idx) || !nrow(idx)) return(NULL)
  if (!"role" %in% names(idx)) idx$role <- "fit"
  idx$role[is.na(idx$role) | idx$role == ""] <- "fit"
  hy <- proj$settings$holdout_from_year
  if (!is.null(hy) && !is.na(hy)) idx$role[idx$year >= hy] <- "validate"
  idx <- .fill_col(idx, "cv", proj$settings$index_min_cv)
  idx[idx$role == "fit" & idx$year %in% proj$hist_years, , drop = FALSE]
}

.validate_indices <- function(proj) {
  idx <- proj$indices
  if (is.null(idx) || !nrow(idx)) return(NULL)
  if (!"role" %in% names(idx)) idx$role <- "fit"
  idx$role[is.na(idx$role) | idx$role == ""] <- "fit"
  hy <- proj$settings$holdout_from_year
  if (!is.null(hy) && !is.na(hy)) idx$role[idx$year >= hy] <- "validate"
  idx <- .fill_col(idx, "cv", proj$settings$index_min_cv)
  idx[idx$role == "validate" & idx$year %in% proj$hist_years, , drop = FALSE]
}

# NLL of every prior draw for a given set of index rows (lognormal, analytic q)
.index_nll_rows <- function(B, idx, min_cv) {
  if (is.null(idx) || !nrow(idx)) return(matrix(0, dim(B)[1], 0))
  names_i <- unique(idx$index)
  nll <- matrix(0, dim(B)[1], length(names_i), dimnames = list(NULL, names_i))
  for (nm in names_i) {
    x <- idx[idx$index == nm, ]
    grp <- strsplit(x$group[1], ";")[[1]]
    sig <- sqrt(log(1 + pmax(x$cv, min_cv)^2)); wv <- 1 / sig^2
    Bs <- matrix(B[, as.character(x$year), grp, drop = FALSE], nrow = dim(B)[1])
    Bs <- if (length(grp) > 1) {
      a <- B[, as.character(x$year), grp, drop = FALSE]; apply(a, c(1, 2), sum)
    } else matrix(B[, as.character(x$year), grp], nrow = dim(B)[1])
    # observation model: I_t = q (1 + creep)^(t - t0) B_t^beta  (hyperstability beta < 1;
    # catchability creep for fishery-dependent CPUE; Harley et al. 2001, Maunder & Punt 2004)
    beta <- if ("hyperstability" %in% names(x) && is.finite(x$hyperstability[1])) x$hyperstability[1] else 1
    creep <- if ("creep" %in% names(x) && is.finite(x$creep[1])) x$creep[1] else 0
    lcreep <- log(1 + creep) * (x$year - min(x$year))
    lr <- sweep(-beta * log(pmax(Bs, 1e-12)), 2, log(x$value) - lcreep, "+")
    absolute <- "type" %in% names(x) && identical(tolower(x$type[1]), "absolute")
    if (absolute) {
      # absolute biomass index (t): q is detectability / availability with a lognormal prior
      q0 <- if ("q_prior" %in% names(x) && is.finite(x$q_prior[1])) x$q_prior[1] else 1
      sq <- sqrt(log(1 + (if ("q_cv" %in% names(x) && is.finite(x$q_cv[1])) x$q_cv[1] else 0.5)^2))
      wq <- 1 / sq^2
      lq <- (as.vector(lr %*% wv) + wq * log(q0)) / (sum(wv) + wq)
      nll[, nm] <- sum(log(sig)) + 0.5 * rowSums(sweep((lr - lq)^2, 2, wv, "*")) + 0.5 * wq * (lq - log(q0))^2
    } else {
      lq <- as.vector(lr %*% wv) / sum(wv)
      nll[, nm] <- sum(log(sig)) + 0.5 * rowSums(sweep((lr - lq)^2, 2, wv, "*"))
    }
  }
  nll
}

.bench_nll_rows <- function(MM_ref, bm, groups = NULL) {
  if (is.null(bm) || !nrow(bm)) return(matrix(0, nrow(MM_ref), 0))
  bm_model_lb <- if (is.null(groups)) as.numeric(bm$value_lb) else .benchmark_model_lb(bm, groups)
  nll <- matrix(0, nrow(MM_ref), nrow(bm), dimnames = list(NULL, paste(bm$group, bm$metric, sep = "_")))
  for (j in seq_len(nrow(bm))) {
    grp <- strsplit(bm$group[j], ";")[[1]]
    pred <- t_to_lb(rowSums(MM_ref[, grp, drop = FALSE]))
    sig <- sqrt(log(1 + ifelse(is.na(bm$sir_cv[j]), 0.5, bm$sir_cv[j])^2))
    nll[, j] <- log(sig) + 0.5 * ((log(bm_model_lb[j]) - log(pred)) / sig)^2
  }
  nll
}

# total NLL used by SIR for arbitrary index / benchmark sets (feasibility included)
# survey components computed during Stage 1 (real data): residual anchoring misfit and
# survey-trend marginal likelihood of the recruitment deviations
.survey_nll <- function(s1, st) {
  tot <- rep(0, nrow(s1$MMSY_ref))
  if (!is.null(s1$anchor_misfit)) {
    sa <- st$anchor_misfit_sd; if (is.null(sa) || is.na(sa)) sa <- 0.1
    an <- 0.5 * (pmin(abs(s1$anchor_misfit), 20) / sa)^2; an[!is.finite(an)] <- 0.5 * (20 / sa)^2
    tot <- tot + rowSums(an)
  }
  if (!is.null(s1$rec_nll)) { rn <- s1$rec_nll; rn[!is.finite(rn)] <- 1e6; tot <- tot + rowSums(rn) }
  tot
}

.total_nll <- function(res, idx, bm, survey = TRUE) {
  s1 <- res$stage1
  n_draws <- nrow(s1$MMSY_ref)
  tot <- rep(0, n_draws)
  
  if (!is.null(idx) && length(idx) > 0 && !is.null(s1$catch_nll)) {
    cn <- s1$catch_nll[, idx, drop = FALSE]
    if (ncol(cn) > 0) tot <- tot + rowSums(cn)
  }
  
  if (isTRUE(survey) && !is.null(s1$survey_nll) && ncol(s1$survey_nll) > 0) {
    tot <- tot + rowSums(s1$survey_nll)
  }
  
  if (!is.null(s1$prior_nll) && ncol(s1$prior_nll) > 0) {
    tot <- tot + rowSums(s1$prior_nll)
  }
  
  nb <- .bench_nll_rows(s1$MMSY_ref, bm, res$proj$groups)
  if (!is.null(nb) && ncol(nb) > 0) {
    tot <- tot + rowSums(nb)
  }
  
  tot
}

.sir_bm <- function(proj) {
  bm <- proj$benchmarks
  if (is.null(bm) || !"use_in_sir" %in% names(bm)) return(NULL)
  bm[as.logical(bm$use_in_sir) %in% TRUE, , drop = FALSE]
}

#' Out-of-sample validation of held-out indices
#'
#' For every held-out series (role `validate` or years >= `holdout_from_year`),
#' the posterior predictive distribution of each observation is built from the
#' SIR-weighted prior draws:
#' * if the series also has fitting years, catchability q is estimated per draw
#'   from those years and predictions are q B_t with lognormal observation error;
#' * if the whole series is held out, the comparison is scale-free: predicted
#'   and observed log-anomalies (value / series geometric mean).
#' Metrics: coverage of 50% / 90% predictive intervals, RMSE of log values,
#' mean absolute scaled error vs a naive persistence/mean forecast (MASE < 1 =
#' better than naive), and correlation of anomalies.
#' @param res `ttm_results` (Stage-1 draws retained)
#' @param idx_fit fitting index rows (default from project)
#' @param idx_val held-out rows (default from project)
#' @param bm benchmarks used in fitting (default project SIR benchmarks)
#' @export
validate_out_of_sample <- function(res, idx_fit = .fit_indices(res$proj), idx_val = .validate_indices(res$proj),
                                   bm = .sir_bm(res$proj)) {
  if (is.null(idx_val) || !nrow(idx_val)) stop("No held-out index observations (set role = 'validate' or settings$holdout_from_year)")
  s1 <- res$stage1; st <- res$proj$settings
  nll <- .total_nll(res, idx_fit, bm)
  w <- exp(-(nll - min(nll))); w <- w / sum(w)
  draw <- sample(seq_along(w), 2000, replace = TRUE, prob = w)
  rows <- list(); obs_rows <- list()
  for (nm in unique(idx_val$index)) {
    v <- idx_val[idx_val$index == nm, ]
    f <- if (!is.null(idx_fit)) idx_fit[idx_fit$index == nm, ] else NULL
    grp <- strsplit(v$group[1], ";")[[1]]
    Bsum <- function(yrs) {
      a <- s1$B[draw, as.character(yrs), grp, drop = FALSE]
      matrix(apply(a, c(1, 2), sum), nrow = length(draw))
    }
    beta <- if ("hyperstability" %in% names(v) && is.finite(v$hyperstability[1])) v$hyperstability[1] else 1
    creep <- if ("creep" %in% names(v) && is.finite(v$creep[1])) v$creep[1] else 0
    y0 <- min(c(v$year, if (!is.null(f)) f$year))
    cf <- function(yrs) (1 + creep)^(yrs - y0)
    Bv <- sweep(Bsum(v$year)^beta, 2, cf(v$year), "*")
    sig_v <- sqrt(log(1 + pmax(v$cv, st$index_min_cv)^2))
    absolute <- "type" %in% names(v) && identical(tolower(v$type[1]), "absolute")
    if (absolute) {
      # absolute survey (e.g., NCRMP biomass, t): predicted = q x B, q ~ lognormal(q_prior, q_cv), plus survey error
      q0 <- if (is.finite(v$q_prior[1])) v$q_prior[1] else 1; sq <- sqrt(log(1 + (if (is.finite(v$q_cv[1])) v$q_cv[1] else 0.5)^2))
      qd <- q0 * exp(stats::rnorm(nrow(Bv), -sq^2 / 2, sq))
      pred <- sweep(Bv, 1, qd, "*") * exp(matrix(stats::rnorm(length(Bv), 0, rep(sig_v, each = nrow(Bv))), nrow = nrow(Bv)))
      obs <- v$value; naive <- rep(NA_real_, nrow(v))
      mode <- "absolute survey biomass (held-out year)"
    } else if (!is.null(f) && nrow(f) >= 2) {
      Bf <- sweep(Bsum(f$year)^beta, 2, cf(f$year), "*"); sig_f <- sqrt(log(1 + pmax(f$cv, st$index_min_cv)^2))
      lq <- as.vector(sweep(-log(Bf), 2, log(f$value), "+") %*% (1 / sig_f^2)) / sum(1 / sig_f^2)
      pred <- exp(lq) * Bv * exp(matrix(stats::rnorm(length(Bv), 0, rep(sig_v, each = nrow(Bv))), nrow = nrow(Bv)))
      naive <- rep(utils::tail(f$value[order(f$year)], 1), nrow(v))
      mode <- "forecast (q from fitting years)"
      obs <- v$value
    } else {
      gm <- exp(rowMeans(log(Bv)))
      pred <- (Bv / gm) * exp(matrix(stats::rnorm(length(Bv), 0, rep(sig_v, each = nrow(Bv))), nrow = nrow(Bv)))
      obs <- v$value / exp(mean(log(v$value)))
      naive <- rep(1, nrow(v))
      mode <- "scale-free anomalies (whole series held out)"
    }
    q <- apply(pred, 2, stats::quantile, c(0.05, 0.25, 0.5, 0.75, 0.95))
    err_m <- abs(log(obs) - log(q[3, ])); err_n <- abs(log(obs) - log(naive))
    rows[[nm]] <- data.frame(index = nm, group = v$group[1], mode = mode, n_obs = nrow(v),
                             coverage50 = mean(obs >= q[2, ] & obs <= q[4, ]),
                             coverage90 = mean(obs >= q[1, ] & obs <= q[5, ]),
                             rmse_log = sqrt(mean((log(obs) - log(q[3, ]))^2)),
                             MASE_vs_naive = if (all(is.na(err_n))) NA else mean(err_m) / max(mean(err_n), 1e-9),
                             cor_anomaly = if (nrow(v) > 2) stats::cor(log(obs), log(q[3, ])) else NA)
    obs_rows[[nm]] <- data.frame(index = nm, year = v$year, observed = obs, pred_p05 = q[1, ], pred_p50 = q[3, ],
                                 pred_p95 = q[5, ])
  }
  list(summary = do.call(rbind, rows), observations = do.call(rbind, obs_rows),
       ess_fit = 1 / sum(w^2))
}

#' Leave-one-benchmark-out cross-validation
#'
#' For each SIR benchmark (e.g., SEDAR OFL), refits the SIR weights without it
#' and reports where the held-out benchmark falls in the predictive
#' distribution of that group's MMSY (PIT; 0.05-0.95 = inside the 90%
#' interval) and the ratio of the predicted median to the benchmark.
#' @param res `ttm_results`
#' @export
loo_benchmarks <- function(res) {
  bm <- .sir_bm(res$proj)
  if (is.null(bm) || !nrow(bm)) stop("No SIR benchmarks")
  idx <- .fit_indices(res$proj); s1 <- res$stage1
  do.call(rbind, lapply(seq_len(nrow(bm)), function(j) {
    nll <- .total_nll(res, idx, bm[-j, , drop = FALSE])
    w <- exp(-(nll - min(nll))); w <- w / sum(w)
    grp <- strsplit(bm$group[j], ";")[[1]]
    pred <- t_to_lb(rowSums(s1$MMSY_ref[, grp, drop = FALSE]))
    q <- .wquantile(pred, w, c(0.05, 0.5, 0.95))
    data.frame(held_out = paste(bm$group[j], bm$metric[j]), benchmark_lb = bm$value_lb[j],
               pred_p05 = q[1], pred_p50 = q[2], pred_p95 = q[3],
               PIT = sum(w[pred <= bm$value_lb[j]]), inside90 = bm$value_lb[j] >= q[1] & bm$value_lb[j] <= q[3],
               ratio_pred_to_benchmark = q[2] / bm$value_lb[j], ess = 1 / sum(w^2))
  }))
}

#' Retrospective (data-peel) stability of MMSY estimates
#'
#' Re-weights the prior draws using index data truncated at successively
#' earlier terminal years and reports the relative change of posterior median
#' MMSY by group (a Mohn's-rho analogue for reference points).
#' @param res `ttm_results`
#' @param peels number of years removed in each peel
#' @export
retrospective_peel <- function(res, peels = c(3, 6, 9)) {
  idx <- .fit_indices(res$proj); bm <- .sir_bm(res$proj); s1 <- res$stage1
  g <- res$proj$groups; grp <- intersect(focus_groups(res$proj), g$group[g$harvest_allowed])
  base_w <- { n <- .total_nll(res, idx, bm); w <- exp(-(n - min(n))); w / sum(w) }
  base <- vapply(grp, function(gi) .wquantile(s1$MMSY_ref[, gi], base_w, 0.5), numeric(1))
  ty <- if (is.null(idx)) NA else max(idx$year)
  do.call(rbind, lapply(peels, function(pk) {
    ii <- if (is.null(idx)) NULL else idx[idx$year <= ty - pk, ]
    n <- .total_nll(res, ii, bm); w <- exp(-(n - min(n))); w <- w / sum(w)
    est <- vapply(grp, function(gi) .wquantile(s1$MMSY_ref[, gi], w, 0.5), numeric(1))
    data.frame(peel_years = pk, terminal_index_year = ty - pk, group = grp, rel_change_MMSY = est / base - 1,
               row.names = NULL)
  }))
}
