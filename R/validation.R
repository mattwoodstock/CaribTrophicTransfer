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
  if (is.null(idx)) {
    message("No 'indices.csv' data found; skipping fitting index selection.")
    return(NULL)
  }
  if (!nrow(idx)) {
    message("'indices.csv' has no rows; skipping fitting index selection.")
    return(NULL)
  }
  .require_cols(idx, c("year", "group", "value", "cv", "role"), "indices.csv")
  if (any(is.na(idx$role) | trimws(idx$role) == "")) {
    stop("Missing 'role' in 'indices.csv'. Add explicit 'role' values ('fit', 'validate', 'anchor', or 'trend') in 'indices.csv'.")
  }
  if (any(is.na(idx$cv) | !is.finite(idx$cv) | idx$cv <= 0)) {
    stop("Missing or non-positive 'cv' in 'indices.csv'. Add positive 'cv' values in 'indices.csv'.")
  }
  min_cv <- .require_setting(proj$settings, "index_min_cv")
  hy <- proj$settings$holdout_from_year
  if (!is.null(hy) && !is.na(hy)) idx$role[idx$year >= hy] <- "validate"
  idx$cv <- pmax(idx$cv, min_cv)
  idx[idx$role == "fit" & idx$year %in% proj$hist_years, , drop = FALSE]
}

.validate_indices <- function(proj) {
  idx <- proj$indices
  if (is.null(idx)) {
    message("No 'indices.csv' data found; skipping validation index selection.")
    return(NULL)
  }
  if (!nrow(idx)) {
    message("'indices.csv' has no rows; skipping validation index selection.")
    return(NULL)
  }
  .require_cols(idx, c("year", "group", "value", "cv", "role"), "indices.csv")
  if (any(is.na(idx$role) | trimws(idx$role) == "")) {
    stop("Missing 'role' in 'indices.csv'. Add explicit 'role' values ('fit', 'validate', 'anchor', or 'trend') in 'indices.csv'.")
  }
  if (any(is.na(idx$cv) | !is.finite(idx$cv) | idx$cv <= 0)) {
    stop("Missing or non-positive 'cv' in 'indices.csv'. Add positive 'cv' values in 'indices.csv'.")
  }
  min_cv <- .require_setting(proj$settings, "index_min_cv")
  hy <- proj$settings$holdout_from_year
  if (!is.null(hy) && !is.na(hy)) idx$role[idx$year >= hy] <- "validate"
  idx$cv <- pmax(idx$cv, min_cv)
  idx[idx$role == "validate" & idx$year %in% proj$hist_years, , drop = FALSE]
}

# NLL of every prior draw for a given set of index rows (lognormal, analytic q)
.index_nll_rows <- function(B, idx, min_cv) {
  if (is.null(idx) || !nrow(idx)) return(matrix(0, dim(B)[1], 0))
  .require_cols(idx, c("index", "group", "year", "value", "cv", "hyperstability", "creep", "type"), "indices.csv")
  names_i <- unique(idx$index)
  nll <- matrix(0, dim(B)[1], length(names_i), dimnames = list(NULL, names_i))
  for (nm in names_i) {
    x <- idx[idx$index == nm, ]
    grp <- strsplit(x$group[1], ";")[[1]]
    if (any(is.na(x$cv) | !is.finite(x$cv))) {
      stop("Missing 'cv' in 'indices.csv' for index '", nm, "'. Add explicit 'cv' values in 'indices.csv'.")
    }
    sig <- sqrt(log(1 + pmax(x$cv, min_cv)^2)); wv <- 1 / sig^2
    Bs <- if (length(grp) > 1) {
      a <- B[, as.character(x$year), grp, drop = FALSE]; apply(a, c(1, 2), sum)
    } else matrix(B[, as.character(x$year), grp], nrow = dim(B)[1])
    # observation model: I_t = q (1 + creep)^(t - t0) B_t^beta  (hyperstability beta < 1;
    # catchability creep for fishery-dependent CPUE; Harley et al. 2001, Maunder & Punt 2004)
    if (is.na(x$hyperstability[1]) || !is.finite(x$hyperstability[1])) {
      stop("Missing 'hyperstability' in 'indices.csv' for index '", nm, "'. Add a numeric 'hyperstability' value in 'indices.csv'.")
    }
    if (is.na(x$creep[1]) || !is.finite(x$creep[1])) {
      stop("Missing 'creep' in 'indices.csv' for index '", nm, "'. Add a numeric 'creep' value in 'indices.csv'.")
    }
    beta <- x$hyperstability[1]
    creep <- x$creep[1]
    lcreep <- log(1 + creep) * (x$year - min(x$year))
    lr <- sweep(-beta * log(pmax(Bs, 1e-12)), 2, log(x$value) - lcreep, "+")
    absolute <- identical(tolower(x$type[1]), "absolute")
    if (absolute) {
      # absolute biomass index (t): q is detectability / availability with a lognormal prior
      .require_cols(x, c("q_prior", "q_cv"), "indices.csv", paste0("absolute index '", nm, "'"))
      if (is.na(x$q_prior[1]) || !is.finite(x$q_prior[1]) || x$q_prior[1] <= 0) {
        stop("Missing or non-positive 'q_prior' in 'indices.csv' for absolute index '", nm, "'. Add positive 'q_prior' in 'indices.csv'.")
      }
      if (is.na(x$q_cv[1]) || !is.finite(x$q_cv[1]) || x$q_cv[1] < 0) {
        stop("Missing or negative 'q_cv' in 'indices.csv' for absolute index '", nm, "'. Add non-negative 'q_cv' in 'indices.csv'.")
      }
      q0 <- x$q_prior[1]
      sq <- sqrt(log(1 + x$q_cv[1]^2))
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
  .require_cols(bm, c("group", "metric", "value_lb", "sir_cv"), "benchmarks.csv")
  bm_model_lb <- if (is.null(groups)) as.numeric(bm$value_lb) else .benchmark_model_lb(bm, groups)
  nll <- matrix(0, nrow(MM_ref), nrow(bm), dimnames = list(NULL, paste(bm$group, bm$metric, sep = "_")))
  for (j in seq_len(nrow(bm))) {
    grp <- strsplit(bm$group[j], ";")[[1]]
    if (is.na(bm$sir_cv[j]) || !is.finite(bm$sir_cv[j]) || bm$sir_cv[j] <= 0) {
      stop("Missing or non-positive 'sir_cv' in 'benchmarks.csv' for row ", j,
           " (group='", bm$group[j], "', metric='", bm$metric[j], "'). Add positive 'sir_cv' in 'benchmarks.csv'.")
    }
    pred <- t_to_lb(rowSums(MM_ref[, grp, drop = FALSE]))
    sig <- sqrt(log(1 + bm$sir_cv[j]^2))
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
    sa <- .require_setting(st, "anchor_misfit_sd", "required when survey anchor indices are present")
    if (!is.finite(sa) || sa <= 0) {
      stop("Invalid 'anchor_misfit_sd' in 'settings.csv'. Set 'anchor_misfit_sd' > 0 in 'settings.csv'.")
    }
    an <- 0.5 * (pmin(abs(s1$anchor_misfit), 20) / sa)^2; an[!is.finite(an)] <- 0.5 * (20 / sa)^2
    tot <- tot + rowSums(an)
  }
  if (!is.null(s1$rec_nll)) { rn <- s1$rec_nll; rn[!is.finite(rn)] <- 1e6; tot <- tot + rowSums(rn) }
  tot
}

.sir_bm <- function(proj) {
  bm <- proj$benchmarks
  if (is.null(bm)) {
    message("No 'benchmarks.csv' data found; skipping SIR benchmark selection.")
    return(NULL)
  }
  .require_cols(bm, "use_in_sir", "benchmarks.csv")
  bm[as.logical(bm$use_in_sir) %in% TRUE, , drop = FALSE]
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
  .require_cols(idx_val, c("index", "group", "year", "value", "cv", "hyperstability", "creep", "type"), "indices.csv")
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
    if (is.na(v$hyperstability[1]) || !is.finite(v$hyperstability[1])) {
      stop("Missing 'hyperstability' in 'indices.csv' for validation index '", nm, "'. Add a numeric 'hyperstability' value in 'indices.csv'.")
    }
    if (is.na(v$creep[1]) || !is.finite(v$creep[1])) {
      stop("Missing 'creep' in 'indices.csv' for validation index '", nm, "'. Add a numeric 'creep' value in 'indices.csv'.")
    }
    beta <- v$hyperstability[1]
    creep <- v$creep[1]
    y0 <- min(c(v$year, if (!is.null(f)) f$year))
    cf <- function(yrs) (1 + creep)^(yrs - y0)
    Bv <- sweep(Bsum(v$year)^beta, 2, cf(v$year), "*")
    sig_v <- sqrt(log(1 + pmax(v$cv, st$index_min_cv)^2))
    absolute <- identical(tolower(v$type[1]), "absolute")
    if (absolute) {
      # absolute survey (e.g., NCRMP biomass, t): predicted = q x B, q ~ lognormal(q_prior, q_cv), plus survey error
      .require_cols(v, c("q_prior", "q_cv"), "indices.csv", paste0("absolute validation index '", nm, "'"))
      if (is.na(v$q_prior[1]) || !is.finite(v$q_prior[1]) || v$q_prior[1] <= 0) {
        stop("Missing or non-positive 'q_prior' in 'indices.csv' for absolute index '", nm, "'. Add positive 'q_prior' in 'indices.csv'.")
      }
      if (is.na(v$q_cv[1]) || !is.finite(v$q_cv[1]) || v$q_cv[1] < 0) {
        stop("Missing or negative 'q_cv' in 'indices.csv' for absolute index '", nm, "'. Add non-negative 'q_cv' in 'indices.csv'.")
      }
      q0 <- v$q_prior[1]; sq <- sqrt(log(1 + v$q_cv[1]^2))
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
  if (is.null(bm)) {
    message("No 'benchmarks.csv' data found; skipping leave-one-benchmark-out validation.")
    return(NULL)
  }
  if (!nrow(bm)) {
    message("No SIR benchmarks (use_in_sir=TRUE) in 'benchmarks.csv'; skipping leave-one-benchmark-out validation.")
    return(NULL)
  }
  .require_cols(bm, c("group", "metric", "value_lb"), "benchmarks.csv")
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
  if (is.null(idx) || !nrow(idx)) {
    message("No fitting index observations available; skipping retrospective data peels.")
    ty <- NA_integer_
  } else {
    ty <- max(idx$year)
  }
  do.call(rbind, lapply(peels, function(pk) {
    ii <- if (is.na(ty)) NULL else idx[idx$year <= ty - pk, ]
    n <- .total_nll(res, ii, bm); w <- exp(-(n - min(n))); w <- w / sum(w)
    est <- vapply(grp, function(gi) .wquantile(s1$MMSY_ref[, gi], w, 0.5), numeric(1))
    data.frame(peel_years = pk, terminal_index_year = if (is.na(ty)) NA_integer_ else ty - pk,
               group = grp, rel_change_MMSY = est / base - 1, row.names = NULL)
  }))
}
