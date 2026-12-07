# ==============================================================================
# Monte Carlo driver and Sampling-Importance-Resampling (SIR)
# ==============================================================================

.metrics <- c("B", "K", "K0", "BMSY", "PB", "P", "P0", "MMSY", "MMSY0", "C", "F", "fopen", "ghost", "nursery")

#' Run the TTM over Monte Carlo draws and scenarios
#'
#' Each draw samples one parameter set ([draw_parameters()]) that is shared by
#' all scenarios, so scenario contrasts are paired. The run has three stages:
#' (1) the Baseline is simulated for every prior draw; (2) optional SIR
#' conditions the draws on indices, benchmarks and catch feasibility using the
#' (scenario-independent) historical period; (3) the remaining scenarios are
#' simulated only for the draws retained, which makes large prior samples
#' affordable. The deterministic (mean-parameter) run is stored as
#' `deterministic`.
#'
#' @param proj validated `ttm_project`
#' @param n_draws number of Monte Carlo draws (default `settings$n_draws`)
#' @param scenarios character vector of scenarios (default all)
#' @param sir logical; condition draws on indices (default TRUE if
#'   `indices.csv` exists and `settings$sir_resample > 0`)
#' @param verbose print progress
#' @return a `ttm_results` object
#' @export
run_ttm <- function(proj, n_draws = proj$settings$n_draws, scenarios = scenario_names(proj),
                    sir = NULL, verbose = TRUE) {
  st <- proj$settings
  .require_setting(st, "seed")
  .require_setting(st, "n_draws")
  if (is.null(n_draws) || length(n_draws) != 1L || !is.finite(n_draws) || n_draws < 1L) {
    stop("Missing or invalid 'n_draws' in run_ttm() and 'settings.csv'. Set a positive integer 'n_draws' in 'settings.csv' or pass 'n_draws' to run_ttm().")
  }
  n_draws <- as.integer(n_draws)
  set.seed(st$seed)
  years <- proj$years; g <- proj$groups
  drvs <- lapply(scenarios, function(s) build_drivers(proj, s)); names(drvs) <- scenarios
  per_draw <- has_driver_uncertainty(proj)
  if (verbose && per_draw) message("Driver uncertainty (covariate sd / disturbance intensity_cv): drivers rebuilt per draw")
  ny <- length(years); ng <- nrow(g)
  gnames <- if (length(proj$gear_names)) proj$gear_names else "none"
  alloc <- function(n) {
    res <- lapply(scenarios, function(s) {
      l <- lapply(.metrics, function(m) array(NA_real_, c(n, ny, ng), dimnames = list(NULL, years, g$group)))
      names(l) <- .metrics
      l$Cg <- array(NA_real_, c(n, ny, length(gnames), ng), dimnames = list(NULL, years, gnames, g$group))
      l$P1 <- array(NA_real_, c(n, ny, nrow(proj$habitats)), dimnames = list(NULL, years, proj$habitats$habitat))
      l$Q <- l$P1
      l$Eff <- array(NA_real_, c(n, ny, length(gnames)), dimnames = list(NULL, years, gnames))
      l
    })
    names(res) <- scenarios
    res
  }
  # ---- adaptive importance sampling set-up ------------------------------------
  if (is.null(sir)) {
    .require_setting(st, "sir_resample", "required when 'sir' argument is not explicitly passed to run_ttm()")
    .require_setting(st, "sir_catch_feasibility", "required when 'sir' argument is not explicitly passed to run_ttm()")
    sir <- (!is.null(proj$indices) || !is.null(proj$benchmarks) ||
              isTRUE(st$sir_catch_feasibility)) && isTRUE(st$sir_resample > 0)
  }
  rounds <- if (sir) {
    .require_setting(st, "sir_adaptive_rounds", "required when SIR calibration is enabled")
    as.integer(st$sir_adaptive_rounds)
  } else {
    0L
  }
  if (!is.finite(rounds) || rounds < 0L) {
    stop("Invalid 'sir_adaptive_rounds' in 'settings.csv'. Set 'sir_adaptive_rounds' to an integer >= 0 in 'settings.csv'.")
  }
  aspec <- .anchor_spec(proj)
  pv_groups <- g$group[g$partition_cv > 0 & g$partition_method != "fixed_biomass" & g$group %in% focus_groups(proj) &
                         !g$group %in% aspec$group]
  if (verbose && !is.null(aspec)) message("Survey-anchored partitioning for: ", paste(aspec$group, collapse = ", "))
  s_pr <- sqrt(log(1 + g[pv_groups, "partition_cv"]^2))
  prior_mu <- log(g[pv_groups, "partition_value"]) - s_pr^2 / 2
  proposals <- list(list(mu = prior_mu, sd = s_pr, n = n_draws))
  N <- n_draws * (rounds + 1L)
  TL <- matrix(NA_real_, N, ng, dimnames = list(NULL, g$group))
  bfrac <- TL; shortfall <- TL
  seeds <- vector("list", N)   # RNG state per draw: parameters are regenerated in Stage 3
  part_vals <- matrix(NA_real_, N, length(pv_groups), dimnames = list(NULL, pv_groups))
  part_all <- matrix(NA_real_, N, ng, dimnames = list(NULL, g$group))   # partition used in each draw (incl. anchored)
  rec_all <- vector("list", N)   # recruitment deviations used in each draw (conditioned on survey trends)
  .require_setting(st, "rec_condition")
  tspec <- if (isTRUE(st$rec_condition %in% c(TRUE, "TRUE", 1))) .trend_spec(proj) else NULL
  if (verbose && !is.null(tspec)) message("Recruitment deviations conditioned on survey trends for: ",
                                          paste(unique(vapply(tspec, function(z) z$group[1], "")), collapse = ", "))
  # deterministic run
  par0 <- draw_parameters(proj, stochastic = FALSE)
  det <- lapply(scenarios, function(s) {
    base <- simulate_ttm(proj, par0, drvs[["Baseline"]])
    if (s == "Baseline") base else simulate_ttm(proj, par0, drvs[[s]], q = base$q)
  }); names(det) <- scenarios
  qs <- vector("list", N)
  # Stage 1: Baseline for every draw (prior round + adaptive rounds). Only what
  # SIR and prior summaries need is kept for all draws (memory-light).
  .require_setting(st, "hist_end")
  .require_setting(st, "ref_years")
  ref_y <- as.character(seq(st$hist_end - st$ref_years + 1, st$hist_end))
  stage1 <- list(B = array(NA_real_, c(N, ny, ng), dimnames = list(NULL, years, g$group)))
  for (m in c("MMSY", "MMSY0", "K", "K0", "B", "C", "P")) stage1[[paste0(m, "_ref")]] <- TL
  log_mix <- function(x) {   # log density of the mixture of proposals used so far (log scale)
    lx <- log(x)
    comp <- vapply(proposals, function(pp) rowSums(stats::dnorm(lx, rep(pp$mu, each = nrow(lx)),
                                                                rep(pp$sd, each = nrow(lx)), log = TRUE)), numeric(nrow(lx)))
    comp <- matrix(comp, nrow = nrow(lx))
    nr <- vapply(proposals, function(pp) pp$n, numeric(1)); lw <- log(nr / sum(nr))
    apply(sweep(comp, 2, lw, "+"), 1, function(z) { mz <- max(z); mz + log(sum(exp(z - mz))) })
  }
  log_prior <- function(x) rowSums(stats::dnorm(log(x), rep(prior_mu, each = nrow(x)), rep(s_pr, each = nrow(x)), log = TRUE))
  d <- 0L
  cores <- as.integer(.require_setting(st, "cores"))
  if (!is.finite(cores) || cores < 1L) {
    stop("Invalid 'cores' in 'settings.csv'. Set 'cores' to an integer >= 1 in 'settings.csv'.")
  }
  if (.Platform$OS.type == "windows") cores <- 1L
  old_kind <- RNGkind()[1]; RNGkind("L'Ecuyer-CMRG"); set.seed(st$seed)
  stream <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(RNGkind(old_kind), add = TRUE)
  for (rd in 0:rounds) {
    pp <- proposals[[rd + 1L]]
    if (verbose) message(if (rd == 0) "Stage 1: Baseline, " else sprintf("Stage 1 (adaptive round %d): ", rd),
                         n_draws, " draws", if (cores > 1) sprintf(" on %d cores", cores) else "")
    # reproducible per-draw RNG streams (independent of the number of cores)
    idx_d <- d + seq_len(n_draws)
    for (dd in idx_d) { seeds[[dd]] <- stream; stream <- parallel::nextRNGStream(stream) }
    one_draw <- function(dd) {
      assign(".Random.seed", seeds[[dd]], envir = .GlobalEnv)
      par <- .draw_par(proj, aspec, tspec, pv_groups,
                       if (rd > 0 && length(pv_groups)) function() exp(stats::rnorm(length(pv_groups), pp$mu, pp$sd)) else NULL)
      rec_nll <- attr(par, "rec_nll")
      base <- simulate_ttm(proj, par, .drv_for(proj, drvs, "Baseline", par, per_draw))
      list(pv_part = par$partition_value[pv_groups], pv_all = par$partition_value, q = base$q, B = base$B,
           rec_dev = par$rec_dev, rec_nll = rec_nll,
           params = .param_vector(par, proj), anchor_misfit = attr(par, "anchor_misfit"),
           ref = lapply(setNames(nm = c("MMSY", "MMSY0", "K", "K0", "B", "C", "P")),
                        function(m) colMeans(base[[m]][ref_y, , drop = FALSE])),
           TL = base$TL, bfrac = base$bfrac, shortfall = base$catch_shortfall)
    }
    outs <- if (cores > 1) parallel::mclapply(idx_d, one_draw, mc.cores = cores, mc.preschedule = TRUE)
    else lapply(idx_d, one_draw)
    for (k in seq_along(idx_d)) {
      dd <- idx_d[k]; o <- outs[[k]]
      if (inherits(o, "try-error")) stop("Draw ", dd, " failed: ", o)
      part_vals[dd, ] <- o$pv_part; part_all[dd, ] <- o$pv_all; qs[[dd]] <- o$q; stage1$B[dd, , ] <- o$B
      rec_all[dd] <- list(o$rec_dev)
      if (!is.null(o$rec_nll)) {
        if (is.null(stage1$rec_nll)) stage1$rec_nll <- matrix(NA_real_, N, length(o$rec_nll), dimnames = list(NULL, names(o$rec_nll)))
        stage1$rec_nll[dd, ] <- o$rec_nll
      }
      if (!is.null(o$anchor_misfit)) {
        if (is.null(stage1$anchor_misfit)) stage1$anchor_misfit <- matrix(NA_real_, N, length(o$anchor_misfit), dimnames = list(NULL, names(o$anchor_misfit)))
        stage1$anchor_misfit[dd, ] <- o$anchor_misfit
      }
      if (is.null(stage1$params)) stage1$params <- matrix(NA_real_, N, length(o$params), dimnames = list(NULL, names(o$params)))
      stage1$params[dd, names(o$params)] <- o$params
      for (m in names(o$ref)) stage1[[paste0(m, "_ref")]][dd, ] <- o$ref[[m]]
      TL[dd, ] <- o$TL; bfrac[dd, ] <- o$bfrac; shortfall[dd, ] <- o$shortfall
    }
    rm(outs)
    d <- max(idx_d)
    if (rd < rounds) {   # fit the next proposal to the current importance-weighted posterior
      tmp <- list(proj = proj, stage1 = lapply(stage1, function(a) if (is.matrix(a)) a[seq_len(d), , drop = FALSE] else a[seq_len(d), , , drop = FALSE]),
                  catch_shortfall = shortfall[seq_len(d), , drop = FALSE])
      tmp$stage1$log_is_correction <- log_prior(part_vals[seq_len(d), , drop = FALSE]) - log_mix(part_vals[seq_len(d), , drop = FALSE])
      nll <- .total_nll(tmp, .fit_indices(proj), .sir_bm(proj))
      w <- exp(-(nll - min(nll))); w <- w / sum(w)
      lx <- log(part_vals[seq_len(d), , drop = FALSE])
      # Factorized proposal: each group's partition proposal is fitted to the
      # group's own likelihood components (catch feasibility, own benchmarks);
      # the final weights still use the joint likelihood with the exact
      # mixture correction, so only sampling efficiency is affected.
      cf <- catch_feasibility_nll(tmp)
      bmj <- .sir_bm(proj)
      nb <- .bench_nll_rows(tmp$stage1$MMSY_ref, bmj)
      fi <- .fit_indices(proj)
      min_cv <- if (!is.null(fi) && nrow(fi)) {
        .require_setting(st, "index_min_cv", "required when fitting index observations are present")
      } else {
        NA_real_
      }
      ni <- .index_nll_rows(tmp$stage1$B, fi, min_cv)
      # indices of a single group inform only that group's proposal; multi-group indices are shared
      ig <- if (ncol(ni)) tapply(fi$group, fi$index, function(z) z[1])[colnames(ni)] else character(0)
      multi <- grepl(";", ig)
      shared <- if (ncol(ni) && any(multi)) rowSums(ni[, multi, drop = FALSE]) else rep(0, nrow(lx))
      mu <- sdv <- setNames(numeric(length(pv_groups)), pv_groups)
      nr <- vapply(proposals, function(pp) pp$n, numeric(1)); lwm <- log(nr / sum(nr))
      for (k in seq_along(pv_groups)) {
        gi <- pv_groups[k]
        # marginal importance correction for this group's own partition (factorized proposal):
        # log prior_k - log mixture_k; avoids injecting weight noise from the other groups
        comp <- vapply(proposals, function(pp) stats::dnorm(lx[, k], pp$mu[k], pp$sd[k], log = TRUE), numeric(nrow(lx)))
        comp <- matrix(comp, nrow = nrow(lx)); comp <- sweep(comp, 2, lwm, "+")
        mz <- apply(comp, 1, max); lmix_k <- mz + log(rowSums(exp(comp - mz)))
        corr_k <- stats::dnorm(lx[, k], prior_mu[k], s_pr[k], log = TRUE) - lmix_k
        own <- shared - corr_k
        if (ncol(ni) && any(ig == gi)) own <- own + rowSums(ni[, ig == gi, drop = FALSE])
        if (!is.null(cf) && paste0("feasibility_", gi) %in% colnames(cf)) own <- own + cf[, paste0("feasibility_", gi)]
        if (ncol(nb)) { jj <- grepl(paste0("(^|;)", gi, "(;|_)"), colnames(nb)); if (any(jj)) own <- own + rowSums(nb[, jj, drop = FALSE]) }
        wk <- exp(-(own - min(own))); wk <- wk / sum(wk)
        if (1 / sum(wk^2) > 0.5 * length(wk)) {   # prior already adequate for this group: do not adapt
          mu[k] <- prior_mu[k]; sdv[k] <- s_pr[k] / 1.5
        } else {
          mu[k] <- sum(lx[, k] * wk); sdv[k] <- sqrt(sum(wk * (lx[, k] - mu[k])^2))
        }
      }
      proposals[[rd + 2L]] <- list(mu = mu, sd = pmax(0.1, 1.5 * sdv), n = n_draws)
      if (verbose) message("  groups adapted: ", paste(pv_groups[abs(mu - prior_mu) > 1e-9], collapse = ", "))
      if (verbose) message(sprintf("  joint importance ESS after round %d: %.1f", rd, 1 / sum(w^2)))
    }
  }
  n_draws <- N
  stage1$log_is_correction <- if (rounds > 0) log_prior(part_vals) - log_mix(part_vals) else rep(0, N)
  stage1$partition_draws <- part_vals
  out <- list(proj = proj, results = NULL, deterministic = det, TL = TL, bfrac = bfrac,
              catch_shortfall = shortfall, stage1 = stage1, n_prior = n_draws,
              draws = seq_len(n_draws), weights = rep(1 / n_draws, n_draws),
              scenarios = scenarios, sir = NULL)
  class(out) <- "ttm_results"
  # Stage 2: SIR on the Baseline history
  if (sir) {
    .require_setting(st, "sir_resample", "required when SIR calibration is enabled")
    out <- apply_sir(out, n_resample = st$sir_resample)
  } else {
    message("SIR calibration is disabled; skipping Stage-2 resampling and keeping prior draws.")
  }
  # Stage 3: full results for all scenarios, only for the draws in use
  keep <- sort(unique(out$draws))
  out$rec_dev_keep <- setNames(rec_all[keep], keep)
  res <- alloc(length(keep))
  if (verbose) message("Stage 3: ", length(scenarios), " scenarios x ", length(keep), " draws")
  pars <- vector("list", length(keep))
  rng_now <- get(".Random.seed", envir = .GlobalEnv)
  stage3_one <- function(k) {
    d <- keep[k]
    assign(".Random.seed", seeds[[d]], envir = .GlobalEnv)
    par <- draw_parameters(proj, stochastic = TRUE)
    par$partition_value[] <- part_all[d, names(par$partition_value)]
    par$rec_dev <- rec_all[[d]]
    sims <- lapply(scenarios, function(s) {
      o <- simulate_ttm(proj, par, .drv_for(proj, drvs, s, par, per_draw),
                        q = if (s == "Baseline") NULL else qs[[d]])
      o[c(.metrics, "Cg", "P1", "Q", "Eff")]
    })
    names(sims) <- scenarios
    list(par = par, sims = sims)
  }
  # parallel over draws (each draw regenerates its own parameters from its stored RNG stream)
  chunks <- split(seq_along(keep), ceiling(seq_along(keep) / max(1, 25 * cores)))
  for (ch in chunks) {
    outs3 <- if (cores > 1) parallel::mclapply(ch, stage3_one, mc.cores = cores, mc.preschedule = TRUE) else lapply(ch, stage3_one)
    for (j in seq_along(ch)) {
      k <- ch[j]; oo <- outs3[[j]]
      if (inherits(oo, "try-error")) stop("Stage 3 failed for draw ", keep[k], ": ", oo)
      pars[[k]] <- oo$par
      for (s in scenarios) {
        o <- oo$sims[[s]]
        for (m in .metrics) res[[s]][[m]][k, , ] <- o[[m]]
        res[[s]]$Cg[k, , , ] <- o$Cg; res[[s]]$P1[k, , ] <- o$P1; res[[s]]$Q[k, , ] <- o$Q
        res[[s]]$Eff[k, , ] <- o$Eff
      }
    }
  }
  assign(".Random.seed", rng_now, envir = .GlobalEnv)
  out$results <- res
  out$pars <- pars          # parameter sets of the stored (kept) draws
  out$keep <- keep
  out$row_of_draw <- match(seq_len(n_draws), keep)
  out
}

#' Groups that constrain the calibration
#'
#' `settings$sir_feasibility_groups`: "all" (every harvested group), "trap"
#' (groups with `trap_relevant = TRUE` and harvest allowed) or a
#' `;`-separated list. Groups with SIR benchmarks are always included.
#' Other harvested groups remain in the food web (energy competitors whose
#' landings are still removed) but do not constrain the posterior, so sampling
#' effort concentrates on the fishery of interest.
#' @param proj a `ttm_project`
#' @export
focus_groups <- function(proj) {
  g <- proj$groups; st <- proj$settings
  sel <- .require_setting(st, "sir_feasibility_groups", "specifies which groups constrain SIR calibration")
  harv <- g$group[g$harvest_allowed & g$group_type == "fmp"]
  tok <- trimws(strsplit(as.character(sel), ";")[[1]])
  out <- unique(c(if ("all" %in% tok) harv, if ("trap" %in% tok) g$group[g$trap_relevant & g$harvest_allowed],
                  intersect(tok, g$group)))
  bm <- proj$benchmarks
  if (is.null(bm)) {
    message("No 'benchmarks.csv' data found; skipping benchmark group union in focus_groups().")
  } else {
    .require_cols(bm, c("group", "use_in_sir"), "benchmarks.csv")
    out <- union(out, unlist(strsplit(bm$group[as.logical(bm$use_in_sir) %in% TRUE], ";")))
  }
  out
}

#' Does the project carry uncertainty in its drivers?
#'
#' TRUE when env_covariates.csv has a positive `sd` or disturbances.csv a
#' positive `intensity_cv`; drivers are then rebuilt for every draw.
#' @param proj a `ttm_project`
#' @export
has_driver_uncertainty <- function(proj) {
  ec <- proj$env_covariates; dd <- proj$disturbances; st <- proj$settings
  dl_cv <- if (!is.null(dd) && nrow(dd)) {
    .require_setting(st, "disturbance_loss_cv", "required when disturbances.csv is present")
  } else {
    0
  }
  isTRUE(dl_cv > 0) ||
    (!is.null(ec) && "sd" %in% names(ec) && any(ec$sd > 0, na.rm = TRUE)) ||
    (!is.null(dd) && "intensity_cv" %in% names(dd) && any(dd$intensity_cv > 0, na.rm = TRUE))
}

#' Index log-likelihood for every draw
#'
#' Only fitting observations are used (index rows with `role = "fit"` and
#' years before `settings$holdout_from_year`; see [validate_out_of_sample()]).
#' For each index series, simulated biomass of the matching group(s) (sum if
#' several groups separated by ";") is compared with the observed index under
#' a lognormal error model with analytical catchability:
#' log q = sum(w (log I - log B)) / sum(w), w = 1/sigma^2,
#' sigma = sqrt(log(1 + cv^2)).
#' @param res `ttm_results`
#' @return matrix draws x index of negative log-likelihoods
#' @export
index_nll <- function(res) {
  idx <- .fit_indices(res$proj)
  if (is.null(idx) || !nrow(idx)) stop("No fitting index observations found in 'indices.csv'. Add rows with role='fit' to 'indices.csv'.")
  min_cv <- .require_setting(res$proj$settings, "index_min_cv")
  .index_nll_rows(res$stage1$B, idx, min_cv)
}

#' Benchmark (assessment reference point) log-likelihood for every draw
#'
#' Rows of benchmarks.csv with `use_in_sir = TRUE` anchor the ABSOLUTE scale
#' of the model: simulated prevailing MMSY (mean over the reference years, lb)
#' is compared with the benchmark value under lognormal error with CV
#' `sir_cv`. Intended for assessment-derived OFL / MSY values only (e.g.,
#' SEDAR 57 spiny lobster, SEDAR 80 queen triggerfish); ACLs embed
#' management buffers and should not be used.
#' @param res `ttm_results`
#' @return matrix draws x benchmark of negative log-likelihoods (or NULL)
#' @export
benchmark_nll <- function(res) {
  bm <- res$proj$benchmarks
  if (is.null(bm)) {
    message("No 'benchmarks.csv' data found; skipping benchmark log-likelihood.")
    return(NULL)
  }
  .require_cols(bm, c("group", "metric", "value_lb", "use_in_sir", "sir_cv"), "benchmarks.csv")
  bm <- bm[as.logical(bm$use_in_sir) %in% TRUE, , drop = FALSE]
  if (!nrow(bm)) {
    message("No rows in 'benchmarks.csv' have use_in_sir=TRUE; skipping benchmark log-likelihood.")
    return(NULL)
  }
  if (any(is.na(bm$sir_cv) | !is.finite(bm$sir_cv) | bm$sir_cv <= 0)) {
    stop("Missing or non-positive 'sir_cv' in 'benchmarks.csv' for rows with use_in_sir=TRUE. Add positive 'sir_cv' values in 'benchmarks.csv'.")
  }
  MM <- res$stage1$MMSY_ref
  bm_model_lb <- .benchmark_model_lb(bm, res$proj$groups)
  nll <- matrix(0, nrow(MM), nrow(bm), dimnames = list(NULL, paste(bm$group, bm$metric, sep = "_")))
  for (j in seq_len(nrow(bm))) {
    grp <- strsplit(bm$group[j], ";")[[1]]
    pred <- t_to_lb(rowSums(MM[, grp, drop = FALSE]))
    sig <- sqrt(log(1 + bm$sir_cv[j]^2))
    nll[, j] <- log(sig) + 0.5 * ((log(bm_model_lb[j]) - log(pred)) / sig)^2
  }
  nll
}

#' Catch-feasibility (stock reduction analysis) log-likelihood
#'
#' Penalizes draws in which the simulated stock could not support the observed
#' (expanded) historical landings in some year, i.e. realized catch fell short
#' of landings because biomass was exhausted (largest annual shortfall). This is the logic of stock reduction analysis
#' (Kimura & Tagart 1982; Walters et al. 2006) and catch-MSY (Martell & Froese
#' 2013): observed removals bound productivity from below. Penalty per group:
#' 0.5 * (log(1 - shortfall) / cv)^2 with cv = `settings$catch_feasibility_cv`.
#' Enabled with `settings$sir_catch_feasibility = TRUE`. Only the groups in
#' [focus_groups()] (`settings$sir_feasibility_groups`) are constrained.
#' @param res `ttm_results`
#' @export
catch_feasibility_nll <- function(res) {
  st <- res$proj$settings
  .require_setting(st, "sir_catch_feasibility")
  if (!isTRUE(st$sir_catch_feasibility)) {
    message("'sir_catch_feasibility' is FALSE in 'settings.csv'; skipping catch-feasibility penalty.")
    return(NULL)
  }
  if (is.null(res$catch_shortfall)) {
    message("No catch shortfall data available; skipping catch-feasibility penalty.")
    return(NULL)
  }
  sf <- res$catch_shortfall
  sf <- sf[, colSums(!is.na(sf)) > 0 & colnames(sf) %in% focus_groups(res$proj), drop = FALSE]
  if (!ncol(sf)) return(NULL)
  cv <- .require_setting(st, "catch_feasibility_cv", "required when sir_catch_feasibility is TRUE")
  if (!is.finite(cv) || cv <= 0) {
    stop("Invalid 'catch_feasibility_cv' in 'settings.csv'. Set 'catch_feasibility_cv' > 0 in 'settings.csv'.")
  }
  out <- 0.5 * (log(pmax(1 - sf, 1e-6)) / cv)^2
  out[is.na(out)] <- 0
  colnames(out) <- paste0("feasibility_", colnames(out))
  out
}

#' Condition Monte Carlo draws with Sampling-Importance-Resampling (SIR)
#'
#' Likelihood components: relative abundance indices ([index_nll()], shape of
#' biomass trends), assessment benchmarks ([benchmark_nll()], absolute scale)
#' and catch feasibility ([catch_feasibility_nll()], lower bound on productivity). Importance weights are proportional to exp(-total NLL)
#' (index components weighted by the `lambda` column of indices.csv). Draws
#' are resampled with replacement.
#' @param res `ttm_results`
#' @param n_resample number of resampled draws (default = number of draws)
#' @export
apply_sir <- function(res, n_resample = length(res$draws)) {
  if (is.null(n_resample) || !is.finite(n_resample) || n_resample <= 0) {
    stop("Invalid 'n_resample' passed to apply_sir() or 'sir_resample' in 'settings.csv'. Set a positive integer.")
  }
  comps <- list()
  idx <- .fit_indices(res$proj)
  if (!is.null(idx) && nrow(idx)) {
    nll <- index_nll(res)
    .require_cols(idx, "lambda", "indices.csv")
    if (any(is.na(idx$lambda))) {
      stop("Missing 'lambda' values in 'indices.csv'. Add explicit 'lambda' weights in 'indices.csv'.")
    }
    lam <- tapply(idx$lambda, idx$index, function(z) z[1])[colnames(nll)]
    comps$indices <- sweep(nll, 2, lam, "*")
  }
  bn <- benchmark_nll(res)
  if (!is.null(bn)) comps$benchmarks <- bn
  cf <- catch_feasibility_nll(res)
  if (!is.null(cf)) comps$catch_feasibility <- cf
  if (!is.null(res$stage1$rec_nll)) { rn <- res$stage1$rec_nll; rn[!is.finite(rn)] <- 1e6; comps$trend <- rn }
  am <- res$stage1$anchor_misfit
  if (!is.null(am)) {
    sa <- .require_setting(res$proj$settings, "anchor_misfit_sd", "required when survey anchor indices are present")
    if (!is.finite(sa) || sa <= 0) {
      stop("Invalid 'anchor_misfit_sd' in 'settings.csv'. Set 'anchor_misfit_sd' > 0 in 'settings.csv'.")
    }
    an <- 0.5 * (pmin(abs(am), 20) / sa)^2; an[!is.finite(an)] <- 0.5 * (20 / sa)^2
    colnames(an) <- paste0("anchor_", colnames(am))
    comps$anchor <- an
  }
  if (!length(comps)) stop("SIR requested but no indices, SIR benchmarks, or catch-feasibility constraints are available.")
  nll_all <- do.call(cbind, comps)
  tot <- rowSums(nll_all)
  if (!is.null(res$stage1$log_is_correction)) tot <- tot - res$stage1$log_is_correction
  lw <- -(tot - min(tot))
  k_hat <- NA_real_; is_method <- "raw"; ess_raw <- { w0 <- exp(lw); w0 <- w0 / sum(w0); 1 / sum(w0^2) }
  psis_flag <- .require_setting(res$proj$settings, "psis")
  if (isTRUE(as.logical(psis_flag))) {
    ps <- psis_smooth(lw); lw <- ps$lw; k_hat <- ps$k
    is_method <- if (is.null(ps$method)) "psis" else ps$method
  }
  wts <- exp(lw - max(lw)); wts <- wts / sum(wts)
  ess <- 1 / sum(wts^2)
  .require_setting(res$proj$settings, "seed")
  set.seed(res$proj$settings$seed + 1)
  pick <- sample(seq_along(wts), n_resample, replace = TRUE, prob = wts)
  res$sir <- list(nll = nll_all, weights = wts, ess = ess, ess_raw = ess_raw, resampled = pick,
                  n_unique = length(unique(pick)), pareto_k_hat = k_hat,
                  weight_method = is_method)
  res$draws <- pick
  res$weights <- rep(1 / n_resample, n_resample)
  if (ess < 20) warning(sprintf("SIR effective sample size is low (%.1f); increase n_draws or review priors/CVs", ess))
  res
}

#' Return a copy of results using the unconditioned (prior) draws
#'
#' Full results are stored only for draws retained by SIR. This returns the
#' prior when all draws were retained (no SIR); otherwise use
#' [prior_reference_points()] for prior summaries.
#' @param res `ttm_results`
#' @export
prior_results <- function(res) {
  if (length(res$keep) < res$n_prior)
    stop("Full prior results are not stored when SIR is used; see prior_reference_points()")
  res$draws <- seq_len(res$n_prior); res$weights <- rep(1 / length(res$draws), length(res$draws))
  res$sir <- NULL
  res
}

#' Prior (unconditioned) reference-point summary for every group
#'
#' Uses the reference-year means kept for all prior draws in Stage 1.
#' @param res `ttm_results`
#' @export
prior_reference_points <- function(res) {
  s1 <- res$stage1; g <- res$proj$groups
  lc <- s1$log_is_correction   # weight proposal draws back to the prior
  wp <- if (is.null(lc)) rep(1, nrow(s1$MMSY_ref)) else exp(lc - max(lc))
  q <- function(x, p) { ok <- is.finite(x); .wquantile(x[ok], wp[ok] / sum(wp[ok]), p) }
  data.frame(group = g$group, group_type = g$group_type,
             MMSY_p05_t = apply(s1$MMSY_ref, 2, q, 0.05), MMSY_p50_t = apply(s1$MMSY_ref, 2, q, 0.5),
             MMSY_p95_t = apply(s1$MMSY_ref, 2, q, 0.95), B0_p50_t = apply(s1$K0_ref, 2, q, 0.5),
             catch_p50_t = apply(s1$C_ref, 2, q, 0.5),
             P_infeasible_landings = colSums(wp * (res$catch_shortfall > 0.05), na.rm = TRUE) / sum(wp),
             MMSY_p50_lb = t_to_lb(apply(s1$MMSY_ref, 2, q, 0.5)), row.names = NULL)
}

#' @export
print.ttm_results <- function(x, ...) {
  cat("<ttm_results>", x$proj$settings$project_name, "\n")
  cat("  prior draws:", x$n_prior, " used:", length(x$draws), " stored:", length(x$keep),
      if (!is.null(x$sir)) sprintf("(SIR, ESS = %.1f, unique = %d)", x$sir$ess, x$sir$n_unique) else "(prior)", "\n")
  cat("  scenarios:", paste(x$scenarios, collapse = ", "), "\n")
  invisible(x)
}

# ---- survey-anchored partitioning ---------------------------------------------
# Indices with role = "anchor" (absolute biomass surveys) set each surveyed group's
# energy share directly: in every draw, detectability q ~ lognormal(q_prior, q_cv)
# and a survey sampling error are drawn, the survey-implied biomass target
# B* = geomean(index) / q is formed, and the group's partition weight is rescaled
# (damped fixed-point iteration) until the model's mean biomass over the anchor
# years matches B*. This replaces importance weighting for these constraints,
# which is infeasible when many groups are tightly constrained at once.
.anchor_spec <- function(proj) {
  ix <- proj$indices
  if (is.null(ix)) {
    message("No 'indices.csv' data found; skipping survey-anchored partitioning.")
    return(NULL)
  }
  .require_cols(ix, c("year", "group", "value", "cv", "role"), "indices.csv")
  a <- ix[ix$role %in% "anchor", , drop = FALSE]
  if (!nrow(a)) return(NULL)
  .require_cols(a, c("q_prior", "q_cv"), "indices.csv", "role='anchor' indices")
  pm <- proj$groups$partition_method[match(a$group, proj$groups$group)]
  bad <- unique(a$group[!pm %in% c("biomass", "catch_proportion", "landings_proportion", "weight")])
  if (length(bad)) {
    warning("Anchor indices ignored for groups whose partition_method does not use partition_value: ", paste(bad, collapse = ", "))
    a <- a[!a$group %in% bad, , drop = FALSE]
  }
  if (!nrow(a)) return(NULL)
  if (any(is.na(a$q_prior) | !is.finite(a$q_prior) | a$q_prior <= 0)) {
    stop("Missing or non-positive 'q_prior' in 'indices.csv' for anchor group(s): ",
         paste(unique(a$group[is.na(a$q_prior) | !is.finite(a$q_prior) | a$q_prior <= 0]), collapse = ", "),
         ". Add positive 'q_prior' values in 'indices.csv'.")
  }
  if (any(is.na(a$q_cv) | !is.finite(a$q_cv) | a$q_cv < 0)) {
    stop("Missing or negative 'q_cv' in 'indices.csv' for anchor group(s): ",
         paste(unique(a$group[is.na(a$q_cv) | !is.finite(a$q_cv) | a$q_cv < 0]), collapse = ", "),
         ". Add non-negative 'q_cv' values in 'indices.csv'.")
  }
  do.call(rbind, lapply(split(a, a$group), function(z) {
    sl <- sqrt(log(1 + pmax(z$cv, 0.05)^2))
    data.frame(group = z$group[1], years = paste(z$year, collapse = ";"),
               log_target = mean(log(z$value)), sd_mean = sqrt(mean(sl^2) / nrow(z)),
               q_prior = z$q_prior[1], q_cv = z$q_cv[1],
               stringsAsFactors = FALSE)
  }))
}

.anchor_partition <- function(proj, par, spec, max_iter = 12, tol = 0.03) {
  if (is.null(spec) || !nrow(spec)) return(par)
  sq <- sqrt(log(1 + spec$q_cv^2))
  # standard-normal survey draws can be supplied in par$anchor_z (used by the Sobol' analysis)
  z <- if (!is.null(par$anchor_z) && length(par$anchor_z) >= 2 * nrow(spec)) par$anchor_z else stats::rnorm(2 * nrow(spec))
  q <- spec$q_prior * exp(-sq^2 / 2 + sq * z[seq_len(nrow(spec))])
  target <- exp(spec$log_target + spec$sd_mean * z[nrow(spec) + seq_len(nrow(spec))]) / q
  yrs <- lapply(strsplit(spec$years, ";"), as.character)
  last <- max(as.integer(unlist(yrs)))
  ps <- proj; ps$years <- proj$years[proj$years <= last]; ps$settings$proj_end <- max(ps$years)
  ps$settings$hist_end <- min(ps$settings$hist_end, last)
  drv <- build_drivers(ps, "Baseline", par)
  # Per-group root finding in log(partition): secant steps, safeguarded by a bracket that is
  # narrowed every iteration (bisection when a step leaves it). Survey biomass responds very
  # non-linearly to partition near the collapse threshold set by the observed landings, so a
  # plain fixed-point update can oscillate between collapse and overshoot.
  g <- spec$group; n <- length(g)
  lp <- log(par$partition_value[g]); lo <- rep(-Inf, n); hi <- rep(Inf, n)
  lp_prev <- lr_prev <- rep(NA_real_, n)
  best <- list(score = Inf, lp = lp, lr = rep(NA_real_, n))
  for (it in seq_len(max_iter)) {
    par$partition_value[g] <- exp(lp)
    o <- simulate_ttm(ps, par, drv)
    bm <- vapply(seq_len(n), function(i) mean(o$B[yrs[[i]], g[i]]), numeric(1))
    lr <- log(pmax(target, 1e-9)) - log(pmax(bm, 1e-9))
    sc <- max(abs(lr))
    if (sc < best$score) best <- list(score = sc, lp = lp, lr = lr)
    if (sc < tol) break
    lo <- ifelse(lr > 0, pmax(lo, lp), lo); hi <- ifelse(lr < 0, pmin(hi, lp), hi)
    slope <- (lr - lr_prev) / (lp - lp_prev)
    use_sec <- is.finite(slope) & slope < -0.2 & slope > -5
    step <- ifelse(use_sec, -lr / slope, 0.85 * lr)
    step <- pmin(log(10), pmax(-log(10), step))
    nx <- lp + step
    out <- (is.finite(lo) & nx <= lo) | (is.finite(hi) & nx >= hi)
    both <- is.finite(lo) & is.finite(hi)
    nx[out & both] <- (lo[out & both] + hi[out & both]) / 2
    lp_prev <- lp; lr_prev <- lr; lp <- nx
  }
  par$partition_value[g] <- exp(best$lp)
  attr(par, "anchor_misfit") <- setNames(best$lr, g)
  par
}


# One Stage-1 draw: prior parameters, optional proposal for the partitions of adapted groups,
# survey-anchored partitioning, then recruitment deviations conditioned on survey trends and
# re-anchoring. Deterministic given the RNG state, so a draw can be replayed from its stream.
.draw_par <- function(proj, aspec, tspec, pv_groups, pv_fun = NULL) {
  par <- draw_parameters(proj, stochastic = TRUE)
  if (!is.null(pv_fun) && length(pv_groups)) par$partition_value[pv_groups] <- pv_fun()
  if (!is.null(aspec)) par$anchor_z <- stats::rnorm(2 * nrow(aspec))   # same survey draws for both anchoring passes
  par <- .anchor_partition(proj, par, aspec)
  rec_nll <- NULL
  if (!is.null(tspec)) {
    rc <- condition_rec_devs(proj, par, tspec)
    par$rec_dev <- rc$dev; rec_nll <- rc$nll
    par <- .anchor_partition(proj, par, aspec)
  }
  attr(par, "rec_nll") <- rec_nll
  par
}

#' Regenerate the parameter sets of retained draws
#'
#' Rebuilds `res$pars` (needed by [run_mse()]) after it was dropped, for example from a
#' saved results file. Each draw's random-number stream is recreated from the project seed;
#' the stored partition values are used, and recruitment deviations come from
#' `res$rec_dev_keep` when stored, otherwise the draw is replayed (survey anchoring and
#' recruitment conditioning are deterministic given the stream).
#' @param res `ttm_results`
#' @param cores parallel cores (Unix)
#' @export
regenerate_pars <- function(res, cores = 1) {
  proj <- res$proj; st <- proj$settings; g <- proj$groups
  n_round <- .require_setting(st, "n_draws")
  .require_setting(st, "seed")
  .require_setting(st, "rec_condition")
  if (is.null(cores) || !is.finite(cores) || cores < 1L) {
    stop("Invalid 'cores' argument in regenerate_pars(). Supply a positive integer >= 1.")
  }
  old_kind <- RNGkind()[1]; RNGkind("L'Ecuyer-CMRG"); on.exit(RNGkind(old_kind), add = TRUE)
  set.seed(st$seed); stream <- get(".Random.seed", envir = .GlobalEnv)
  seeds <- vector("list", max(res$keep))
  for (dd in seq_len(max(res$keep))) { seeds[[dd]] <- stream; stream <- parallel::nextRNGStream(stream) }
  aspec <- .anchor_spec(proj)
  tspec <- if (isTRUE(st$rec_condition %in% c(TRUE, "TRUE", 1))) .trend_spec(proj) else NULL
  pv <- colnames(res$stage1$partition_draws)
  pcol <- paste0("partition:", g$group)
  one <- function(d) {
    assign(".Random.seed", seeds[[d]], envir = .GlobalEnv)
    rd <- (d - 1L) %/% n_round
    if (!is.null(res$rec_dev_keep) && !is.null(res$rec_dev_keep[[as.character(d)]])) {
      par <- draw_parameters(proj, stochastic = TRUE)
      par$rec_dev <- res$rec_dev_keep[[as.character(d)]]
    } else {
      par <- .draw_par(proj, aspec, tspec, pv,
                       if (rd > 0 && length(pv)) function() { stats::rnorm(length(pv)); res$stage1$partition_draws[d, pv] } else NULL)
    }
    pp <- res$stage1$params[d, intersect(pcol, colnames(res$stage1$params))]
    par$partition_value[sub("^partition:", "", names(pp))] <- pp
    attr(par, "rec_nll") <- NULL
    par
  }
  pars <- if (cores > 1 && .Platform$OS.type != "windows") parallel::mclapply(res$keep, one, mc.cores = cores) else lapply(res$keep, one)
  pars
}
