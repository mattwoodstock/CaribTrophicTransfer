# ==============================================================================
# Formal variance-based global sensitivity analysis (Sobol' indices)
# ==============================================================================
# Inputs are grouped into FACTORS that correspond to data sources (e.g., "benthic
# NPP measurements", "biomass surveys", "landings and expansion factor"). Each
# factor's sampled components are swapped between two independent Monte Carlo
# matrices A and B (the "radial"/Saltelli design for grouped factors; Jacques et
# al. 2006). For N base samples and k factors the design needs N (k + 2) model runs.
#   First-order index  S_k  = 1 - E[(f(B) - f(AB_k))^2] / (2 V)     (Saltelli et al. 2010, Table 2)
#   with V = E[(f(A) - f(B))^2] / 2 estimated from the same pairs (see sobol_estimate())
#   Total-order index  ST_k = E[(f(A) - f(AB_k))^2] / (2 V)         (Jansen 1999)
# where AB_k is A with factor k taken from B. S_k is the share of output variance
# that factor k explains alone (the expected variance reduction if it were known
# exactly); ST_k includes all its interactions (the variance left if everything
# EXCEPT factor k were known). Confidence intervals by bootstrap over base samples.
# Outputs are log reference-year MMSY of each group and of the total, so indices
# describe relative (multiplicative) uncertainty. When the project has survey
# anchors (indices with role = "anchor"), each model evaluation applies the
# survey-anchored partitioning, and the "biomass_surveys" factor carries the survey
# sampling error and detectability draws (plus the partition prior of unsurveyed groups).
# ==============================================================================

#' Default factor groups for the Sobol' analysis (data-source oriented)
#'
#' Each factor is a list of parameter components: `el` (element of the
#' parameter list from [draw_parameters()]) and optional `idx` (names or
#' positions within it). Components not listed stay fixed at the base sample.
#' @param proj a `ttm_project`
#' @export
sobol_factors <- function(proj) {
  h <- proj$habitats; g <- proj$groups
  ben <- h$habitat[h$type == "benthic"]; pel <- h$habitat[h$type == "pelagic"]
  fmp <- g$group[g$group_type == "fmp"]; comp <- g$group[g$group_type != "fmp"]
  list(
    benthic_npp         = list(list(el = "npp", idx = ben)),
    pelagic_npp         = list(list(el = "npp", idx = pel)),
    transfer_efficiency = list(list(el = "tte")),
    food_web_fraction   = list(list(el = "fwf")),
    carbon_conversion   = list(list(el = "c_to_ww")),
    habitat_areas       = list(list(el = "area")),
    biomass_surveys     = list(list(el = "partition_value", idx = fmp), list(el = "anchor_z")),
    biomass_competitors = list(list(el = "partition_value", idx = comp)),
    life_history        = list(list(el = "m_nat"), list(el = "x_msy"), list(el = "bmsy_k")),
    diet                = list(list(el = "diet")),
    habitat_preference  = list(list(el = "pref")),
    landings            = list(list(el = "landings_mult"), list(el = "catch_expansion")),
    environment         = list(list(el = "env_covariates"), list(el = "env_sens")),
    disturbance         = list(list(el = "dist_intensity_mult"), list(el = "dist_loss_mult"), list(el = "ghost_eff")),
    coral_herbivory     = list(list(el = "bleach_mort_per_dhw"), list(el = "coral_growth"), list(el = "herbivory_elasticity")),
    recruitment_supply  = list(list(el = "open_rec"), list(el = "immigration")),
    initial_depletion   = list(list(el = "init_depletion")),
    recruitment_variability = list(list(el = "rec_dev")),
    process_error       = list(list(el = "process_dev_seed")))
}

.swap_factor <- function(A, B, comps) {
  for (cp in comps) {
    if (is.null(B[[cp$el]])) next
    if (is.null(cp$idx)) A[[cp$el]] <- B[[cp$el]] else {
      ii <- intersect(cp$idx, names(A[[cp$el]])); A[[cp$el]][ii] <- B[[cp$el]][ii]
    }
  }
  A
}

.sobol_output <- function(proj, par, groups, years, spec = NULL) {
  # historical period only (reference years end at hist_end); anchoring applied as in run_ttm()
  ps <- proj; ps$years <- proj$years[proj$years <= proj$settings$hist_end]; ps$settings$proj_end <- proj$settings$hist_end
  if (!is.null(spec)) par <- .anchor_partition(ps, par, spec)
  o <- simulate_ttm(ps, par, build_drivers(ps, "Baseline", par))
  mm <- colMeans(o$MMSY[years, , drop = FALSE])
  foc <- intersect(focus_groups(proj), groups)
  c(total = log(sum(mm[foc])), setNames(log(pmax(mm[groups], 1e-9)), groups))
}

#' Sobol' first- and total-order sensitivity indices by data-source factor
#'
#' @param proj a `ttm_project`
#' @param N number of base samples (model runs = N x (k + 2))
#' @param factors factor definition, default [sobol_factors()]
#' @param groups output groups (default: all harvested FMP groups)
#' @param n_boot bootstrap replicates for 90% intervals
#' @param cores parallel cores (Unix)
#' @param seed random seed
#' @return data frame output, factor, S1, S1_lo, S1_hi, ST, ST_lo, ST_hi, plus attribute `runs`
#' @export
sobol_analysis <- function(proj, N = 500, factors = sobol_factors(proj), groups = NULL, n_boot = 200,
                           cores = proj$settings$cores, seed = proj$settings$seed) {
  if (is.null(N) || length(N) != 1L || !is.finite(N) || N < 1) {
    stop("Missing or invalid 'N' in sobol_analysis(). Supply a positive integer for base sample size 'N'.")
  }
  N <- as.integer(N)
  if (is.null(n_boot) || length(n_boot) != 1L || !is.finite(n_boot) || n_boot < 1) {
    stop("Missing or invalid 'n_boot' in sobol_analysis(). Supply a positive integer for 'n_boot'.")
  }
  n_boot <- as.integer(n_boot)
  if (is.null(seed) || length(seed) != 1L || !is.finite(seed)) {
    stop("Missing 'seed' in sobol_analysis() and 'settings.csv'. Add 'seed' in 'settings.csv' or pass 'seed' to sobol_analysis().")
  }
  if (is.null(cores) || length(cores) != 1L || !is.finite(cores) || cores < 1) {
    stop("Missing or invalid 'cores' in sobol_analysis() and 'settings.csv'. Add 'cores' (>= 1) in 'settings.csv' or pass 'cores' to sobol_analysis().")
  }
  cores <- as.integer(cores)
  g <- proj$groups
  .require_cols(g, c("group", "harvest_allowed", "group_type"), "groups.csv")
  if (is.null(groups)) {
    groups <- g$group[as.logical(g$harvest_allowed) & g$group_type == "fmp"]
  }
  if (!length(groups)) {
    stop("No output groups available for sobol_analysis(). Set harvest_allowed=TRUE and group_type='fmp' in 'groups.csv' or pass 'groups'.")
  }
  bad_grp <- setdiff(groups, g$group)
  if (length(bad_grp)) {
    stop("Unknown group(s) passed to sobol_analysis(): ", paste(bad_grp, collapse = ", "),
         ". Use group names from 'groups.csv'.")
  }
  st <- proj$settings
  hist_end <- .require_setting(st, "hist_end")
  ref_years <- .require_setting(st, "ref_years")
  years <- as.character(seq(hist_end - ref_years + 1, hist_end))
  k <- length(factors)
  if (!k) stop("No Sobol factors supplied in 'factors'. Provide at least one factor in sobol_factors(proj).")
  spec <- .anchor_spec(proj)
  old_kind <- RNGkind()[1]; RNGkind("L'Ecuyer-CMRG"); on.exit(RNGkind(old_kind), add = TRUE)
  set.seed(seed); s0 <- get(".Random.seed", envir = .GlobalEnv)
  streams <- vector("list", 2 * N); for (i in seq_along(streams)) { streams[[i]] <- s0; s0 <- parallel::nextRNGStream(s0) }
  one <- function(j) {
    na <- if (is.null(spec)) 0 else 2 * nrow(spec)
    assign(".Random.seed", streams[[j]], envir = .GlobalEnv); A <- draw_parameters(proj, TRUE); A$anchor_z <- stats::rnorm(na)
    assign(".Random.seed", streams[[N + j]], envir = .GlobalEnv); B <- draw_parameters(proj, TRUE); B$anchor_z <- stats::rnorm(na)
    fa <- .sobol_output(proj, A, groups, years, spec); fb <- .sobol_output(proj, B, groups, years, spec)
    fab <- vapply(names(factors), function(f) .sobol_output(proj, .swap_factor(A, B, factors[[f]]), groups, years, spec), numeric(length(fa)))
    list(fa = fa, fb = fb, fab = fab)
  }
  res <- if (cores > 1 && .Platform$OS.type != "windows")
    parallel::mclapply(seq_len(N), one, mc.cores = cores, mc.preschedule = TRUE) else lapply(seq_len(N), one)
  ok <- !vapply(res, inherits, logical(1), "try-error")
  res <- res[ok]; n <- length(res)
  if (!n) stop("All Sobol base evaluations failed.")
  outs <- names(res[[1]]$fa)
  FA <- t(vapply(res, function(r) r$fa, numeric(length(outs)))); FB <- t(vapply(res, function(r) r$fb, numeric(length(outs))))
  FAB <- array(NA_real_, c(n, length(outs), k), dimnames = list(NULL, outs, names(factors)))
  for (i in seq_len(n)) FAB[i, , ] <- res[[i]]$fab
  out <- sobol_estimate(list(FA = FA, FB = FB, FAB = FAB), n_boot = n_boot, seed = seed + 1)
  attr(out, "runs") <- n * (k + 2)
  attr(out, "output_cv") <- apply(rbind(FA, FB), 2, stats::sd)
  attr(out, "raw") <- list(FA = FA, FB = FB, FAB = FAB)
  out
}

#' Sobol' indices from stored model outputs
#'
#' Estimators (Saltelli et al. 2010, Table 2; Jansen 1999), with the output variance
#' estimated from the same pairs, V = E[(f(A) - f(B))^2] / 2, so that a factor with no
#' effect (f(AB_k) = f(A)) gets S1 = ST = 0 exactly and both indices are ratios of
#' positively correlated estimates (much lower variance than a separately estimated V):
#'   S1_k = 1 - E[(f(B) - f(AB_k))^2] / (2V),   ST_k = E[(f(A) - f(AB_k))^2] / (2V).
#' @param raw list with FA, FB (n x outputs) and FAB (n x outputs x factors)
#' @param n_boot bootstrap replicates (90% intervals)
#' @param seed random seed for the bootstrap
#' @export
sobol_estimate <- function(raw, n_boot = 200, seed = 1) {
  if (is.null(raw) || !all(c("FA", "FB", "FAB") %in% names(raw))) {
    stop("Invalid 'raw' argument in sobol_estimate(). Supply a list containing 'FA', 'FB', and 'FAB'.")
  }
  if (is.null(n_boot) || length(n_boot) != 1L || !is.finite(n_boot) || n_boot < 1) {
    stop("Missing or invalid 'n_boot' in sobol_estimate(). Supply a positive integer for 'n_boot'.")
  }
  if (is.null(seed) || length(seed) != 1L || !is.finite(seed)) {
    stop("Missing 'seed' in sobol_estimate(). Supply a numeric 'seed'.")
  }
  n_boot <- as.integer(n_boot)
  FA <- raw$FA; FB <- raw$FB; FAB <- raw$FAB
  n <- nrow(FA); outs <- colnames(FA); fac <- dimnames(FAB)[[3]]
  est <- function(ii) {
    V <- colMeans((FA[ii, , drop = FALSE] - FB[ii, , drop = FALSE])^2) / 2
    S1 <- vapply(seq_along(fac), function(idx) {
      1 - colMeans((FB[ii, , drop = FALSE] - FAB[ii, , idx])^2) / (2 * V)
    }, numeric(length(outs)))
    ST <- vapply(seq_along(fac), function(idx) {
      colMeans((FA[ii, , drop = FALSE] - FAB[ii, , idx])^2) / (2 * V)
    }, numeric(length(outs)))
    if (length(outs) == 1L) {
      S1 <- matrix(S1, nrow = 1L); ST <- matrix(ST, nrow = 1L)
    }
    dimnames(S1) <- dimnames(ST) <- list(outs, fac)
    list(S1 = S1, ST = ST)
  }
  full <- est(seq_len(n))
  set.seed(seed)
  boots <- lapply(seq_len(n_boot), function(b) est(sample.int(n, n, replace = TRUE)))
  q <- function(which, p) apply(simplify2array(lapply(boots, `[[`, which)), c(1, 2), stats::quantile, p, na.rm = TRUE)
  S1lo <- q("S1", 0.05); S1hi <- q("S1", 0.95); STlo <- q("ST", 0.05); SThi <- q("ST", 0.95)
  do.call(rbind, lapply(outs, function(o) data.frame(output = o, factor = fac,
                                                     S1 = full$S1[o, ], S1_lo = S1lo[o, ], S1_hi = S1hi[o, ], ST = full$ST[o, ], ST_lo = STlo[o, ], ST_hi = SThi[o, ],
                                                     row.names = NULL)))
}

#' Data-source influence on the calibrated (posterior) results
#'
#' Formal "leave-one-data-source-out" sensitivity of the SIR posterior: each
#' likelihood component (each NCRMP index, each MSY proxy, the catch-feasibility
#' constraint of each group) is removed in turn and the posterior is re-weighted.
#' Reports the shift of posterior median MMSY (log ratio) and the change in the
#' posterior 90% interval width for every focus group. This measures how much
#' each data source currently drives the calibrated answer.
#' @param res `ttm_results` with SIR
#' @param groups output groups (default focus groups)
#' @export
  data_influence <- function(res, groups = intersect(focus_groups(res$proj), res$proj$groups$group[as.logical(res$proj$groups$harvest_allowed)])) {
    if (is.null(res$sir)) stop("SIR results ('res$sir') are required for data_influence(). Run apply_sir() or enable SIR in run_ttm().")
    nll <- res$sir$nll
    if (is.null(res$stage1$log_is_correction)) {
      message("No importance-sampling correction ('res$stage1$log_is_correction') found; skipping proposal adjustment in data_influence().")
      lc <- rep(0, nrow(nll))
    } else {
      lc <- res$stage1$log_is_correction
    }
    MM <- res$stage1$MMSY_ref[, groups, drop = FALSE]
    wfun <- function(tot) { lw <- -(tot - min(tot)); ps <- psis_smooth(lw); w <- exp(ps$lw - max(ps$lw)); w / sum(w) }
    base_tot <- rowSums(nll) - lc; w0 <- wfun(base_tot)
    summ <- function(w) t(apply(MM, 2, function(x) .wquantile(x, w, c(0.05, 0.5, 0.95))))
    b0 <- summ(w0)
    comps <- colnames(nll)
    # collapse per-index columns by data source
    src <- ifelse(grepl("^NCRMP_abs_", comps), sub("^NCRMP_abs_", "NCRMP survey: ", comps),
                  ifelse(grepl("^anchor_", comps), sub("^anchor_", "NCRMP survey (anchoring residual): ", comps),
                         ifelse(grepl("^trend_", comps), sub("^trend_", "Survey trends (recruitment deviations): ", comps),
                                ifelse(grepl("^feasibility_", comps), sub("^feasibility_", "Landings (catch feasibility): ", comps),
                                       ifelse(grepl("_(MSY_proxy|OFL|ABC|ACL)$", comps), paste("Assessment benchmark:", sub("_(MSY_proxy|OFL|ABC|ACL)$", "", comps)), comps)))))
    sets <- c(split(seq_along(comps), src),
              if (sum(grepl("^feasibility_", comps)) > 1) list(`Landings (catch feasibility): all groups` = grep("^feasibility_", comps)))
    do.call(rbind, lapply(names(sets), function(s) {
      keep <- !seq_along(comps) %in% sets[[s]]
      w <- wfun(rowSums(nll[, keep, drop = FALSE]) - lc)
      b <- summ(w)
      data.frame(data_source = s, group = groups,
                 shift_median_log = round(log(b[, 2] / b0[, 2]), 3),
                 width_ratio = round((b[, 3] - b[, 1]) / (b0[, 3] - b0[, 1]), 3),
                 ess_without = round(1 / sum(w^2), 1), row.names = NULL)
    }))
  }
