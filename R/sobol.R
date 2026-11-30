# ==============================================================================
# Formal variance-based global sensitivity analysis (Sobol' indices)
# ==============================================================================
# Inputs are grouped into FACTORS that correspond to data sources (e.g., "benthic
# NPP measurements", "biomass surveys", "landings and expansion factor"). Each
# factor's sampled components are swapped between two independent Monte Carlo
# matrices A and B (the "radial"/Saltelli design for grouped factors; Jacques et
# al. 2006). For N base samples and k factors the design needs N (k + 2) model runs.
#   First-order index  S_k  = E[f(B) (f(AB_k) - f(A))] / V          (Saltelli et al. 2010)
#   Total-order index  ST_k = E[(f(A) - f(AB_k))^2] / (2 V)         (Jansen 1999)
# where AB_k is A with factor k taken from B. S_k is the share of output variance
# that factor k explains alone (the expected variance reduction if it were known
# exactly); ST_k includes all its interactions (the variance left if everything
# EXCEPT factor k were known). Confidence intervals by bootstrap over base samples.
# Outputs are log reference-year MMSY of each group and of the total, so indices
# describe relative (multiplicative) uncertainty.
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
    benthic_npp        = list(list(el = "npp", idx = ben)),
    pelagic_npp        = list(list(el = "npp", idx = pel)),
    transfer_efficiency = list(list(el = "tte")),
    food_web_fraction  = list(list(el = "fwf")),
    carbon_conversion  = list(list(el = "c_to_ww")),
    habitat_areas      = list(list(el = "area")),
    biomass_fmp        = list(list(el = "partition_value", idx = fmp)),
    biomass_competitors = list(list(el = "partition_value", idx = comp)),
    production_biomass = list(list(el = "pb")),
    natural_mortality  = list(list(el = "m_nat")),
    life_history_x     = list(list(el = "x_msy")),
    diet               = list(list(el = "diet")),
    habitat_preference = list(list(el = "pref")),
    landings           = list(list(el = "landings_mult"), list(el = "catch_expansion")),
    environment        = list(list(el = "env_covariates"), list(el = "env_sens")),
    disturbance        = list(list(el = "dist_intensity_mult"), list(el = "dist_loss_mult"), list(el = "ghost_eff")),
    coral_herbivory    = list(list(el = "bleach_mort_per_dhw"), list(el = "coral_growth"), list(el = "herbivory_elasticity")),
    recruitment_supply = list(list(el = "open_rec"), list(el = "immigration")),
    initial_depletion  = list(list(el = "init_depletion")),
    process_error      = list(list(el = "process_dev_seed")))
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

.sobol_output <- function(proj, par, groups, years) {
  o <- simulate_ttm(proj, par, build_drivers(proj, "Baseline", par))
  mm <- colMeans(o$MMSY[years, , drop = FALSE])
  c(total = log(sum(mm[groups])), setNames(log(pmax(mm[groups], 1e-9)), groups))
}

#' Sobol' first- and total-order sensitivity indices by data-source factor
#'
#' @param proj a `ttm_project`
#' @param N number of base samples (model runs = N x (k + 2))
#' @param factors factor definition, default [sobol_factors()]
#' @param groups output groups (default: focus groups)
#' @param n_boot bootstrap replicates for 90% intervals
#' @param cores parallel cores (Unix)
#' @param seed random seed
#' @return data frame output, factor, S1, S1_lo, S1_hi, ST, ST_lo, ST_hi, plus attribute `runs`
#' @export
sobol_analysis <- function(proj, N = 500, factors = sobol_factors(proj), groups = NULL, n_boot = 200,
                           cores = if (is.null(proj$settings$cores)) 1 else proj$settings$cores, seed = 2026) {
  if (is.null(groups)) groups <- intersect(focus_groups(proj), proj$groups$group[proj$groups$harvest_allowed])
  st <- proj$settings
  years <- as.character(seq(st$hist_end - st$ref_years + 1, st$hist_end))
  k <- length(factors)
  old_kind <- RNGkind()[1]; RNGkind("L'Ecuyer-CMRG"); on.exit(RNGkind(old_kind), add = TRUE)
  set.seed(seed); s0 <- get(".Random.seed", envir = .GlobalEnv)
  streams <- vector("list", 2 * N); for (i in seq_along(streams)) { streams[[i]] <- s0; s0 <- parallel::nextRNGStream(s0) }
  one <- function(j) {
    assign(".Random.seed", streams[[j]], envir = .GlobalEnv); A <- draw_parameters(proj, TRUE)
    assign(".Random.seed", streams[[N + j]], envir = .GlobalEnv); B <- draw_parameters(proj, TRUE)
    fa <- .sobol_output(proj, A, groups, years); fb <- .sobol_output(proj, B, groups, years)
    fab <- vapply(names(factors), function(f) .sobol_output(proj, .swap_factor(A, B, factors[[f]]), groups, years), numeric(length(fa)))
    list(fa = fa, fb = fb, fab = fab)
  }
  res <- if (cores > 1 && .Platform$OS.type != "windows")
    parallel::mclapply(seq_len(N), one, mc.cores = cores, mc.preschedule = TRUE) else lapply(seq_len(N), one)
  ok <- !vapply(res, inherits, logical(1), "try-error")
  res <- res[ok]; n <- length(res)
  outs <- names(res[[1]]$fa)
  FA <- t(vapply(res, function(r) r$fa, numeric(length(outs)))); FB <- t(vapply(res, function(r) r$fb, numeric(length(outs))))
  FAB <- array(NA_real_, c(n, length(outs), k), dimnames = list(NULL, outs, names(factors)))
  for (i in seq_len(n)) FAB[i, , ] <- res[[i]]$fab
  est <- function(ii) {
    V <- apply(rbind(FA[ii, , drop = FALSE], FB[ii, , drop = FALSE]), 2, stats::var)
    S1 <- sapply(names(factors), function(f) colMeans(FB[ii, , drop = FALSE] * (FAB[ii, , f] - FA[ii, , drop = FALSE])) / V)
    ST <- sapply(names(factors), function(f) colMeans((FA[ii, , drop = FALSE] - FAB[ii, , f])^2) / (2 * V))
    list(S1 = matrix(S1, length(outs), dimnames = list(outs, names(factors))), ST = matrix(ST, length(outs), dimnames = list(outs, names(factors))))
  }
  full <- est(seq_len(n))
  set.seed(seed + 1)
  boots <- lapply(seq_len(n_boot), function(b) est(sample.int(n, n, replace = TRUE)))
  q <- function(which, p) apply(simplify2array(lapply(boots, `[[`, which)), c(1, 2), stats::quantile, p, na.rm = TRUE)
  S1lo <- q("S1", 0.05); S1hi <- q("S1", 0.95); STlo <- q("ST", 0.05); SThi <- q("ST", 0.95)
  out <- do.call(rbind, lapply(outs, function(o) data.frame(output = o, factor = names(factors),
    S1 = full$S1[o, ], S1_lo = S1lo[o, ], S1_hi = S1hi[o, ], ST = full$ST[o, ], ST_lo = STlo[o, ], ST_hi = SThi[o, ],
    row.names = NULL)))
  attr(out, "runs") <- n * (k + 2)
  attr(out, "output_cv") <- apply(rbind(FA, FB), 2, stats::sd)
  out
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
data_influence <- function(res, groups = intersect(focus_groups(res$proj), res$proj$groups$group[res$proj$groups$harvest_allowed])) {
  if (is.null(res$sir)) stop("SIR results required")
  nll <- res$sir$nll; lc <- res$stage1$log_is_correction; if (is.null(lc)) lc <- rep(0, nrow(nll))
  MM <- res$stage1$MMSY_ref[, groups, drop = FALSE]
  wfun <- function(tot) { lw <- -(tot - min(tot)); ps <- psis_smooth(lw); w <- exp(ps$lw - max(ps$lw)); w / sum(w) }
  base_tot <- rowSums(nll) - lc; w0 <- wfun(base_tot)
  summ <- function(w) t(apply(MM, 2, function(x) .wquantile(x, w, c(0.05, 0.5, 0.95))))
  b0 <- summ(w0)
  comps <- colnames(nll)
  # collapse per-index columns by data source
  src <- ifelse(grepl("^NCRMP_abs_", comps), sub("^NCRMP_abs_", "NCRMP survey: ", comps),
         ifelse(grepl("^feasibility_", comps), "Landings (catch feasibility, all groups)",
         ifelse(grepl("MSY_proxy|OFL", comps), paste("Assessment benchmark:", sub("_.*", "", comps)), comps)))
  do.call(rbind, lapply(unique(src), function(s) {
    keep <- src != s
    w <- wfun(rowSums(nll[, keep, drop = FALSE]) - lc)
    b <- summ(w)
    data.frame(data_source = s, group = groups,
               shift_median_log = round(log(b[, 2] / b0[, 2]), 3),
               width_ratio = round((b[, 3] - b[, 1]) / (b0[, 3] - b0[, 1]), 3),
               ess_without = round(1 / sum(w^2), 1), row.names = NULL)
  }))
}
