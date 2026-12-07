# ==============================================================================
# Parameter draws for Monte Carlo uncertainty propagation
# ==============================================================================

#' Lognormal draw with given arithmetic mean and CV
#' @param n number of draws
#' @param mean arithmetic mean (recycled)
#' @param cv coefficient of variation (recycled; 0 returns `mean`)
#' @export
rlnorm_cv <- function(n, mean, cv) {
  mean <- rep_len(mean, n); cv <- rep_len(cv, n)
  if (any(is.na(mean) | !is.finite(mean))) {
    stop("rlnorm_cv() received missing or non-finite 'mean'. Provide explicit values in your input table or settings before drawing parameters.")
  }
  if (any(is.na(cv) | !is.finite(cv) | cv < 0)) {
    stop("rlnorm_cv() received missing, negative, or non-finite 'cv'. Provide a non-negative CV (>= 0) in your input table or settings.")
  }
  sdlog <- sqrt(log(1 + cv^2))
  out <- mean * exp(stats::rnorm(n, 0, sdlog) - sdlog^2 / 2)
  out[cv == 0] <- mean[cv == 0]
  out
}

#' Beta draw on (0,1) with given mean and CV (falls back to the mean if infeasible)
#' @inheritParams rlnorm_cv
#' @export
rbeta_cv <- function(n, mean, cv) {
  mean <- rep_len(mean, n); cv <- rep_len(cv, n)
  if (any(is.na(mean) | !is.finite(mean))) {
    stop("rbeta_cv() received missing or non-finite 'mean'. Provide explicit values in your input table or settings before drawing parameters.")
  }
  if (any(is.na(cv) | !is.finite(cv) | cv < 0)) {
    stop("rbeta_cv() received missing, negative, or non-finite 'cv'. Provide a non-negative CV (>= 0) in your input table or settings.")
  }
  out <- mean
  ok <- cv > 0 & mean > 0 & mean < 1
  if (any(ok)) {
    m <- mean[ok]; v <- (cv[ok] * m)^2
    max_v <- m * (1 - m)
    if (any(v >= max_v)) {
      stop("rbeta_cv() variance (cv*mean)^2 exceeds maximum possible variance mean*(1-mean) on (0, 1). Lower 'cv' or adjust 'mean' in your input CSV or 'settings.csv'.")
    }
    k <- m * (1 - m) / v - 1
    out[ok] <- stats::rbeta(sum(ok), m * k, (1 - m) * k)
  }
  out
}

.rdirichlet_rows <- function(P, conc) {
  if (is.null(conc) || is.na(conc) || !is.finite(conc) || conc <= 0) {
    stop("Missing or non-positive 'diet_concentration' in 'settings.csv'. Add a row with key='diet_concentration' (> 0) to 'settings.csv'.")
  }
  out <- P
  for (i in seq_len(nrow(P))) {
    a <- P[i, ] * conc
    x <- ifelse(a > 0, stats::rgamma(length(a), shape = a), 0)
    out[i, ] <- x / sum(x)
  }
  out
}

#' Build one parameter set
#'
#' @param proj a validated `ttm_project`.
#' @param stochastic if FALSE returns the deterministic (mean) parameter set.
#' @return a list of parameter vectors/matrices consumed by [simulate_ttm()].
#' @export
draw_parameters <- function(proj, stochastic = TRUE) {
  h <- proj$habitats; g <- proj$groups; st <- proj$settings
  nh <- nrow(h); ng <- nrow(g)
  cv0 <- function(x) if (isTRUE(stochastic)) x else rep(0, length(x))
  par <- list()
  par$area   <- setNames(rlnorm_cv(nh, h$area_km2, cv0(h$area_cv)), h$habitat)
  par$npp    <- setNames(rlnorm_cv(nh, h$npp_t_C_km2_yr, cv0(h$npp_cv)), h$habitat)
  par$fwf    <- setNames(if (isTRUE(stochastic)) rbeta_cv(nh, h$food_web_fraction, h$food_web_fraction_cv)
                         else h$food_web_fraction, h$habitat)
  par$tte    <- setNames(if (isTRUE(stochastic)) rbeta_cv(nh, h$tte, h$tte_cv) else h$tte, h$habitat)
  .require_setting(st, "c_to_ww")
  .require_setting(st, "c_to_ww_cv")
  par$c_to_ww <- rlnorm_cv(1, st$c_to_ww, cv0(st$c_to_ww_cv))
  
  # ---- life history: coupled (m_nat, x_msy, bmsy_k) draws ------------------
  par$m_nat  <- setNames(rlnorm_cv(ng, g$m_nat, cv0(g$m_nat_cv)), g$group)
  par$x_msy  <- setNames(if (isTRUE(stochastic)) rbeta_cv(ng, g$x_msy, g$x_msy_cv) else g$x_msy, g$group)
  par$bmsy_k <- setNames(g$bmsy_k, g$group)
  lhd <- proj$life_history_draws
  if (!is.null(lhd) && nrow(lhd)) {
    .require_cols(lhd, c("group", "M", "x_msy", "bmsy_k"), "life_history_draws.csv")
    for (gi in intersect(unique(lhd$group), g$group)) {
      sub <- lhd[lhd$group == gi, , drop = FALSE]
      if (any(is.na(sub$M) | is.na(sub$x_msy) | is.na(sub$bmsy_k))) {
        stop("Missing M, x_msy, or bmsy_k in 'life_history_draws.csv' for group '", gi,
             "'. Supply complete rows in 'life_history_draws.csv'.")
      }
      if (isTRUE(stochastic)) {
        row <- sub[sample.int(nrow(sub), 1), ]
        par$m_nat[[gi]]  <- row$M
        par$x_msy[[gi]]  <- row$x_msy
        par$bmsy_k[[gi]] <- row$bmsy_k
      } else {
        par$m_nat[[gi]]  <- mean(sub$M)
        par$x_msy[[gi]]  <- mean(sub$x_msy)
        par$bmsy_k[[gi]] <- stats::median(sub$bmsy_k)
      }
    }
  } else {
    message("No 'life_history_draws.csv' data available; using 'groups.csv' parameters directly.")
  }
  
  par$init_depletion <- setNames(if (isTRUE(stochastic)) rbeta_cv(ng, g$init_depletion, g$init_depletion_cv)
                                 else g$init_depletion, g$group)
  par$partition_value <- setNames(rlnorm_cv(ng, g$partition_value, cv0(g$partition_cv)), g$group)
  fb <- g$partition_method == "fixed_biomass"
  par$B0_fixed <- setNames(rep(NA_real_, ng), g$group)
  if (any(fb)) {
    .require_cols(g, c("B0_fixed_t", "B0_fixed_cv"), "groups.csv", "partition_method='fixed_biomass'")
    par$B0_fixed[fb] <- rlnorm_cv(sum(fb), g$B0_fixed_t[fb], cv0(g$B0_fixed_cv[fb]))
  }
  par$diet <- if (isTRUE(stochastic)) {
    .require_setting(st, "diet_concentration", "required for stochastic diet draws")
    .rdirichlet_rows(proj$diet_matrix, st$diet_concentration)
  } else {
    proj$diet_matrix
  }
  .require_setting(st, "catch_expansion")
  .require_setting(st, "catch_expansion_cv")
  par$catch_expansion <- rlnorm_cv(1, st$catch_expansion, cv0(st$catch_expansion_cv))
  if (any(h$quality_model == "coral")) {
    .require_setting(st, "bleach_mort_per_dhw", "required when any habitat uses quality_model='coral'")
    .require_setting(st, "bleach_mort_cv", "required when any habitat uses quality_model='coral'")
    .require_setting(st, "coral_growth", "required when any habitat uses quality_model='coral'")
    .require_setting(st, "coral_growth_cv", "required when any habitat uses quality_model='coral'")
    par$bleach_mort_per_dhw <- rlnorm_cv(1, st$bleach_mort_per_dhw, cv0(st$bleach_mort_cv))
    par$coral_growth <- rlnorm_cv(1, st$coral_growth, cv0(st$coral_growth_cv))
  }
  er <- proj$env_response
  if (!is.null(er) && nrow(er)) {
    # thermal_performance rows have no sensitivity (the curve is set by t_opt and t_width)
    par$env_sens <- rep(NA_real_, nrow(er))
    use <- er$type != "thermal_performance"
    if (any(use))
      par$env_sens[use] <- rlnorm_cv(sum(use), abs(er$sensitivity[use]), cv0(er$sensitivity_cv[use])) *
        sign(er$sensitivity[use])
  } else {
    message("No 'env_response.csv' data available; skipping environmental sensitivity draws.")
  }
  
  # ---- observation error in data inputs ------------------------------------
  # covariates: value ~ N(value, sd) for rows with an `sd` column
  ec <- proj$env_covariates
  if (isTRUE(stochastic) && !is.null(ec) && "sd" %in% names(ec) && any(ec$sd > 0, na.rm = TRUE)) {
    if (any(is.na(ec$sd))) {
      stop("Missing 'sd' values in 'env_covariates.csv'. Supply explicit 'sd' values in 'env_covariates.csv'.")
    }
    ec$value <- ec$value + stats::rnorm(nrow(ec), 0, ec$sd)
    if ("lower" %in% names(ec)) ec$value <- pmax(ec$value, ec$lower, na.rm = TRUE)
    if (any(h$quality_model == "coral")) {
      .require_setting(st, "dhw_variable", "required for non-negativity check on DHW covariate")
      nonneg <- ec$variable %in% c(st$dhw_variable, "coral_cover") | grepl("npp|chl|cover", ec$variable)
      ec$value[nonneg] <- pmax(ec$value[nonneg], 0)
    }
    par$env_covariates <- ec
  }
  # landings and effort: lognormal observation error per row (cv column or setting)
  L <- proj$landings
  if (!is.null(L) && nrow(L)) {
    .require_setting(st, "landings_cv")
    lcv <- if ("cv" %in% names(L)) ifelse(is.na(L$cv), st$landings_cv, L$cv) else rep(st$landings_cv, nrow(L))
    par$landings_mult <- if (isTRUE(stochastic)) rlnorm_cv(nrow(L), 1, lcv) else rep(1, nrow(L))
  } else {
    message("No 'landings.csv' data available; skipping landings observation multipliers.")
  }
  E <- proj$effort
  if (!is.null(E) && nrow(E)) {
    .require_setting(st, "effort_cv")
    ecv <- if ("cv" %in% names(E)) ifelse(is.na(E$cv), st$effort_cv, E$cv) else rep(st$effort_cv, nrow(E))
    par$effort_mult <- if (isTRUE(stochastic)) rlnorm_cv(nrow(E), 1, ecv) else rep(1, nrow(E))
  } else {
    message("No 'effort.csv' data available; skipping effort observation multipliers.")
  }
  # disturbance intensities
  dd <- proj$disturbances
  if (!is.null(dd) && nrow(dd)) {
    .require_cols(dd, "intensity_cv", "disturbances.csv")
    if (any(is.na(dd$intensity_cv))) {
      stop("Missing 'intensity_cv' in 'disturbances.csv'. Add explicit 'intensity_cv' values to 'disturbances.csv'.")
    }
    .require_setting(st, "disturbance_loss_cv")
    par$dist_intensity_mult <- if (isTRUE(stochastic)) rlnorm_cv(nrow(dd), 1, dd$intensity_cv) else rep(1, nrow(dd))
    par$dist_loss_mult <- rlnorm_cv(1, 1, cv0(st$disturbance_loss_cv))
  } else {
    message("No 'disturbances.csv' data available; skipping disturbance intensity and loss multipliers.")
  }
  # habitat preferences, immigration
  .require_setting(st, "pref_cv")
  par$pref <- proj$pref_matrix
  if (isTRUE(stochastic) && st$pref_cv > 0)
    par$pref[] <- proj$pref_matrix * rlnorm_cv(length(proj$pref_matrix), 1, st$pref_cv)
  if ("immigration_cv" %in% names(g)) {
    if (any(is.na(g$immigration_cv))) {
      stop("Missing 'immigration_cv' in 'groups.csv'. Add 'immigration_cv' values for all groups in 'groups.csv'.")
    }
    par$immigration <- setNames(rlnorm_cv(ng, g$immigration_t, cv0(g$immigration_cv)), g$group)
  } else {
    par$immigration <- setNames(g$immigration_t, g$group)
  }
  
  # reported-landings conversion to model (live/soft-tissue) weight, e.g. cleaned conch meat
  par$landings_conv <- setNames(rep(1, ng), g$group)
  if ("landings_conversion" %in% names(g)) {
    lc_use <- !is.na(g$landings_conversion)
    if (any(lc_use)) {
      .require_cols(g, "landings_conversion_cv", "groups.csv", "landings_conversion is specified")
      if (any(is.na(g$landings_conversion_cv[lc_use]))) {
        stop("Missing 'landings_conversion_cv' in 'groups.csv' for group(s) with 'landings_conversion': ",
             paste(g$group[lc_use & is.na(g$landings_conversion_cv)], collapse = ", "),
             ". Add 'landings_conversion_cv' in 'groups.csv'.")
      }
      par$landings_conv[lc_use] <- rlnorm_cv(sum(lc_use), g$landings_conversion[lc_use], cv0(g$landings_conversion_cv[lc_use]))
    }
  }
  # depensation (Allee) threshold as a fraction of K
  par$allee <- setNames(rep(0, ng), g$group)
  if ("allee_threshold" %in% names(g)) {
    al_use <- !is.na(g$allee_threshold)
    if (any(al_use)) {
      .require_cols(g, "allee_threshold_cv", "groups.csv", "allee_threshold is specified")
      if (any(is.na(g$allee_threshold_cv[al_use]))) {
        stop("Missing 'allee_threshold_cv' in 'groups.csv' for group(s) with 'allee_threshold': ",
             paste(g$group[al_use & is.na(g$allee_threshold_cv)], collapse = ", "),
             ". Add 'allee_threshold_cv' in 'groups.csv'.")
      }
      par$allee[al_use] <- rlnorm_cv(sum(al_use), g$allee_threshold[al_use], cv0(g$allee_threshold_cv[al_use]))
    }
  }
  par$open_rec <- setNames(rep(0, ng), g$group)
  if ("open_recruitment" %in% names(g)) {
    or_use <- !is.na(g$open_recruitment)
    if (any(or_use)) {
      .require_cols(g, "open_recruitment_cv", "groups.csv", "open_recruitment is specified")
      if (any(is.na(g$open_recruitment_cv[or_use]))) {
        stop("Missing 'open_recruitment_cv' in 'groups.csv' for group(s) with 'open_recruitment': ",
             paste(g$group[or_use & is.na(g$open_recruitment_cv)], collapse = ", "),
             ". Add 'open_recruitment_cv' in 'groups.csv'.")
      }
      par$open_rec[or_use] <- if (isTRUE(stochastic)) {
        rbeta_cv(sum(or_use), g$open_recruitment[or_use], g$open_recruitment_cv[or_use])
      } else {
        g$open_recruitment[or_use]
      }
    }
  }
  if (!is.null(st$ghost_efficiency) && !is.na(st$ghost_efficiency) && st$ghost_efficiency > 0) {
    .require_setting(st, "ghost_efficiency_cv", "required when ghost_efficiency is set")
    par$ghost_eff <- rlnorm_cv(1, st$ghost_efficiency, cv0(st$ghost_efficiency_cv))
  }
  if (!is.null(st$herbivory_elasticity) && !is.na(st$herbivory_elasticity) && st$herbivory_elasticity > 0) {
    .require_setting(st, "herbivory_elasticity_cv", "required when herbivory_elasticity is set")
    par$herbivory_elasticity <- rlnorm_cv(1, st$herbivory_elasticity, cv0(st$herbivory_elasticity_cv))
  }
  par$process_dev_seed <- if (isTRUE(stochastic)) sample.int(.Machine$integer.max, 1) else NA_integer_
  par$rec_dev <- if (isTRUE(stochastic)) draw_rec_devs(proj) else NULL   # AR(1) recruitment deviations (prior)
  par$stochastic <- isTRUE(stochastic)
  par
}

#' Trophic level of each group implied by its diet
#'
#' TL_i = 1 + sum_k DC_ik * TL_k where pool TL_k = 1..4.
#' @param diet group x pool diet matrix (rows sum to 1).
#' @export
group_trophic_level <- function(diet) {
  tl_pool <- as.numeric(sub(".*TL", "", colnames(diet)))
  1 + as.vector(diet %*% tl_pool)
}
