# ==============================================================================
# Core annual trophic-transfer simulation
# ==============================================================================
# Per year t:
#   1. Habitat state      A_h(t), Q_h(t) (coral cover dynamics or covariate)
#   2. Primary production P1_h(t) = A_h * NPP_h * idx_h(t) * dist_h(t)
#                                    * Q_h^elasticity * fwf_h * c_to_ww    [t WW/yr]
#   3. Energy pools       E_h,1 = P1_h ; E_h,k+1 = TTE_h * (E_h,k - R_h,k)
#                         (R = last-year catch removed from the TL it was produced at)
#   4. Partitioning       share_i,h,k = w_i D_i,k pref_i,h / sum_j(w_j D_j,k pref_j,h)
#                         P_i = sum_h,k TTE_h * share_i,h,k * E_h,k
#   5. Carrying capacity  K_i = P_i * env_i / M_i * Qbar_i^refuge_i * N_i^nu_i
#                         (M = natural mortality, default P/B; N = nursery-habitat index)
#   6. Reference point    MMSY_i = x_i * M_i * K_i   (Gulland 1971: x = 0.5; group x from
#                         per-recruit theory, see life_history_xmsy())
#   7. Biomass dynamics   dB/dt = (1-phi) g(B) + phi 2xM (K s_t - B) - C - G + I
#                         g = Pella-Tomlinson production with MSY = x M K and B_MSY/K = bmsy_k
#                         (Schaefer when bmsy_k = 0.5); phi = open-recruitment fraction, s_t supply index;
#                         G = unaccounted ghost-trap mortality after trap losses. Optional depensation:
#                         g scaled by min(1, (B/K) / theta) (critical biomass theta, fraction of K).
#                         Optional processes (open recruitment, nursery, refuge, coral dynamics,
#                         herbivory, ghost fishing, disturbances, immigration, process error,
#                         placeholder environmental effects) are OFF unless switched on
#                         (settings process_*; see R/processes.R).
#                         Exact logistic + exact linear sub-steps (`substeps`), catch removed
#                         after each sub-step, from the fishable (non-MPA) fraction only.
#      Recruitment: B is multiplied each year by 1 + min(1, M) (exp(d_t - sd^2/2) - 1),
#                         d_t = AR(1) recruitment deviation (see recruitment.R)
#   8. Feedbacks          coral recovery scales with herbivore grazing (B/K0)^gamma
#                         (Mumby et al. 2006); projected effort can respond to catch rates.
# ==============================================================================

.tl_weights <- function(tl) {
  # split a fractional trophic level into weights on integer pools 1..4
  W <- matrix(0, length(tl), 4)
  tl <- pmin(pmax(tl, 1), 4)
  lo <- floor(tl); hi <- pmin(lo + 1, 4); f <- tl - lo
  for (i in seq_along(tl)) { W[i, lo[i]] <- W[i, lo[i]] + (1 - f[i]); if (f[i] > 0) W[i, hi[i]] <- W[i, hi[i]] + f[i] }
  W
}

.base_weights <- function(proj, par) {
  g <- proj$groups
  w <- numeric(nrow(g))
  for (i in seq_len(nrow(g))) {
    pm <- g$partition_method[i]
    pv <- par$partition_value[i]
    mn <- par$m_nat[i]
    if (pm %in% c("biomass", "catch_proportion", "landings_proportion", "weight") &&
        (is.na(pv) || !is.finite(pv))) {
      stop("Missing 'partition_value' in 'groups.csv' for group '", g$group[i],
           "' with partition_method='", pm, "'. Add a numeric 'partition_value' in 'groups.csv'.")
    }
    w[i] <- switch(pm,
                   uniform_pb = mn,
                   biomass = pv * mn,
                   catch_proportion = pv * mn,
                   landings_proportion = pv * mn,
                   weight = pv,
                   fixed_biomass = mn,
                   stop("Unknown 'partition_method' ('", pm, "') in 'groups.csv' for group '", g$group[i], "'."))
  }
  if (any(!is.finite(w) | w <= 0)) {
    stop("Non-positive or non-finite base demand weights computed for group(s): ",
         paste(g$group[!is.finite(w) | w <= 0], collapse = ", "),
         ". Check 'm_nat' and 'partition_value' in 'groups.csv'.")
  }
  setNames(w, g$group)
}

# Group production (t WW/yr) given pools, weights, diet and preferences
.group_production <- function(Eb, Ep, tte_b, tte_p, w, D, HP) {
  ng <- length(w); P <- numeric(ng)
  bcols <- 1:4; pcols <- 5:8
  for (k in 1:4) {
    # benthic: ng x nb demand
    dk <- (w * D[, bcols[k]]) * HP
    cs <- colSums(dk)
    ok <- cs > 0
    if (any(ok)) P <- P + as.vector(dk[, ok, drop = FALSE] %*%
                                      (tte_b[ok] * Eb[ok, k] / cs[ok]))
    dp <- w * D[, pcols[k]]
    s <- sum(dp)
    if (s > 0 && length(Ep)) P <- P + tte_p * Ep[k] * dp / s
  }
  P
}

.logistic_step <- function(B, r, K, dt) {
  # exact solution of dB/dt = r B (1 - B/K) over dt (K held constant within step)
  e <- exp(-r * dt)
  K / (1 + (K / pmax(B, 1e-12) - 1) * e)
}

.pt_step <- function(B, K, rho, n, dt) {
  # exact solution of Pella-Tomlinson production with MSY = x M K (K constant within step):
  # y = (B/K)^(1-n) obeys dy/dt = -rho (y - 1), rho = n^(n/(n-1)) x M  (n = 2: logistic, rho = r)
  e1 <- 1 - n
  y <- (pmax(B, 1e-12) / K)^e1
  y <- 1 + (y - 1) * exp(-rho * dt)
  K * pmax(y, 1e-12)^(1 / e1)
}

.pools <- function(P1, tte, R) {
  # P1: vector (habitats); tte: vector; R: habitats x 4 removals
  E <- matrix(0, length(P1), 4)
  E[, 1] <- P1
  for (k in 1:3) E[, k + 1] <- tte * pmax(0, E[, k] - R[, k])
  E
}

#' Simulate one parameter set under one scenario
#'
#' @param proj validated `ttm_project`
#' @param par parameter list from [draw_parameters()]
#' @param drv drivers from [build_drivers()]
#' @param q optional catchability matrix (gear x group); if NULL it is
#'   estimated from the historical period.
#' @param mp optional management procedure for closed-loop simulation: a
#'   function `mp(year, state)` called at the start of every projection year
#'   that returns an effort multiplier per gear (see [run_mse()]).
#' @return list of year x group (and year x habitat / year x gear x group) matrices.
#' @export
simulate_ttm <- function(proj, par, drv, q = NULL, mp = NULL) {
  st <- proj$settings; h <- proj$habitats; g <- proj$groups
  years <- proj$years; yc <- as.character(years); ny <- length(years)
  hist_end <- .require_setting(st, "hist_end")
  ng <- nrow(g); gn <- g$group
  bi <- which(h$type == "benthic"); pi_ <- which(h$type == "pelagic")
  bn <- h$habitat[bi]
  D <- par$diet
  HP <- (if (!is.null(par$pref)) par$pref else proj$pref_matrix)[, bn, drop = FALSE]
  tl <- group_trophic_level(D); names(tl) <- gn
  WTL <- .tl_weights(tl)
  bfrac <- rowSums(D[, 1:4, drop = FALSE])
  x <- par$x_msy
  mnat <- par$m_nat
  bmsy_k <- if (!is.null(par$bmsy_k)) {
    par$bmsy_k
  } else {
    .require_cols(g, "bmsy_k", "groups.csv", "required when par$bmsy_k is not supplied")
    g$bmsy_k
  }
  if (any(is.na(bmsy_k) | !is.finite(bmsy_k))) {
    stop("Missing 'bmsy_k' in 'groups.csv' for group(s): ",
         paste(g$group[is.na(bmsy_k) | !is.finite(bmsy_k)], collapse = ", "),
         ". Add 'bmsy_k' values in 'groups.csv'.")
  }
  nshape <- pt_shape(bmsy_k)
  r <- nshape^(nshape / (nshape - 1)) * x * mnat     # = 4 x M for the Schaefer shape
  phi <- if (!is.null(par$open_rec)) {
    par$open_rec
  } else if ("open_recruitment" %in% names(g)) {
    ifelse(is.na(g$open_recruitment), 0, g$open_recruitment)
  } else {
    stop("Missing 'open_recruitment' in 'groups.csv' and 'open_rec' in parameter draw. Add 'open_recruitment' to 'groups.csv'.")
  }
  mu_open <- 2 * x * mnat
  allee <- if (!is.null(par$allee)) {
    par$allee
  } else if ("allee_threshold" %in% names(g)) {
    ifelse(is.na(g$allee_threshold), 0, g$allee_threshold)
  } else {
    stop("Missing 'allee_threshold' in 'groups.csv' and 'allee' in parameter draw. Add 'allee_threshold' to 'groups.csv'.")
  }
  any_allee <- any(allee > 0)
  gears <- proj$gear_names; nge <- length(gears)
  S <- .require_setting(st, "substeps")
  if (!is.finite(S) || S < 1) {
    stop("Invalid 'substeps' in 'settings.csv'. Set 'substeps' to an integer >= 1 in 'settings.csv'.")
  }
  env <- env_multipliers(proj, drv, par)
  if (isTRUE(par$stochastic) && !is.na(par$process_dev_seed)) {
    old <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
    set.seed(par$process_dev_seed)
    eps <- matrix(stats::rnorm(ny * ng), ny, ng) * rep(g$process_sd, each = ny)
    if (!is.null(old)) assign(".Random.seed", old, envir = .GlobalEnv)
  } else eps <- matrix(0, ny, ng)
  
  # ---- historical catch (t) by year x gear x group -------------------------
  conv_from <- if ("landings_conversion_from" %in% names(g)) setNames(g$landings_conversion_from, gn) else setNames(rep(NA, ng), gn)
  conv_fac <- function(grp, yr) {
    if (is.null(par$landings_conv)) return(1)
    f <- par$landings_conv[[grp]]; y0 <- conv_from[[grp]]
    if (is.na(y0) || yr >= y0) f else 1
  }
  Chist <- array(0, c(ny, max(1, nge), ng), dimnames = list(yc, if (nge) gears else "none", gn))
  L <- proj$landings
  if (!is.null(L) && nrow(L)) {
    .require_setting(st, "catch_expansion")
    L <- L[L$year %in% years & L$year <= hist_end, , drop = FALSE]
    for (j in seq_len(nrow(L))) {
      if (is.na(L$landings_lb[j]) || !is.finite(L$landings_lb[j])) {
        stop("Missing 'landings_lb' in 'landings.csv' on row ", j,
             " (year=", L$year[j], ", gear='", L$gear[j], "', group='", L$group[j],
             "'). Add a numeric 'landings_lb' value in 'landings.csv'.")
      }
      Chist[as.character(L$year[j]), L$gear[j], L$group[j]] <-
        Chist[as.character(L$year[j]), L$gear[j], L$group[j]] + lb_to_t(L$landings_lb[j]) * par$catch_expansion *
        (if (is.null(par$landings_mult)) 1 else par$landings_mult[j]) * conv_fac(L$group[j], L$year[j])
    }
  } else {
    message("No 'landings.csv' data found; skipping historical landings for scenario '", drv$scenario, "'.")
  }
  # ---- effort (relative) ---------------------------------------------------
  Eff <- matrix(1, ny, max(1, nge), dimnames = list(yc, if (nge) gears else "none"))
  if (!is.null(proj$effort) && nge) {
    .require_cols(proj$effort, c("year", "gear", "effort"), "effort.csv")
    ef <- proj$effort
    if (!is.null(par$effort_mult)) ef$effort <- ef$effort * par$effort_mult
    for (ge in gears) {
      e <- ef[ef$gear == ge, ]
      if (nrow(e)) {
        if (any(is.na(e$effort) | !is.finite(e$effort))) {
          stop("Missing 'effort' value in 'effort.csv' for gear '", ge,
               "'. Add numeric 'effort' values in 'effort.csv'.")
        }
        Eff[, ge] <- stats::approx(e$year, e$effort, xout = years, rule = 2)$y
      }
    }
  } else if (nge > 0) {
    message("No 'effort.csv' data found; skipping historical effort interpolation for scenario '", drv$scenario, "'.")
  }
  .require_setting(st, "q_years")
  hy <- years[years <= hist_end]
  qy <- utils::tail(hy, st$q_years)
  Eref <- colMeans(Eff[as.character(qy), , drop = FALSE])
  if (nge) for (t in which(years > hist_end)) Eff[t, ] <- Eref * drv$effort_mult[t, gears]
  eff_resp <- if (!is.null(drv$effort_response)) {
    drv$effort_response
  } else {
    .require_setting(st, "effort_response")
  }
  dyn <- setNames(rep(1, max(1, nge)), colnames(Eff))
  # no-take (MPA) fraction by habitat and the fishable fraction of each group
  closed <- if (!is.null(drv$closed)) {
    drv$closed
  } else {
    .require_cols(h, "closed_fraction", "habitats.csv")
    matrix(rep(h$closed_fraction, each = ny), ny, nrow(h), dimnames = list(yc, h$habitat))
  }
  # nursery habitats
  .require_cols(g, c("nursery_habitat", "nursery_dependence"), "groups.csv")
  nurs <- lapply(seq_len(ng), function(i) {
    v <- g$nursery_habitat[i]
    nd <- g$nursery_dependence[i]
    if (is.na(v) || trimws(v) == "") {
      if (!is.na(nd) && nd != 0) {
        stop("Group '", gn[i], "' in 'groups.csv' has 'nursery_dependence' = ", nd,
             " but 'nursery_habitat' is missing. Add 'nursery_habitat' in 'groups.csv' or set 'nursery_dependence' to 0.")
      }
      return(integer(0))
    }
    if (is.na(nd) || !is.finite(nd)) {
      stop("Missing 'nursery_dependence' in 'groups.csv' for group '", gn[i],
           "' with 'nursery_habitat' = '", v, "'. Add 'nursery_dependence' in 'groups.csv'.")
    }
    if (nd == 0) return(integer(0))
    hab_list <- strsplit(v, ";")[[1]]
    bad_h <- setdiff(hab_list, h$habitat)
    if (length(bad_h)) {
      stop("Unknown 'nursery_habitat' ('", paste(bad_h, collapse = ", "), "') for group '", gn[i],
           "' in 'groups.csv'. Match habitat names in 'habitats.csv'.")
    }
    match(hab_list, h$habitat)
  })
  nurs_ref <- rep(NA_real_, ng)
  # recruitment supply index for open populations
  supply <- matrix(1, ny, ng, dimnames = list(yc, gn))
  for (i in which(phi > 0)) {
    if (!"recruit_covariate" %in% names(g) || is.na(g$recruit_covariate[i]) || trimws(g$recruit_covariate[i]) == "") {
      stop("Group '", gn[i], "' has open recruitment > 0 in 'groups.csv' but 'recruit_covariate' is missing. Add 'recruit_covariate' in 'groups.csv'.")
    }
    v <- g$recruit_covariate[i]
    if (tolower(trimws(v)) == "none") next              # constant external supply (index 1)
    if (!v %in% colnames(drv$cov)) {
      stop("Recruitment covariate '", v, "' for group '", gn[i],
           "' was not found in 'env_covariates.csv'. Add rows for variable='", v, "' in 'env_covariates.csv'.")
    }
    z <- drv$cov[, v]
    supply[, i] <- pmax(0, z / mean(z[years <= hist_end]))
  }
  # herbivory - coral feedback
  herb <- if (is.null(st$herbivore_groups) || is.na(st$herbivore_groups) || trimws(as.character(st$herbivore_groups)) == "") {
    integer(0)
  } else {
    hg <- strsplit(as.character(st$herbivore_groups), ";")[[1]]
    bad_hg <- setdiff(hg, gn)
    if (length(bad_hg)) {
      stop("Unknown 'herbivore_groups' ('", paste(bad_hg, collapse = ", "),
           "') in 'settings.csv'. Use valid group names from 'groups.csv'.")
    }
    match(hg, gn)
  }
  gam_h <- if (!is.null(par$herbivory_elasticity)) {
    par$herbivory_elasticity
  } else if (!is.null(st$herbivory_elasticity) && !is.na(st$herbivory_elasticity)) {
    st$herbivory_elasticity
  } else {
    0
  }
  graze <- rep(NA_real_, ny); graze_ref <- NA_real_
  ghost_eff <- if (!is.null(par$ghost_eff)) {
    par$ghost_eff
  } else if (!is.null(st$ghost_efficiency) && !is.na(st$ghost_efficiency)) {
    st$ghost_efficiency
  } else {
    0
  }
  Fgear_prev <- NULL
  
  # ---- containers ----------------------------------------------------------
  mat <- function() matrix(NA_real_, ny, ng, dimnames = list(yc, gn))
  out <- list(B = mat(), K = mat(), K0 = mat(), BMSY = mat(), PB = mat(),
              P = mat(), P0 = mat(), MMSY = mat(), MMSY0 = mat(), C = mat(), F = mat())
  out$Cg <- array(0, dim(Chist), dimnames = dimnames(Chist))
  out$P1 <- matrix(NA_real_, ny, nrow(h), dimnames = list(yc, h$habitat))
  out$Q <- out$P1
  out$TL <- tl; out$bfrac <- bfrac
  out$fopen <- mat(); out$ghost <- mat(); out$nursery <- mat(); out$imm <- mat(); out$supply <- mat()
  out$eps <- eps; dimnames(out$eps) <- list(yc, gn)
  rec_on <- !is.null(par$rec_dev) && all(yc %in% rownames(par$rec_dev))
  if (rec_on) { rsd <- .rec_sd(proj); mrec <- pmin(1, mnat) }
  
  # ---- habitat quality state ----------------------------------------------
  Qstate <- h$init_quality
  cov <- drv$cov
  dhw_var <- if (any(h$quality_model == "coral")) {
    .require_setting(st, "dhw_variable", "required when any habitat uses quality_model='coral'")
  } else {
    NA_character_
  }
  obs_years <- function(v) {
    ec <- proj$env_covariates
    if (is.null(ec)) {
      message("No 'env_covariates.csv' data found; skipping observed covariate years for '", v, "'.")
      return(numeric(0))
    }
    if (is.na(v)) return(numeric(0))
    ec$year[ec$variable == v]
  }
  
  # ---- weights (with fixed-biomass calibration at first year, no fishing) --
  w <- .base_weights(proj, par)
  fixed <- which(g$partition_method == "fixed_biomass")
  Rzero_b <- matrix(0, length(bi), 4); Rzero_p <- matrix(0, length(pi_), 4)
  
  B <- NULL; Cprev <- rep(0, ng); fopen_ref <- NULL; cpue_ref <- NULL
  hist_target <- hist_taken <- max_short <- setNames(numeric(ng), gn)
  for (t in seq_len(ny)) {
    yr <- years[t]
    # 1. habitat state
    for (j in seq_len(nrow(h))) {
      qm <- h$quality_model[j]; v <- h$quality_covariate[j]
      if (qm == "coral") {
        if (yr <= hist_end && !is.na(v) && length(obs_years(v)) &&
            yr >= min(obs_years(v))) {
          Qstate[j] <- cov[t, v]
        } else if (t > 1) {
          cc <- Qstate[j]
          if (!dhw_var %in% colnames(cov)) {
            stop("Missing DHW covariate '", dhw_var, "' in 'env_covariates.csv' for coral bleaching dynamics in year ", yr,
                 ". Add rows for variable='", dhw_var, "' in 'env_covariates.csv'.")
          }
          dhw <- cov[t, dhw_var]
          bleach <- min(0.95, par$bleach_mort_per_dhw * max(0, dhw - st$bleach_dhw_threshold))
          cg <- if (!is.null(par$coral_growth)) par$coral_growth else .require_setting(st, "coral_growth")
          if (gam_h > 0 && yr > hist_end && is.finite(graze_ref) && t > 1 && is.finite(graze[t - 1]))
            cg <- cg * min(2, (graze[t - 1] / graze_ref)^gam_h)
          cc <- cc + cg * cc * (1 - cc / st$coral_max_cover)
          cc <- cc * (1 - bleach) * (1 - min(0.95, drv$coral_disease[t, j])) *
            (1 - drv$coral_loss[t, j])
          Qstate[j] <- max(1e-4, cc)
        }
        out$Q[t, j] <- Qstate[j] / h$quality_ref[j] * drv$quality_mult[t, j]
      } else if (qm == "covariate") {
        if (is.na(v) || !v %in% colnames(cov)) {
          stop("Covariate '", v, "' for habitat '", h$habitat[j],
               "' (quality_model='covariate') was not found in 'env_covariates.csv'. Add variable='", v, "' in 'env_covariates.csv'.")
        }
        out$Q[t, j] <- cov[t, v] / h$quality_ref[j] * drv$quality_mult[t, j]
      } else out$Q[t, j] <- drv$quality_mult[t, j]
    }
    Q <- pmax(out$Q[t, ], 1e-4)
    area <- par$area * drv$area_mult[t, ]
    # 2. primary production
    P1 <- area * par$npp * drv$npp_index[t, ] * drv$p1_mult[t, ] *
      Q^h$p1_quality_elasticity * par$fwf * par$c_to_ww
    out$P1[t, ] <- P1
    tte <- pmin(0.5, par$tte * drv$tte_mult[t, ])
    # 3. removals (previous-year catch) by habitat and TL
    use <- HP * rep(area[bi], each = ng); use <- use / pmax(rowSums(use), 1e-12)
    if (isTRUE(st$fishing_feedback)) {
      Rb <- t(use * (Cprev * bfrac)) %*% WTL
      Rp <- matrix(colSums((Cprev * (1 - bfrac)) * WTL), nrow = length(pi_), ncol = 4, byrow = TRUE)
    } else { Rb <- Rzero_b; Rp <- Rzero_p }
    Eb <- .pools(P1[bi], tte[bi], Rb); Ep <- if (length(pi_)) .pools(P1[pi_], tte[pi_], Rp)[1, ] else numeric(0)
    Eb0 <- .pools(P1[bi], tte[bi], Rzero_b); Ep0 <- if (length(pi_)) .pools(P1[pi_], tte[pi_], Rzero_p)[1, ] else numeric(0)
    tte_p <- if (length(pi_)) tte[pi_] else 0
    # 4. habitat refuge + environment multipliers
    Qbar <- ifelse(bfrac > 0, as.vector(use %*% Q[bi]), 1)
    hab_k <- Qbar^g$refuge_dependence
    envP <- env$production[t, ] * drv$prod_mult[t, ]
    #    calibrate fixed-biomass weights once so that K0 (first year) = B0_fixed
    if (t == 1 && length(fixed)) {
      kmult <- envP / mnat * hab_k * env$K[t, ]
      for (it in 1:100) {
        Pc <- .group_production(Eb0, Ep0, tte[bi], tte_p, w, D, HP)
        ratio <- par$B0_fixed[fixed] / pmax(Pc[fixed] * kmult[fixed], 1e-12)
        w[fixed] <- w[fixed] * ratio
        if (max(abs(ratio - 1)) < 1e-6) break
      }
      out$fixed_calibration_ratio <- ratio
    }
    P  <- .group_production(Eb, Ep, tte[bi], tte_p, w, D, HP)
    P0 <- .group_production(Eb0, Ep0, tte[bi], tte_p, w, D, HP)
    # 5. capacity
    # nursery-habitat index (area x quality of nursery habitats, relative to the first year)
    nmult <- rep(1, ng)
    for (i in which(lengths(nurs) > 0)) {
      ni <- sum(area[nurs[[i]]] * Q[nurs[[i]]])
      if (is.na(nurs_ref[i])) nurs_ref[i] <- ni
      nmult[i] <- (ni / max(nurs_ref[i], 1e-12))^g$nursery_dependence[i]
    }
    out$nursery[t, ] <- nmult
    K  <- pmax(P * envP / mnat * hab_k * env$K[t, ] * nmult, 1e-9)
    K0 <- pmax(P0 * envP / mnat * hab_k * env$K[t, ] * nmult, 1e-9)
    out$P[t, ] <- P * envP; out$P0[t, ] <- P0 * envP
    out$K[t, ] <- K; out$K0[t, ] <- K0
    out$BMSY[t, ] <- bmsy_k * K
    out$MMSY[t, ] <- x * mnat * K; out$MMSY0[t, ] <- x * mnat * K0
    if (t == 1) B <- par$init_depletion * K0
    # 6. catch + biomass dynamics
    imm_base <- if (!is.null(par$immigration)) {
      par$immigration
    } else {
      .require_cols(g, "immigration_t", "groups.csv", "required when par$immigration is not supplied")
      g$immigration_t
    }
    imm <- imm_base * drv$imm_mult[t, ]
    Bstart <- B
    fopen <- 1 - ifelse(bfrac > 0, bfrac * as.vector(use %*% closed[t, bi]), 0)
    out$fopen[t, ] <- fopen
    sup <- supply[t, ] * nmult
    # ghost fishing by traps lost in disturbances (unaccounted mortality, not landings)
    Fghost <- rep(0, ng)
    if (ghost_eff > 0 && !is.null(drv$ghost) && !is.null(Fgear_prev)) {
      for (ge in intersect(colnames(drv$ghost), rownames(Fgear_prev))) {
        L <- drv$ghost[t, ge]
        if (L > 0) Fghost <- Fghost + ghost_eff * min(3, L / max(0.05, 1 - L)) * Fgear_prev[ge, ]
      }
    }
    step_bio <- function(B, dt) {
      # optional depensation (process_allee): production x min(1, (B/K) / theta)
      dep <- if (any_allee) .depensation(B / K, allee) else 1
      B <- .pt_step(B, K, (1 - phi) * r * dep, nshape, dt)
      op <- phi > 0
      if (op_any) B[op] <- K[op] * sup[op] + (B[op] - K[op] * sup[op]) * exp(-phi[op] * mu_open[op] * dt)
      if (any_ghost) B * exp(-Fghost * dt) else B
    }
    any_ghost <- any(Fghost > 0); op_any <- any(phi > 0)
    if (yr <= hist_end) {
      Cg_target <- Chist[t, , , drop = FALSE][1, , ]
      if (is.null(dim(Cg_target))) Cg_target <- matrix(Cg_target, nrow = dim(Chist)[2], dimnames = list(dimnames(Chist)[[2]], gn))
      Ctot_target <- colSums(Cg_target)
      Ctake <- numeric(ng)
      for (s in seq_len(S)) {
        B <- step_bio(B, 1 / S)
        cs <- pmin(Ctot_target / S, 0.9 * fopen * B)
        B <- pmax(B - cs + imm / S, 1e-6 * K0)
        Ctake <- Ctake + cs
      }
      hist_target <- hist_target + Ctot_target; hist_taken <- hist_taken + Ctake
      ann_short <- ifelse(Ctot_target > 0, 1 - Ctake / Ctot_target, 0)
      max_short <- pmax(max_short, ann_short)
      scale <- ifelse(Ctot_target > 0, Ctake / Ctot_target, 0)
      out$Cg[t, , ] <- sweep(Cg_target, 2, scale, "*")
      out$C[t, ] <- Ctake
      out$F[t, ] <- Ctake / pmax((Bstart + B) / 2, 1e-9)
    } else {
      if (is.null(q)) q <- .estimate_q(out, Eff, years, qy, gears, gn)
      if (is.null(fopen_ref)) fopen_ref <- colMeans(out$fopen[as.character(qy), , drop = FALSE])
      # effort dynamics: effort responds to last year's catch rate relative to the reference years
      if (eff_resp != 0 && nge && t > 1) {
        cpue_prev <- rowSums(matrix(out$Cg[t - 1, , ], nrow = nge)) / pmax(Eff[t - 1, ], 1e-12)
        dyn <- pmin(3, pmax(0.2, dyn * (pmax(cpue_prev, 1e-12) / pmax(cpue_ref, 1e-12))^eff_resp))
        Eff[t, ] <- Eff[t, ] * dyn
      }
      if (is.function(mp)) {
        em <- mp(yr, list(t = t, years = years, out = out, B = B, K = K, MMSY = out$MMSY[t, ], Eff = Eff,
                          Eref = Eref, gears = gears, groups = g, q = q, hist_end = hist_end))
        if (!is.null(em)) Eff[t, ] <- Eff[t, ] * em[colnames(Eff)]
      }
      Fg <- q * Eff[t, ]  # gear x group
      Fg <- sweep(Fg, 2, fopen / pmax(fopen_ref, 1e-6), "*")   # change in no-take area since the reference years
      Fg[, !g$harvest_allowed] <- 0
      Ft <- colSums(Fg)
      Ctake <- numeric(ng)
      for (s in seq_len(S)) {
        B <- step_bio(B, 1 / S)
        cs <- B * (1 - exp(-Ft / S))
        B <- pmax(B - cs + imm / S, 1e-6 * K0)
        Ctake <- Ctake + cs
      }
      share <- sweep(Fg, 2, pmax(Ft, 1e-12), "/")
      out$Cg[t, , ] <- sweep(share, 2, Ctake, "*")
      out$C[t, ] <- Ctake; out$F[t, ] <- Ft
    }
    B <- B * exp(eps[t, ] - (g$process_sd^2) / 2)
    # recruitment pulse: deviation scales the recruitment that replaces natural deaths
    if (rec_on) B <- B * pmax(0.01, 1 + mrec * (exp(par$rec_dev[yc[t], ] - rsd^2 / 2) - 1))
    out$B[t, ] <- Bstart
    out$PB[t, ] <- mnat + out$F[t, ]
    out$imm[t, ] <- imm; out$supply[t, ] <- supply[t, ]
    out$ghost[t, ] <- Fghost * (Bstart + B) / 2
    Cprev <- out$C[t, ]
    Bmid <- pmax((Bstart + B) / 2, 1e-9)
    if (nge) Fgear_prev <- sweep(matrix(out$Cg[t, , ], nrow = nge, dimnames = list(dimnames(out$Cg)[[2]], gn)), 2, Bmid, "/")
    if (length(herb)) {
      graze[t] <- sum(Bmid[herb]) / sum(out$K0[t, herb])
      if (yr == hist_end) graze_ref <- mean(graze[years %in% qy], na.rm = TRUE)
    }
    if (yr == hist_end && nge) cpue_ref <- colMeans(matrix(sapply(as.character(qy), function(yy)
      rowSums(matrix(out$Cg[yy, , ], nrow = nge)) / pmax(Eff[yy, ], 1e-12)), nrow = nge) |> t())
  }
  # SRA-style check: largest annual share of landings the simulated stock could NOT support
  out$catch_shortfall <- ifelse(hist_target > 0, max_short, NA_real_)
  out$catch_shortfall_total <- ifelse(hist_target > 0, 1 - hist_taken / hist_target, NA_real_)
  out$q <- if (is.null(q)) .estimate_q(out, Eff, years, qy, gears, gn) else q
  out$weights <- w
  out$Eff <- Eff
  out$graze <- graze
  out
}

.estimate_q <- function(out, Eff, years, qy, gears, gn) {
  ix <- as.character(qy)
  nge <- max(1, length(gears))
  q <- matrix(0, nge, length(gn), dimnames = list(if (length(gears)) gears else "none", gn))
  for (yy in ix) {
    Cg <- out$Cg[yy, , , drop = FALSE][1, , ]
    if (is.null(dim(Cg))) Cg <- matrix(Cg, nrow = nge, dimnames = dimnames(q))
    Ftot <- out$F[yy, ]
    share <- sweep(Cg, 2, pmax(colSums(Cg), 1e-12), "/")
    q <- q + sweep(share, 2, Ftot, "*") / pmax(Eff[yy, ], 1e-12)
  }
  q / length(ix)
}
