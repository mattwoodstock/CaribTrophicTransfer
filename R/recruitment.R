# ==============================================================================
# Recruitment variability conditioned on survey trends
# ==============================================================================
# Recruitment deviations d_{i,t} (log scale) follow a stationary AR(1) process with
# marginal SD sigma_i and autocorrelation rho (Thorson et al. 2014 meta-analysis:
# sigma_R ~ 0.6, rho ~ 0.4 for marine fishes). At the end of year t a deviation scales
# the recruitment that replaces natural deaths, so biomass is multiplied by
#     f_{i,t} = 1 + m_i (exp(d_{i,t} - sigma_i^2 / 2) - 1),   m_i = min(1, M_i).
# Short-lived groups (high M) therefore fluctuate more than long-lived ones.
#
# Conditioning (per draw, per group with survey trend data): with the draw's other
# parameters fixed, the log survey residuals y = log I - log B_det (B_det = model path
# with zero deviations) are linear in the deviations, y ~ H d + e, to first order. The
# level (catchability) is removed by within-series contrasts. With prior d ~ N(0, Sigma_AR1)
# and e ~ N(0, R) (survey CV plus inter-annual availability SD), the conditional
# distribution d | y is Gaussian and the marginal likelihood p(y | theta) is closed form
# (Kalman/Gaussian-process algebra). Deviations are sampled from the conditional and the
# marginal likelihood enters the SIR weights, so the importance sampler remains exact up to
# the linearization. H is computed by finite differences of a one-group recursion that
# reproduces the model's biomass update with the draw's carrying capacity and catch.
# Deviations after the last observed year continue the AR(1) process.
# ==============================================================================

.ar1_cov <- function(n, sd, rho) sd^2 * rho^abs(outer(seq_len(n), seq_len(n), "-"))

.rec_sd <- function(proj) {
  g <- proj$groups; st <- proj$settings
  s0 <- .require_setting(st, "rec_sd", "required for AR(1) recruitment deviation SD")
  if (!is.finite(s0) || s0 < 0) {
    stop("Invalid 'rec_sd' in 'settings.csv'. Set 'rec_sd' to a non-negative number (>= 0) in 'settings.csv'.")
  }
  if ("rec_sd" %in% names(g)) {
    if (any(is.na(g$rec_sd) | !is.finite(g$rec_sd) | g$rec_sd < 0)) {
      stop("Invalid or missing 'rec_sd' in 'groups.csv' for group(s): ",
           paste(g$group[is.na(g$rec_sd) | !is.finite(g$rec_sd) | g$rec_sd < 0], collapse = ", "),
           ". Provide non-negative 'rec_sd' values in 'groups.csv'.")
    }
    s <- g$rec_sd
  } else {
    s <- rep(s0, nrow(g))
  }
  setNames(s, g$group)
}

.rec_rho <- function(proj) {
  r <- .require_setting(proj$settings, "rec_ar1", "required for AR(1) recruitment autocorrelation")
  if (!is.finite(r) || abs(r) >= 1) {
    stop("Invalid 'rec_ar1' in 'settings.csv'. Set 'rec_ar1' to a numeric autocorrelation in (-1, 1) in 'settings.csv'.")
  }
  r
}

#' Draw AR(1) recruitment deviations from their prior
#' @param proj a `ttm_project`
#' @return years x groups matrix, or NULL when recruitment variability is off
#' @export
draw_rec_devs <- function(proj) {
  sd <- .rec_sd(proj)
  if (!any(sd > 0)) {
    message("All 'rec_sd' values are 0; skipping AR(1) recruitment deviations.")
    return(NULL)
  }
  rho <- .rec_rho(proj); ny <- length(proj$years)
  z <- matrix(stats::rnorm(ny * length(sd)), ny, length(sd))
  d <- z
  for (t in seq_len(ny)[-1]) d[t, ] <- rho * d[t - 1, ] + sqrt(1 - rho^2) * z[t, ]
  d <- sweep(d, 2, sd, "*")
  dimnames(d) <- list(as.character(proj$years), names(sd))
  d
}

# survey-trend data for conditioning: indices with role "anchor" or "trend", >= 2 years
.trend_spec <- function(proj) {
  ix <- proj$indices
  if (is.null(ix)) {
    message("No 'indices.csv' data found; skipping survey-trend recruitment conditioning.")
    return(NULL)
  }
  if (!nrow(ix)) {
    message("'indices.csv' has no rows; skipping survey-trend recruitment conditioning.")
    return(NULL)
  }
  .require_cols(ix, c("year", "index", "group", "value", "cv", "role"), "indices.csv",
                "survey-trend recruitment conditioning")
  if (any(is.na(ix$role) | trimws(ix$role) == "")) {
    stop("Missing 'role' in 'indices.csv'. Add explicit 'role' values ('fit', 'validate', 'anchor', or 'trend') in 'indices.csv'.")
  }
  if (any(is.na(ix$cv) | !is.finite(ix$cv) | ix$cv <= 0)) {
    stop("Missing or non-positive 'cv' in 'indices.csv'. Add positive 'cv' values in 'indices.csv'.")
  }
  ix <- ix[ix$role %in% c("anchor", "trend") & ix$year %in% proj$hist_years & !grepl(";", ix$group) & ix$value > 0, , drop = FALSE]
  sd <- .rec_sd(proj)
  ix <- ix[ix$group %in% names(sd)[sd > 0], , drop = FALSE]
  if (!nrow(ix)) {
    message("No 'anchor' or 'trend' index rows match active groups with rec_sd > 0 in 'indices.csv'; skipping survey-trend conditioning.")
    return(NULL)
  }
  av <- .require_setting(proj$settings, "index_avail_sd", "required for survey-trend recruitment conditioning")
  if (!is.finite(av) || av < 0) {
    stop("Invalid 'index_avail_sd' in 'settings.csv'. Set 'index_avail_sd' >= 0 in 'settings.csv'.")
  }
  ix$obs_var <- log(1 + ix$cv^2) + av^2
  sp <- split(ix, ix$index)
  sp[vapply(sp, nrow, 1L) >= 2]
}

# one-group biomass recursion reproducing simulate_ttm()'s historical update, for a matrix
# of states (columns = perturbation scenarios); pulses[t, col] = deviation applied at end of t
.rec_paths <- function(out, par, proj, i, pulses, t_end) {
  g <- proj$groups; st <- proj$settings
  S <- .require_setting(st, "substeps")
  mn <- par$m_nat[i]
  x <- par$x_msy[i]
  bk <- if (!is.null(par$bmsy_k)) {
    par$bmsy_k[i]
  } else {
    .require_cols(g, "bmsy_k", "groups.csv", "required when par$bmsy_k is not supplied")
    g$bmsy_k[i]
  }
  if (is.na(bk) || !is.finite(bk)) {
    stop("Missing 'bmsy_k' in 'groups.csv' for group '", g$group[i], "'. Add 'bmsy_k' in 'groups.csv'.")
  }
  n <- pt_shape(bk)
  r <- n^(n / (n - 1)) * x * mn
  phi <- if (!is.null(par$open_rec)) par$open_rec[i] else {
    stop("Missing 'open_rec' in parameter draw for group '", g$group[i], "'. Supply 'open_recruitment' in 'groups.csv'.")
  }
  mu_o <- 2 * x * mn
  m <- min(1, mn); s2 <- .rec_sd(proj)[i]^2
  .require_cols(g, "process_sd", "groups.csv")
  psd <- g$process_sd[i]
  nc <- ncol(pulses); B <- rep(out$B[1, i], nc)
  Bt <- matrix(NA_real_, t_end, nc)
  for (t in seq_len(t_end)) {
    Bt[t, ] <- B
    K <- out$K[t, i]
    if (is.null(out$supply)) stop("Missing 'supply' in simulation output for recruitment conditioning.")
    sup <- out$supply[t, i]
    Ct <- out$C[t, i] / S
    if (is.null(out$imm)) stop("Missing 'imm' in simulation output for recruitment conditioning.")
    imm <- out$imm[t, i] / S
    if (is.null(out$fopen)) stop("Missing 'fopen' in simulation output for recruitment conditioning.")
    fo <- out$fopen[t, i]
    floor_ <- 1e-6 * out$K0[t, i]
    al <- if (!is.null(par$allee)) par$allee[i] else {
      stop("Missing 'allee' in parameter draw for group '", g$group[i], "'. Supply 'allee_threshold' in 'groups.csv'.")
    }
    for (s in seq_len(S)) {
      dep <- if (al > 0) { z <- pmax(B, 0) / K; z^2 / (z^2 + al^2) } else 1
      B <- .pt_step(B, K, (1 - phi) * r * dep, n, 1 / S)
      if (phi > 0) B <- K * sup + (B - K * sup) * exp(-phi * mu_o / S)
      B <- pmax(B - pmin(Ct, 0.9 * fo * B) + imm, floor_)
    }
    B <- B * exp(out$eps[t, i] - psd^2 / 2)
    B <- B * pmax(0.01, 1 + m * (exp(pulses[t, ] - s2 / 2) - 1))
  }
  Bt
}

#' Condition recruitment deviations on survey trends (per draw)
#'
#' @param proj a `ttm_project`
#' @param par parameter list (from [draw_parameters()], after survey anchoring)
#' @param spec output of `.trend_spec(proj)`
#' @param delta finite-difference step for the impulse responses
#' @return list: `dev` (years x groups deviations; conditioned where data exist, prior
#'   elsewhere) and `nll` (named negative log marginal likelihood per conditioned group)
#' @export
condition_rec_devs <- function(proj, par, spec = .trend_spec(proj), delta = 0.05) {
  dev <- par$rec_dev
  if (is.null(dev)) {
    message("No recruitment deviations ('par$rec_dev') present; skipping survey-trend conditioning.")
    return(list(dev = NULL, nll = NULL))
  }
  if (is.null(spec) || !length(spec)) {
    message("No qualifying survey trend series found; keeping unconditioned 'par$rec_dev'.")
    return(list(dev = dev, nll = NULL))
  }
  sd <- .rec_sd(proj); rho <- .rec_rho(proj)
  yrs <- as.character(proj$years); ny <- length(yrs)
  grp <- unique(vapply(spec, function(z) z$group[1], ""))
  # deterministic path: zero deviations for the conditioned groups, prior for the others
  p0 <- par; p0$rec_dev[, grp] <- 0
  last <- max(unlist(lapply(spec, function(z) z$year)))
  ps <- proj; ps$years <- proj$years[proj$years <= last]; ps$settings$proj_end <- last
  ps$settings$hist_end <- min(ps$settings$hist_end, last)
  p0s <- p0; p0s$rec_dev <- p0$rec_dev[as.character(ps$years), , drop = FALSE]
  o <- simulate_ttm(ps, p0s, build_drivers(ps, "Baseline", p0s))
  nll <- setNames(numeric(length(grp)), paste0("trend_", grp))
  for (gi in grp) {
    i <- match(gi, proj$groups$group)
    ss <- spec[vapply(spec, function(z) z$group[1] == gi, NA)]
    tl <- max(unlist(lapply(ss, function(z) z$year))); te <- match(as.character(tl), yrs)
    # impulse responses: columns 1..te perturb year k, column te + 1 is the base
    pul <- matrix(0, te, te + 1); diag(pul)[seq_len(te)] <- delta
    Bt <- .rec_paths(o, p0, ps, i, pul, te)
    Hs <- list(); ys <- list(); Rs <- list()
    for (z in ss) {
      ti <- match(as.character(z$year), yrs)
      Hz <- (log(pmax(Bt[ti, seq_len(te), drop = FALSE], 1e-12)) - log(pmax(Bt[ti, te + 1], 1e-12))) / delta
      yz <- log(z$value) - log(pmax(o$B[as.character(z$year), gi], 1e-12))
      n <- length(yz); Cm <- (diag(n) - 1 / n)[-n, , drop = FALSE]   # within-series contrasts
      Hs[[length(Hs) + 1]] <- Cm %*% Hz; ys[[length(ys) + 1]] <- Cm %*% yz
      Rs[[length(Rs) + 1]] <- Cm %*% diag(z$obs_var, n) %*% t(Cm)
    }
    H <- do.call(rbind, Hs); y <- do.call(rbind, ys)
    R <- as.matrix(.bdiag(Rs))
    Sig <- .ar1_cov(te, sd[gi], rho)
    SH <- Sig %*% t(H); Smat <- H %*% SH + R
    Ls <- tryCatch(chol(Smat), error = function(e) NULL)
    if (is.null(Ls)) next
    a <- backsolve(Ls, y, transpose = TRUE)
    nll[paste0("trend_", gi)] <- sum(log(diag(Ls))) + 0.5 * sum(a^2) + 0.5 * length(y) * log(2 * pi)
    Kg <- t(backsolve(Ls, backsolve(Ls, t(SH), transpose = TRUE)))   # Sig H' S^-1
    mu <- Kg %*% y; P <- Sig - Kg %*% t(SH); P <- (P + t(P)) / 2
    Lp <- tryCatch(t(chol(P + diag(1e-10, te))), error = function(e) NULL)
    d <- as.vector(mu + if (is.null(Lp)) 0 else Lp %*% stats::rnorm(te))
    dev[seq_len(te), gi] <- d
    if (te < ny) for (t in (te + 1):ny)
      dev[t, gi] <- rho * dev[t - 1, gi] + sqrt(1 - rho^2) * sd[gi] * stats::rnorm(1)
  }
  list(dev = dev, nll = nll)
}
