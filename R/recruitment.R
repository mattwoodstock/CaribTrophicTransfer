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
  s0 <- if (is.null(st$rec_sd) || is.na(st$rec_sd)) 0 else st$rec_sd
  s <- if ("rec_sd" %in% names(g)) ifelse(is.na(g$rec_sd), s0, g$rec_sd) else rep(s0, nrow(g))
  setNames(s, g$group)
}
.rec_rho <- function(proj) { r <- proj$settings$rec_ar1; if (is.null(r) || is.na(r)) 0 else r }

#' Draw AR(1) recruitment deviations from their prior
#' @param proj a `ttm_project`
#' @return years x groups matrix, or NULL when recruitment variability is off
#' @export
draw_rec_devs <- function(proj) {
  sd <- .rec_sd(proj); if (!any(sd > 0)) return(NULL)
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
  if (is.null(ix) || !nrow(ix) || !"role" %in% names(ix)) return(NULL)
  ix <- ix[ix$role %in% c("anchor", "trend") & ix$year %in% proj$hist_years & !grepl(";", ix$group) & ix$value > 0, , drop = FALSE]
  sd <- .rec_sd(proj)
  ix <- ix[ix$group %in% names(sd)[sd > 0], , drop = FALSE]
  if (!nrow(ix)) return(NULL)
  av <- proj$settings$index_avail_sd; if (is.null(av) || is.na(av)) av <- 0.2
  ix$cv[is.na(ix$cv)] <- 0.3
  ix$obs_var <- log(1 + ix$cv^2) + av^2
  sp <- split(ix, ix$index)
  sp[vapply(sp, nrow, 1L) >= 2]
}

# one-group biomass recursion reproducing simulate_ttm()'s historical update, for a matrix
# of states (columns = perturbation scenarios); pulses[t, col] = deviation applied at end of t
.rec_paths <- function(out, par, proj, i, pulses, t_end) {
  g <- proj$groups; S <- max(1, proj$settings$substeps)
  mn <- par$m_nat[i]
  x <- par$x_msy[i]
  bk <- if (is.null(par$bmsy_k)) {
    if (is.null(g$bmsy_k)) 0.5 else g$bmsy_k[i]
  } else par$bmsy_k[i]
  n <- pt_shape(bk)
  r <- n^(n / (n - 1)) * x * mn
  phi <- if (is.null(par$open_rec)) 0 else par$open_rec[i]; mu_o <- 2 * x * mn
  m <- min(1, mn); s2 <- .rec_sd(proj)[i]^2
  psd <- g$process_sd[i]
  nc <- ncol(pulses); B <- rep(out$B[1, i], nc)
  Bt <- matrix(NA_real_, t_end, nc)
  for (t in seq_len(t_end)) {
    Bt[t, ] <- B
    K <- out$K[t, i]; sup <- if (is.null(out$supply)) 1 else out$supply[t, i]
    Ct <- out$C[t, i] / S; imm <- if (is.null(out$imm)) 0 else out$imm[t, i] / S
    fo <- out$fopen[t, i]; floor_ <- 1e-6 * out$K0[t, i]
    al <- if (is.null(par$allee)) 0 else par$allee[i]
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
  if (is.null(dev) || is.null(spec) || !length(spec)) return(list(dev = dev, nll = NULL))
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

.bdiag <- function(L) {
  n <- vapply(L, nrow, 1L); M <- matrix(0, sum(n), sum(n)); o <- 0
  for (k in seq_along(L)) { ii <- o + seq_len(n[k]); M[ii, ii] <- L[[k]]; o <- o + n[k] }
  M
}
