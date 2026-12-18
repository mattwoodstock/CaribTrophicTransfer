# ==============================================================================
# Life-history (per-recruit) priors for the MMSY fraction x_msy
# ==============================================================================
# The TTM caps yield at MMSY = x * (P/B) * K. With logistic production x = 0.5
# (Gulland 1971; Schaefer). Age-structured theory shows MSY / (M B0) depends on
# growth, maturity, gear selectivity and stock-recruit steepness (Beddington &
# Cooke 1983; Clark 1991; Zhou et al. 2012). These functions derive a
# group-specific prior for x from FishBase-type traits:
#   L(a) = Linf (1 - exp(-K (a + 0.5)))         von Bertalanffy, mid-year length
#   W(a) = a L^b                                 length-weight
#   mat(a) = logistic(L; Lm, 0.1 Lm)             maturity (Lm from Froese & Binohlan 2000 if missing)
#   sel(a) = logistic(L; Lc, 0.1 Lc)             trap retention
#   R(S) Beverton-Holt with steepness h          (Mace & Doonan 1988 parameterization)
# Equilibrium yield Y(F) = R(F) YPR(F); B0 = R0 BPR(0) (total biomass, matching
# the TTM's K); x = max_F Y(F) / (M B0).
# ==============================================================================

#' Length at maturity from asymptotic length (Froese & Binohlan 2000)
#' @param linf asymptotic length (cm)
#' @export
lm_from_linf <- function(linf) 10^(0.8979 * log10(linf) - 0.0782)

#' Per-recruit MSY fraction x = MSY / (M B0)
#'
#' @param M natural mortality (yr-1)
#' @param K von Bertalanffy growth coefficient (yr-1)
#' @param linf asymptotic length (cm)
#' @param lc length at 50% gear retention (cm); 0 = knife-edge at recruitment
#' @param lm length at 50% maturity (cm); default from [lm_from_linf()]
#' @param h Beverton-Holt steepness
#' @param a,b length-weight parameters (W = a L^b; units cancel)
#' @param max_age plus-group age (default: age at which 1% of a cohort survives M)
#' @return list(x, Fmsy, Fmsy_over_M, Bmsy_over_B0)
#' @export
per_recruit_xmsy <- function(M, K, linf, lc, lm, h, a, b, max_age = 50L) {
  if (any(is.na(c(M, K, linf, lc, lm, h, a, b, max_age)) | !is.finite(c(M, K, linf, lc, lm, h, a, b, max_age)))) {
    stop("Missing or non-finite input in per_recruit_xmsy(). Supply explicit numeric values for 'M', 'K', 'linf', 'lc', 'lm', 'h', 'a', 'b', and 'max_age'.")
  }
  if (max_age < 1) {
    stop("Invalid 'max_age' in per_recruit_xmsy(). Supply an integer 'max_age' >= 1.")
  }
  ages <- 0:as.integer(max_age)
  L <- linf * (1 - exp(-K * (ages + 0.5)))
  W <- a * L^b
  mat <- stats::plogis((L - lm) / (0.1 * lm))
  sel <- if (lc > 0) stats::plogis((L - lc) / (0.1 * lc)) else rep(1, length(ages))
  pr <- function(F) {
    Z <- M + F * sel
    N <- numeric(length(ages)); N[1] <- 1
    for (i in 2:length(ages)) N[i] <- N[i - 1] * exp(-Z[i - 1])
    N[length(ages)] <- N[length(ages)] / (1 - exp(-Z[length(ages)]))
    Nbar <- N * (1 - exp(-Z)) / Z
    c(spr = sum(N * W * mat), bpr = sum(Nbar * W), ypr = sum(Nbar * W * F * sel))
  }
  p0 <- pr(0)
  eq <- function(F) {
    p <- pr(F); phi <- p[["spr"]] / p0[["spr"]]
    R <- max(0, (4 * h * phi - (1 - h)) / ((5 * h - 1) * phi))
    c(Y = R * p[["ypr"]], B = R * p[["bpr"]])
  }
  Fg <- seq(0, 6 * M + 1, length.out = 121)
  Yg <- vapply(Fg, function(F) eq(F)[["Y"]], numeric(1))
  k <- which.max(Yg); lo <- Fg[max(1, k - 1)]; hi <- Fg[min(length(Fg), k + 1)]
  Fmsy <- if (hi > lo) stats::optimize(function(F) -eq(F)[["Y"]], c(lo, hi))$minimum else Fg[k]
  e <- eq(Fmsy)
  list(x = e[["Y"]] / (M * p0[["bpr"]]), Fmsy = Fmsy, Fmsy_over_M = Fmsy / M,
       Bmsy_over_B0 = e[["B"]] / p0[["bpr"]])
}

#' Group-level life-history priors (M, x_msy, bmsy_k) by Monte Carlo over
#' species, traits and steepness
#'
#' @param species data frame with columns `group`, `M`, `K`, `linf`, optional
#'   `lm`, `a`, `b`, `weight` (species weight within its group)
#' @param lc data frame `group`, `lc` (cm), `lc_cv` (trap retention length)
#' @param h_mean,h_sd steepness prior (truncated to 0.25-0.99); default 0.75 +- 0.1
#'   (Myers et al. 1999; Shertzer & Conn 2012 for reef fishes)
#' @param trait_cv lognormal CV applied to M and K in each draw
#' @param n draws per group
#' @return data frame `group`, `M_mean`, `M_cv`, `x_msy` (mean), `x_msy_cv`,
#'   `x_p05`, `x_p95`, `Fmsy_over_M`, `Bmsy_over_B0`, `n_species`, with
#'   attribute `"draws"` holding the joint per-draw table (`group`, `M`,
#'   `x_msy`, `Fmsy_over_M`, `bmsy_k`) for coupled sampling in [draw_parameters()].
#' @export
life_history_xmsy <- function(species, lc, h_mean = 0.75, h_sd = 0.1,
                              trait_cv = 0.2, n = 400L, max_age = 50L) {
  .require_cols(species, c("group", "M", "K", "linf", "lm", "a", "b", "weight"), "species table")
  if (is.null(lc) || !nrow(lc)) {
    stop("Missing 'lc' table in life_history_xmsy(). Supply a data frame with columns 'group', 'lc', and 'lc_cv'.")
  }
  .require_cols(lc, c("group", "lc", "lc_cv"), "lc table")
  if (any(is.na(c(h_mean, h_sd, trait_cv, n, max_age)))) {
    stop("Missing argument in life_history_xmsy(). Supply explicit values for 'h_mean', 'h_sd', 'trait_cv', 'n', and 'max_age'.")
  }
  
  parts <- lapply(split(species, species$group), function(sp) {
    sp <- sp[is.finite(sp$M) & is.finite(sp$K) & is.finite(sp$linf), , drop = FALSE]
    if (!nrow(sp)) return(NULL)
    gi <- sp$group[1]
    if (any(is.na(sp$lm) | is.na(sp$a) | is.na(sp$b) | is.na(sp$weight))) {
      stop("Missing 'lm', 'a', 'b', or 'weight' in species table for group '", gi,
           "'. Add explicit values for these columns in your species table.")
    }
    if (!gi %in% lc$group) {
      stop("Missing gear selectivity row for group '", gi,
           "' in 'lc' table. Add a row for group '", gi, "' with 'lc' and 'lc_cv'.")
    }
    lcg <- lc[lc$group == gi, , drop = FALSE][1, , drop = FALSE]
    if (any(is.na(c(lcg$lc, lcg$lc_cv)))) {
      stop("Missing 'lc' or 'lc_cv' for group '", gi, "' in 'lc' table. Add explicit numeric values.")
    }
    w <- sp$weight
    if (any(!is.finite(w) | w <= 0) || sum(w) <= 0) {
      stop("Invalid 'weight' values for group '", gi, "' in species table. Supply positive numeric weights.")
    }
    
    res <- t(vapply(seq_len(as.integer(n)), function(i) {
      j <- sample.int(nrow(sp), 1, prob = w)
      h <- min(0.99, max(0.25, stats::rnorm(1, h_mean, h_sd)))
      M <- rlnorm_cv(1, sp$M[j], trait_cv)
      K <- rlnorm_cv(1, sp$K[j], trait_cv)
      L <- if (lcg$lc > 0) rlnorm_cv(1, lcg$lc, lcg$lc_cv) else 0
      r <- per_recruit_xmsy(
        M, K, sp$linf[j], lc = L, lm = sp$lm[j], h = h,
        a = sp$a[j], b = sp$b[j], max_age = max_age
      )
      c(M = M, x_msy = r$x, Fmsy_over_M = r$Fmsy_over_M, bmsy_k = r$Bmsy_over_B0)
    }, numeric(4)))
    
    M_vec <- res[, "M"]
    x_vec <- res[, "x_msy"]
    
    list(
      summary = data.frame(
        group        = gi,
        M_mean       = mean(M_vec),
        M_cv         = stats::sd(M_vec) / mean(M_vec),
        x_msy        = mean(x_vec),
        x_msy_cv     = stats::sd(x_vec) / mean(x_vec),
        x_p05        = stats::quantile(x_vec, 0.05, names = FALSE),
        x_p95        = stats::quantile(x_vec, 0.95, names = FALSE),
        Fmsy_over_M  = stats::median(res[, "Fmsy_over_M"]),
        Bmsy_over_B0 = stats::median(res[, "bmsy_k"]),
        n_species    = nrow(sp),
        stringsAsFactors = FALSE
      ),
      draws = data.frame(
        group       = gi,
        M           = M_vec,
        x_msy       = x_vec,
        Fmsy_over_M = res[, "Fmsy_over_M"],
        bmsy_k      = res[, "bmsy_k"],
        stringsAsFactors = FALSE
      )
    )
  })
  
  parts <- parts[!vapply(parts, is.null, logical(1))]
  out <- do.call(rbind, lapply(parts, `[[`, "summary"))
  rownames(out) <- NULL
  attr(out, "draws") <- do.call(rbind, lapply(parts, `[[`, "draws"))
  rownames(attr(out, "draws")) <- NULL
  out
}

#' Pella-Tomlinson shape parameter for a given B_MSY / K
#'
#' Solves n^(1/(1-n)) = bmsy_k (n = 2: Schaefer, B_MSY = K/2; n -> 1: Fox,
#' B_MSY = K/e). Used so that the biomass dynamics share the B_MSY/B0 implied by
#' the per-recruit analysis that sets x (Pella & Tomlinson 1969; Fletcher 1978).
#' @param bmsy_k B_MSY as a fraction of K
#' @param min_bmsy_k,max_bmsy_k admissible range (0.01-0.99 covers n = 0.001-2000, which
#'   includes the per-recruit values for high-M groups and the open-recruitment draws)
#' @param max_n upper bracket for the root search
#' @export
pt_shape <- function(bmsy_k, min_bmsy_k = 0.01, max_bmsy_k = 0.99, max_n = 2000) {
  vapply(bmsy_k, function(b) {
    if (is.null(b) || length(b) != 1L || !is.finite(b) || b < min_bmsy_k || b > max_bmsy_k) {
      stop("Invalid 'bmsy_k' (", b, ") passed to pt_shape(); expected a value in [",
           min_bmsy_k, ", ", max_bmsy_k, "].")
    }
    if (abs(b - 0.5) < 1e-9) return(2)
    fox <- exp(-1)
    if (abs(b - fox) < 1e-6) return(1 + 1e-5)
    f <- function(n) n^(1 / (1 - n)) - b
    if (b < fox) {
      lo <- 0.001
      hi <- 1 - 1e-6
    } else {
      lo <- 1 + 1e-6
      hi <- max_n
    }
    stats::uniroot(f, c(lo, hi), tol = 1e-12)$root
  }, numeric(1))
}
