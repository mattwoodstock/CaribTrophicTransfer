# ==============================================================================
# Life-history priors for x_msy (MSY / (M B0)), natural mortality M, and bmsy_k
# ==============================================================================
# Inputs : data-raw/fishbase/fishbase_species_traits.csv (FishBase v24.07: K, Linf,
#          length-weight a/b, Then et al. 2015 M), group species weights.
#          Spiny lobster from SEDAR 91 (not in FishBase); queen triggerfish from
#          SEFSC 2024 SAR.
# Method : per-recruit Beverton-Holt equilibrium (R/life_history.R) with trap
#          retention (fish traps: L50 ~ 15 cm TL, capped at 0.6 Linf, CV 0.3 -
#          assumption for 1.5-2 in. mesh; lobster: 8.9 cm CL legal minimum),
#          hook-and-line groups retained at maturity, steepness h ~ N(0.75, 0.1).
# Output : data-raw/life_history/xmsy_priors.csv (summary table),
#          data/life_history_draws.csv (joint per-draw M, x_msy, bmsy_k for
#          coupled sampling in draw_parameters()), and updates groups.csv columns
#          x_msy, x_msy_cv, m_nat, m_nat_cv, bmsy_k.
#   Rscript Projects/StCroix_Trap/data-raw/build_life_history_priors.R   (from repo root)
# ==============================================================================
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
set.seed(2024)
pd <- "Projects/StCroix_Trap"
n_draws <- 400

sp <- read.csv(file.path(pd, "data-raw/fishbase/fishbase_species_traits.csv"))
sp <- data.frame(group = sp$group, species = sp$species, M = sp$M_then, K = sp$K, linf = sp$Linf_used,
                 a = sp$a, b = sp$b, weight = sp$weight, lm = NA)

# SEDAR 91 St. Croix data workshop (Jan 2025): M 0.34 (Table/sec. 2.4), VB L_inf 184 mm CL, K 0.24 (Leon et al. 2005,
# Table 2.3), L50 maturity 91-92 mm CL (Die 2005), St. Croix TIP length-weight W(kg) = 1.821e-5 L(mm)^2.339 (Table 2.2)
# -> in g and cm: a = 1.821e-5 * 1000 * 10^2.339 = 3.975, b = 2.339
lob <- data.frame(group = "spiny_lobster", species = "Panulirus argus", M = 0.34, K = 0.24, linf = 18.4,
                  a = 3.975, b = 2.339, weight = 1, lm = 9.15)
sp <- rbind(sp, lob)

# queen triggerfish: St. Croix assessment life history (SEFSC 2024 SAR Tables 1-3, 5): M = 0.18 (Lorenzen-scaled
# 0.171), K = 0.15, Linf = 43 cm FL, L50 maturity = 21.4 cm, W = 4.08e-5 L^2.87 (kg) -> replaces FishBase traits
sp <- sp[sp$group != "queen_triggerfish", ]
sp <- rbind(sp, data.frame(group = "queen_triggerfish", species = "Balistes vetula", M = 0.18, K = 0.15, linf = 43,
                           a = 0.0408, b = 2.87, weight = 1, lm = 21.4))

hook <- c("snappers_deep", "yellowtail_snapper", "jacks", "pelagics")
lc <- do.call(rbind, lapply(split(sp, sp$group), function(x) {
  li <- stats::median(x$linf, na.rm = TRUE)
  if (x$group[1] == "spiny_lobster") return(data.frame(group = x$group[1], lc = 8.9, lc_cv = 0.05))
  if (x$group[1] %in% hook) return(data.frame(group = x$group[1], lc = lm_from_linf(li), lc_cv = 0.2))
  data.frame(group = x$group[1], lc = min(15, 0.6 * li), lc_cv = 0.3)
}))

lh <- life_history_xmsy(sp, lc, n = n_draws)
draws <- attr(lh, "draws")   # extract before merge() strips attributes
lh <- merge(lh, lc, by = "group")
gm <- stats::aggregate(M ~ group, data = sp[is.finite(sp$M), ], FUN = function(z) exp(mean(log(z))))
lh <- merge(lh, gm, by = "group", all.x = TRUE)

# Helper to generate coupled (M, x_msy, bmsy_k) draws for open-recruitment groups:
# blends open (h = 0.99) and local (h ~ N(0.75, 0.1)) per-recruit x using open_frac,
# while keeping bmsy_k on the local (closed) production component.
blend_open_draws <- function(grp, M0, K0, linf, lc0, lc_cv, lm, a, b, open_frac,
                             trait_cv = 0.2, h_mean = 0.75, h_sd = 0.1, n = n_draws) {
  res <- t(vapply(seq_len(n), function(i) {
    M <- rlnorm_cv(1, M0, trait_cv)
    K <- rlnorm_cv(1, K0, trait_cv)
    L <- if (lc0 > 0) rlnorm_cv(1, lc0, lc_cv) else 0
    h_loc <- min(0.99, max(0.25, stats::rnorm(1, h_mean, h_sd)))
    ro <- per_recruit_xmsy(M, K, linf, lc = L, lm = lm, h = 0.99, a = a, b = b)
    rl <- per_recruit_xmsy(M, K, linf, lc = L, lm = lm, h = h_loc, a = a, b = b)
    c(M = M,
      x_msy = open_frac * ro$x + (1 - open_frac) * rl$x,
      Fmsy_over_M = open_frac * ro$Fmsy_over_M + (1 - open_frac) * rl$Fmsy_over_M,
      bmsy_k = rl$Bmsy_over_B0)
  }, numeric(4)))
  data.frame(group = grp, M = res[, "M"], x_msy = res[, "x_msy"],
             Fmsy_over_M = res[, "Fmsy_over_M"], bmsy_k = res[, "bmsy_k"],
             stringsAsFactors = FALSE)
}

# Spiny lobster (open_frac = 0.8) and queen triggerfish (open_frac = 0.5; Antoni 2017 / SAR)
lob_draws <- blend_open_draws("spiny_lobster", 0.34, 0.24, 18.4, 8.9, 0.05, 9.15, 3.975, 2.339, open_frac = 0.8)
qt_draws  <- blend_open_draws("queen_triggerfish", 0.18, 0.15, 43, 15, 0.3, 21.4, 0.0408, 2.87, open_frac = 0.5)

draws <- rbind(draws[!draws$group %in% c("spiny_lobster", "queen_triggerfish"), ], lob_draws, qt_draws)
rownames(draws) <- NULL

# Sync summary table with the blended draws
for (grp in c("spiny_lobster", "queen_triggerfish")) {
  sub <- draws[draws$group == grp, ]
  k <- lh$group == grp
  lh$M_mean[k]       <- mean(sub$M)
  lh$M_cv[k]         <- stats::sd(sub$M) / mean(sub$M)
  lh$x_msy[k]        <- mean(sub$x_msy)
  lh$x_msy_cv[k]     <- stats::sd(sub$x_msy) / mean(sub$x_msy)
  lh$x_p05[k]        <- stats::quantile(sub$x_msy, 0.05, names = FALSE)
  lh$x_p95[k]        <- stats::quantile(sub$x_msy, 0.95, names = FALSE)
  lh$Fmsy_over_M[k]  <- stats::median(sub$Fmsy_over_M)
  lh$Bmsy_over_B0[k] <- stats::median(sub$bmsy_k)
}

write.csv(lh, file.path(pd, "data-raw/life_history/xmsy_priors.csv"), row.names = FALSE)
write.csv(draws, file.path(pd, "data/life_history_draws.csv"), row.names = FALSE)
print(lh, digits = 3)

# Update groups.csv
g <- read.csv(file.path(pd, "data/groups.csv"), stringsAsFactors = FALSE, check.names = FALSE)
for (nm in c("m_nat", "m_nat_cv", "bmsy_k")) if (!nm %in% names(g)) g[[nm]] <- NA
fallback_x <- stats::median(lh$x_msy)
for (i in which(g$group_type == "fmp" & g$group != "queen_conch")) {
  k <- match(g$group[i], lh$group)
  tag <- "x_msy, M, bmsy_k: coupled per-recruit life-history draws (data-raw/build_life_history_priors.R)"
  if (!is.na(k)) {
    g$x_msy[i]    <- round(lh$x_msy[k], 3)
    g$x_msy_cv[i] <- round(max(0.2, lh$x_msy_cv[k]), 2)
    g$m_nat[i]    <- round(lh$M[k], 3)
    g$m_nat_cv[i] <- if (g$group[i] %in% c("spiny_lobster", "queen_triggerfish")) 0.2 else 0.3
    g$bmsy_k[i]   <- round(lh$Bmsy_over_B0[k], 3)
  } else {
    g$x_msy[i]    <- round(fallback_x, 3)
    g$x_msy_cv[i] <- 0.4
    g$bmsy_k[i]   <- round(stats::median(lh$Bmsy_over_B0), 3)
    tag <- "ASSUMPTION: x_msy and bmsy_k = median per-recruit values of the other groups (no FishBase growth data)"
  }
  if (!grepl("per-recruit", g$reference[i])) g$reference[i] <- paste0(g$reference[i], "; ", tag)
  if (!grepl("bmsy_k", g$reference[i]) && !is.na(k)) g$reference[i] <- paste0(g$reference[i], "; bmsy_k = per-recruit B_MSY/B0")
}
write.csv(g, file.path(pd, "data/groups.csv"), row.names = FALSE, na = "")
message("Wrote coupled life-history draws (", nrow(draws), " rows) to ", file.path(pd, "data/life_history_draws.csv"))