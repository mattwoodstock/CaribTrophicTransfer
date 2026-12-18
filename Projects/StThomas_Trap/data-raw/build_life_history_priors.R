if (file.exists("DESCRIPTION") && requireNamespace("devtools", quietly = TRUE)) {
  devtools::load_all(".", quiet = TRUE)
} else if (requireNamespace("CaribTTM", quietly = TRUE)) {
  library(CaribTTM)
}

set.seed(2024)
pd <- "Projects/StThomas_Trap"
n_draws <- 400
max_age <- 50L

sp <- read.csv(file.path(pd, "data-raw/fishbase/fishbase_species_traits.csv"), stringsAsFactors = FALSE)
sp <- data.frame(
  group   = sp$group,
  species = sp$species,
  M       = sp$M_then,
  K       = sp$K,
  linf    = sp$Linf_used,
  a       = sp$a,
  b       = sp$b,
  weight  = sp$weight,
  lm      = if ("lm" %in% names(sp)) sp$lm else NA_real_,
  stringsAsFactors = FALSE
)
# Species weights come from NCRMP biomass shares. A species absent from NCRMP counts
# (deep snappers, pelagics, some grunts) has no weight. ASSUMPTION: it gets the smallest
# observed weight in its group, or equal weights when no species in the group is observed.
for (g0 in unique(sp$group)) {
  k <- sp$group == g0
  w <- sp$weight[k]
  if (all(is.na(w))) w[] <- 1 else w[is.na(w)] <- min(w[w > 0], na.rm = TRUE)
  sp$weight[k] <- w
}
na_lm <- is.na(sp$lm) & is.finite(sp$linf) & sp$linf > 0
sp$lm[na_lm] <- lm_from_linf(sp$linf[na_lm])

lob <- data.frame(group = "spiny_lobster", species = "Panulirus argus", M = 0.34, K = 0.24, linf = 18.4,
                  a = 6.73, b = 2.138, weight = 1, lm = 9.15, stringsAsFactors = FALSE)
sp <- rbind(sp[sp$group != "spiny_lobster", ], lob)

sp <- sp[sp$group != "queen_triggerfish", ]
sp <- rbind(sp, data.frame(group = "queen_triggerfish", species = "Balistes vetula", M = 0.18, K = 0.15, linf = 43,
                           a = 0.0408, b = 2.87, weight = 1, lm = 21.4, stringsAsFactors = FALSE))

hook <- c("snappers_deep", "yellowtail_snapper", "jacks", "pelagics")
lc <- do.call(rbind, lapply(split(sp, sp$group), function(x) {
  li <- stats::median(x$linf, na.rm = TRUE)
  if (x$group[1] == "spiny_lobster") return(data.frame(group = x$group[1], lc = 8.9, lc_cv = 0.05))
  if (x$group[1] %in% hook) return(data.frame(group = x$group[1], lc = lm_from_linf(li), lc_cv = 0.2))
  data.frame(group = x$group[1], lc = min(15, 0.6 * li), lc_cv = 0.3)
}))

lh <- life_history_xmsy(sp, lc, n = n_draws, max_age = max_age)
draws <- attr(lh, "draws")
lh <- merge(lh, lc, by = "group")
gm <- stats::aggregate(M ~ group, data = sp[is.finite(sp$M), ], FUN = function(z) exp(mean(log(z))))
lh <- merge(lh, gm, by = "group", all.x = TRUE)

blend_open_draws <- function(grp, M0, K0, linf, lc0, lc_cv, lm, a, b, open_frac,
                             trait_cv = 0.2, h_mean = 0.75, h_sd = 0.1, n = n_draws, max_age = 50L) {
  res <- t(vapply(seq_len(n), function(i) {
    M <- rlnorm_cv(1, M0, trait_cv)
    K <- rlnorm_cv(1, K0, trait_cv)
    L <- if (lc0 > 0) rlnorm_cv(1, lc0, lc_cv) else 0
    h_loc <- min(0.99, max(0.25, stats::rnorm(1, h_mean, h_sd)))
    ro <- per_recruit_xmsy(M, K, linf, lc = L, lm = lm, h = 0.99, a = a, b = b, max_age = max_age)
    rl <- per_recruit_xmsy(M, K, linf, lc = L, lm = lm, h = h_loc, a = a, b = b, max_age = max_age)
    c(M = M,
      x_msy = open_frac * ro$x + (1 - open_frac) * rl$x,
      Fmsy_over_M = open_frac * ro$Fmsy_over_M + (1 - open_frac) * rl$Fmsy_over_M,
      bmsy_k = rl$Bmsy_over_B0)
  }, numeric(4)))
  data.frame(group = grp, M = res[, "M"], x_msy = res[, "x_msy"],
             Fmsy_over_M = res[, "Fmsy_over_M"], bmsy_k = res[, "bmsy_k"],
             stringsAsFactors = FALSE)
}

lob_draws <- blend_open_draws("spiny_lobster", 0.34, 0.24, 18.4, 8.9, 0.05, 9.15, 6.73, 2.138, open_frac = 0.8, max_age = max_age)
qt_draws  <- blend_open_draws("queen_triggerfish", 0.18, 0.15, 43, 15, 0.3, 21.4, 0.0408, 2.87, open_frac = 0.5, max_age = max_age)

draws <- rbind(draws[!draws$group %in% c("spiny_lobster", "queen_triggerfish"), ], lob_draws, qt_draws)
draws$bmsy_k <- pmin(0.75, pmax(0.05, draws$bmsy_k))
rownames(draws) <- NULL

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
write.csv(draws, file.path(pd, "data_assumed/life_history_draws.csv"), row.names = FALSE)
print(lh, digits = 3)

g <- read.csv(file.path(pd, "data_assumed/groups.csv"), stringsAsFactors = FALSE, check.names = FALSE)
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
    g$bmsy_k[i]   <- round(pmin(0.75, pmax(0.05, lh$Bmsy_over_B0[k])), 3)
  } else {
    g$x_msy[i]    <- round(fallback_x, 3)
    g$x_msy_cv[i] <- 0.4
    g$bmsy_k[i]   <- round(pmin(0.75, pmax(0.05, stats::median(lh$Bmsy_over_B0))), 3)
    tag <- "ASSUMPTION: x_msy and bmsy_k = median per-recruit values of the other groups (no FishBase growth data)"
  }
  if (!grepl("per-recruit", g$reference[i])) g$reference[i] <- paste0(g$reference[i], "; ", tag)
  if (!grepl("bmsy_k", g$reference[i]) && !is.na(k)) g$reference[i] <- paste0(g$reference[i], "; bmsy_k = per-recruit B_MSY/B0")
}
write.csv(g, file.path(pd, "data_assumed/groups.csv"), row.names = FALSE, na = "")
message("Wrote coupled life-history draws (", nrow(draws), " rows) to ", file.path(pd, "data_assumed/life_history_draws.csv"))