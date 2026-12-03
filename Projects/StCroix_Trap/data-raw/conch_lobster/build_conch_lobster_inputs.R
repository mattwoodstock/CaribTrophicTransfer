# ==============================================================================
# Queen conch and spiny lobster inputs (St. Croix)
# ==============================================================================
# Queen conch
#  * Landings basis: USVI conch landings are reported as meat weight. They were uncleaned meat
#    (shell removed; all soft tissue) until ~2003, about half cleaned in 2003 and all cleaned
#    (skin, mantle, operculum, head removed) from 2004 (SEDAR 14 SAR, sec. on USVI landings).
#    SEDAR 14 recommends a factor of 1.5 from cleaned to uncleaned weight, consistent with the
#    DPNR convention of 3 cleaned or 2 uncleaned meats per pound (V.I.C. Title 12 Ch. 9A;
#    Queen Conch FMP Regulatory Amendment 2, 2013). The model's conch biomass is soft-tissue
#    (uncleaned meat) weight, so landings from 2004 are multiplied by 1.5 (CV 0.15, because some
#    landings are still reported uncleaned; Regulatory Amendment 2).
#  * Life history (SEDAR 14): von Bertalanffy for St. Croix L_inf 241.7 mm shell length, K 0.42
#    (Berg 1976); meat weight log10(MW, g) = -1.510 + 2.804 log10(L, cm); adult M = 0.52 at
#    4.25 yr (Appeldoorn 1988b), lower for older conch -> M = 0.4 (CV 0.35). Legal size 22.9 cm
#    shell length or 9.5 mm lip; maturity (flared lip) taken at ~22 cm (ASSUMPTION).
#  * Depensation: mating ceases below ~50 adults ha-1 (Stoner & Ray-Culp 2000). Threshold set at
#    0.2 of unfished biomass (CV 0.5, ASSUMPTION: unfished adult densities of a few hundred ha-1).
#  * Survey: NOAA SEFSC radial surveys, northeastern St. Croix, Sep 2010 - Sep 2011 (Doerr & Hill
#    2018, MEPS 594: 119-133): 503 surveys, 302 conch ha-1 (adults 68.5, juveniles 233.5);
#    hard-bottom (colonized pavement) densities ~10 conch ha-1, mostly adults. Soft-tissue weight:
#    adult 229 g (24 cm, SEDAR 14 meat-weight relationship; = 2 uncleaned meats per lb), juvenile
#    41 g (13 cm, mid-range of the juvenile length modes). Biomass = density x weight x habitat
#    area from the model (soft bottom: seagrass + sand + macroalgae; hard bottom: pavement + reef).
#    Representativeness of the NE study area for the island (includes Buck Island Reef NM) is the
#    main uncertainty: q prior 1, CV 0.7. Used as a survey anchor (2011).
#  * Calibration: conch is added to the calibrated groups (settings sir_feasibility_groups).
# Spiny lobster
#  * Benchmark: SEDAR 91 (2025; data through 2023) St. Croix MSY proxy 165,852 lb whole weight,
#    SSB2023/SSB_SPR30% = 2.83, F/F_SPR30% = 0.12; OFL 210,977, ABC 186,063 lb; proposed ACL 176,760
#    lb (Framework Action 4 to the USVI FMPs, Tables 1.1, 1.2 and 2.1; proposed rule FR 2026-21205).
#  * Life history from the SEDAR 91 St. Croix data workshop (see build_life_history_priors.R).
#  * No fishery-independent index was accepted by SEDAR 91 (short series, small samples): lobster
#    CPUE stays held out for validation.
#   Rscript Projects/StCroix_Trap/data-raw/conch_lobster/build_conch_lobster_inputs.R  (repo root)
# ==============================================================================
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
pd <- "Projects/StCroix_Trap"
g <- read.csv(file.path(pd, "data/groups.csv"), stringsAsFactors = FALSE, check.names = FALSE)
h <- read.csv(file.path(pd, "data/habitats.csv"), stringsAsFactors = FALSE, check.names = FALSE)
for (nm in c("landings_conversion", "landings_conversion_cv", "landings_conversion_from", "allee_threshold", "allee_threshold_cv"))
  if (!nm %in% names(g)) g[[nm]] <- NA

# ---- queen conch life history -> x and B_MSY/B0 ---------------------------------
set.seed(91)
pr <- t(replicate(400, {
  M <- rlnorm_cv(1, 0.4, 0.35); K <- rlnorm_cv(1, 0.42, 0.2); li <- rlnorm_cv(1, 24.17, 0.05)
  h <- min(0.99, max(0.3, stats::rnorm(1, 0.75, 0.1)))
  o <- per_recruit_xmsy(M, K, li, lc = 22.9, lm = 22, h = h, a = 0.0309, b = 2.804)
  c(x = o$x, bk = o$Bmsy_over_B0)
}))
i <- g$group == "queen_conch"
g$x_msy[i] <- round(mean(pr[, "x"]), 3); g$x_msy_cv[i] <- round(max(0.2, sd(pr[, "x"]) / mean(pr[, "x"])), 2)
g$bmsy_k[i] <- round(mean(pr[, "bk"]), 3); g$m_nat[i] <- 0.4; g$m_nat_cv[i] <- 0.35
g$landings_conversion[i] <- 1.5; g$landings_conversion_cv[i] <- 0.15; g$landings_conversion_from[i] <- 2004
g$allee_threshold[i] <- 0.2; g$allee_threshold_cv[i] <- 0.5
g$data_status[i] <- "derived: SEDAR 14 life history and meat-weight conversion; NOAA 2010-2011 density survey anchors biomass; Allee threshold and maturity length ASSUMPTION; nursery_dependence PLACEHOLDER"
g$reference[i] <- paste("Per-recruit x and B_MSY/B0 from SEDAR 14 St. Croix growth (L_inf 241.7 mm, K 0.42; Berg 1976), meat weight log10(MW)=-1.510+2.804 log10(L),",
  "M 0.4 (adult M 0.52 at 4.25 yr, Appeldoorn 1988b), legal size 22.9 cm, maturity ~22 cm; landings x1.5 from 2004 (cleaned -> uncleaned meat, SEDAR 14);",
  "depensation threshold 0.2 K (mating ceases < ~50 adults/ha, Stoner & Ray-Culp 2000); biomass anchored on Doerr & Hill (2018) 2010-2011 survey")
# lobster: maturity / length-weight now from SEDAR 91 (applied in build_life_history_priors.R)
j <- g$group == "spiny_lobster"
g$reference[j] <- sub("SEDAR 57 M ~0.34", "SEDAR 57/91 M 0.34; SEDAR 91 St. Croix L50 91.5 mm CL and TIP length-weight (b 2.339)", g$reference[j])
write.csv(g, file.path(pd, "data/groups.csv"), row.names = FALSE, na = "")

# ---- conch survey anchor (soft-tissue biomass, t) --------------------------------
w_ad <- 10^(-1.510 + 2.804 * log10(24)) / 1000      # kg, adult (24 cm)
w_juv <- 10^(-1.510 + 2.804 * log10(13)) / 1000     # kg, juvenile (13 cm)
soft <- (68.5 * w_ad + 233.5 * w_juv) / 10          # t km-2 (kg ha-1 / 10)
hard <- (9.2 * w_ad + 1.7 * w_juv) / 10             # pavement with channels: ~10.9 conch ha-1, 9.2 adults
hp <- read_ttm_project(pd)$habitats; area <- setNames(hp$area_km2, hp$habitat)
A_soft <- sum(area[c("seagrass", "sand", "macroalgae")], na.rm = TRUE); A_hard <- sum(area[c("colonized_pavement", "coral_reef")], na.rm = TRUE)
B_conch <- soft * A_soft + hard * A_hard
message(sprintf("Conch soft-tissue density: soft bottom %.2f, hard bottom %.2f t/km2; biomass %.0f t (%.0f + %.0f km2)", soft, hard, B_conch, A_soft, A_hard))
ix <- read.csv(file.path(pd, "data/indices.csv"), stringsAsFactors = FALSE)
ix <- ix[ix$index != "Survey_abs_queen_conch", ]
add <- ix[0, ]; add[1, ] <- NA
add$year <- 2011; add$index <- "Survey_abs_queen_conch"; add$group <- "queen_conch"; add$value <- round(B_conch, 1)
add$cv <- 0.3; add$lambda <- 1; add$role <- "anchor"; add$type <- "absolute"; add$q_prior <- 1; add$q_cv <- 0.7
add$data_status <- "published: NOAA SEFSC radial surveys 2010-2011, NE St. Croix (Doerr & Hill 2018); expansion to island habitat ASSUMPTION"
add$reference <- "Adults 68.5 ha-1 (229 g soft tissue), juveniles 233.5 ha-1 (41 g) on soft bottom; ~10 ha-1 on hard bottom; x model habitat areas; q prior 1 (CV 0.7) for representativeness"
if ("fishery_dependent" %in% names(add)) add$fishery_dependent <- FALSE
ix <- rbind(ix, add)
write.csv(ix, file.path(pd, "data/indices.csv"), row.names = FALSE, na = "")

# ---- lobster benchmarks: SEDAR 91 ------------------------------------------------
bm <- read.csv(file.path(pd, "data/benchmarks.csv"), stringsAsFactors = FALSE)
bm <- bm[bm$group != "spiny_lobster", ]
lob <- data.frame(group = "spiny_lobster", metric = c("MSY_proxy", "OFL", "ABC", "ACL"),
                  value_lb = c(165852, 210977, 186063, 176760), use_in_sir = c(TRUE, FALSE, FALSE, FALSE),
                  sir_cv = c(0.25, NA, NA, NA), year = c(2025, 2026, 2026, 2026),
                  data_status = c("published", "published", "published", "proposed"),
                  reference = c("SEDAR 91 St. Croix (2025): MSY proxy, lb whole weight (Framework Action 4, Table 1.1)",
                                "SEDAR 91 constant-catch OFL (Framework Action 4, Table 1.2)",
                                "SEDAR 91 ABC, sigma 0.5, P* 0.45 (Framework Action 4, Table 1.2)",
                                "Framework Action 4 preferred alternative, 95% of ABC (proposed rule FR 2026-21205)"),
                  stringsAsFactors = FALSE)
for (cc in setdiff(names(bm), names(lob))) lob[[cc]] <- NA
bm <- rbind(bm, lob[, names(bm)])
write.csv(bm, file.path(pd, "data/benchmarks.csv"), row.names = FALSE, na = "")

# ---- calibrate conch together with the trap fishery ------------------------------
st <- read.csv(file.path(pd, "data/settings.csv"), stringsAsFactors = FALSE)
k <- st[[1]] == "sir_feasibility_groups"
st[k, 2] <- "trap;queen_conch"
st[k, 3] <- "Calibration covers the trap fishery (trap-relevant groups and assessed stocks) plus queen conch (dive fishery, a major St. Croix fishery)"
write.csv(st, file.path(pd, "data/settings.csv"), row.names = FALSE)
