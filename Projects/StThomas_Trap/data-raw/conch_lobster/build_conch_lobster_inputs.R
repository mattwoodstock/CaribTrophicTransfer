# ==============================================================================
# Queen conch and spiny lobster inputs (St. Thomas/St. John)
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
#  * Survey: no St. Thomas/St. John conch density survey is used (the NOAA 2010-2011 survey,
#    Doerr & Hill 2018, covered northeastern St. Croix). Queen conch harvest is prohibited in STT/STJ federal waters (STT/STJ FMP)
#    (no federal harvest) and has no published district landings series, so it is modelled as an
#    unfished, uncalibrated group.
# Spiny lobster
#  * Benchmark: SEDAR 91 St. Thomas/St. John (2025; data through 2023) MSY proxy 58.93 t (SPR30%),
#    SSB2023/SSB_SPR30% = 1.55, F/F_SPR30% = 0.16 (SAR Tables 8.4-8.5); see build_public_benchmarks_indices.R.
#  * Life history from the SEDAR 91 data workshop (St. Thomas/St. John length-weight) (see build_life_history_priors.R).
#  * No fishery-independent index was accepted by SEDAR 91 (short series, small samples): lobster
#    CPUE stays held out for validation.
#   Rscript Projects/StThomas_Trap/data-raw/conch_lobster/build_conch_lobster_inputs.R  (repo root)
# ==============================================================================
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
pd <- "Projects/StThomas_Trap"
g <- read.csv(file.path(pd, "data_assumed/groups.csv"), stringsAsFactors = FALSE, check.names = FALSE)
h <- read.csv(file.path(pd, "data_assumed/habitats.csv"), stringsAsFactors = FALSE, check.names = FALSE)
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
g$data_status[i] <- "derived: SEDAR 14 life history and meat-weight conversion; no conch survey anchor for STT/STJ; Allee threshold and maturity length ASSUMPTION; nursery_dependence PLACEHOLDER"
g$reference[i] <- paste("Per-recruit x and B_MSY/B0 from SEDAR 14 St. Croix growth (L_inf 241.7 mm, K 0.42; Berg 1976), meat weight log10(MW)=-1.510+2.804 log10(L),",
  "M 0.4 (adult M 0.52 at 4.25 yr, Appeldoorn 1988b), legal size 22.9 cm, maturity ~22 cm; landings x1.5 from 2004 (cleaned -> uncleaned meat, SEDAR 14);",
  "depensation threshold 0.2 K (mating ceases < ~50 adults/ha, Stoner & Ray-Culp 2000)")
# lobster: maturity / length-weight now from SEDAR 91 (applied in build_life_history_priors.R)
j <- g$group == "spiny_lobster"
g$reference[j] <- sub("SEDAR 57 M ~0.34", "SEDAR 57/91 M 0.34; SEDAR 91 St. Thomas/St. John L50 91-92 mm CL and STT/STJ TIP female length-weight (b 2.138)", g$reference[j])
g$harvest_allowed[i] <- FALSE   # harvest prohibited in STT/STJ federal waters (NOAA ACL monitoring page, STT/STJ FMP)
if (!grepl("harvest prohibited", g$data_status[i])) g$data_status[i] <- paste0(g$data_status[i], "; harvest prohibited in STT/STJ federal waters (NOAA Fisheries ACL monitoring page, St. Thomas and St. John FMP)")
write.csv(g, file.path(pd, "data_assumed/groups.csv"), row.names = FALSE, na = "")

# No queen conch survey anchor: the NOAA 2010-2011 density survey (Doerr & Hill 2018) covered
# northeastern St. Croix only. Remove any conch survey row.
ix <- read.csv(file.path(pd, "data_assumed/indices.csv"), stringsAsFactors = FALSE)
ix <- ix[ix$index != "Survey_abs_queen_conch", ]
write.csv(ix, file.path(pd, "data_assumed/indices.csv"), row.names = FALSE, na = "")
# Lobster benchmarks (SEDAR 91 St. Thomas/St. John) are written by
# data-raw/public_fishery/build_public_benchmarks_indices.R.
