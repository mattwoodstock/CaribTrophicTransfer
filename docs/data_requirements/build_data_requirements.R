# ==============================================================================
# Build docs/data_requirements.md: every data requirement, likely public and
# private sources organized by St. Croix FMP unit, the current status of each in
# the model, and the model's formal sensitivity (Sobol') to each data source.
#   Rscript docs/data_requirements/build_data_requirements.R     (repository root)
# Inputs: Projects/StThomas_Trap/output/tables/sobol_indices.csv (run_sobol.R),
#         data_influence.csv (run_stthomas.R), value_of_information_streams.csv.
# ==============================================================================
td <- "Projects/StThomas_Trap/output/tables"
rd <- function(f) { p <- file.path(td, f); if (file.exists(p)) read.csv(p, stringsAsFactors = FALSE) else NULL }
rawp <- "Projects/StThomas_Trap/output/sobol_raw.rds"; nb <- if (file.exists(rawp)) nrow(readRDS(rawp)$FA) else NA
sob <- rd("sobol_indices.csv"); infl <- rd("data_influence.csv"); sdo <- rd("sobol_output_sd.csv")
fmt_si <- function(o, f) {
  if (is.null(sob)) return("n/a")
  z <- sob[sob$output == o & sob$factor %in% f, ]
  if (!nrow(z)) return("n/a")
  st <- sum(pmax(0, z$ST)); lo <- sum(pmax(0, z$ST_lo)); hi <- sum(pmax(0, z$ST_hi))
  sprintf("%.2f (%.2f–%.2f)", min(st, 1), min(lo, 1), min(hi, 1))
}
rank_lab <- function(o, f) {
  if (is.null(sob)) return("")
  z <- sob[sob$output == o, ]; if (!nrow(z)) return("")
  r <- rank(-z$ST, ties.method = "min"); k <- min(r[z$factor %in% f])
  if (!is.finite(k) || max(z$ST[z$factor %in% f]) < 0.005) "—" else sprintf("#%d of %d", as.integer(k), nrow(z))
}
infl_lab <- function(g, what) {
  if (is.null(infl)) return("n/a")
  key <- switch(what, landings = paste0("Landings (catch feasibility): ", g), bench = paste0("Assessment benchmark: ", g), NULL)
  if (is.null(key)) return("—")
  z <- infl[infl$group == g & infl$data_source == key, ]
  if (!nrow(z)) return("—")
  sprintf("%+.0f%% median; interval ×%.2f", 100 * (exp(z$shift_median_log[1]) - 1), z$width_ratio[1])
}

# ---- FMP units -----------------------------------------------------------------
units <- list(
  list(unit = "Spiny lobster", species = "*Panulirus argus*", group = "spiny_lobster"),
  list(unit = "Queen conch", species = "*Aliger gigas*", group = "queen_conch"),
  list(unit = "Triggerfish (queen triggerfish)", species = "*Balistes vetula*", group = "queen_triggerfish"),
  list(unit = "Parrotfish 2", species = "princess, queen, redband, redfin, redtail, stoplight, striped parrotfish", group = "parrotfish_2"),
  list(unit = "Parrotfish 1 (harvest prohibited)", species = "blue, midnight, rainbow parrotfish", group = "parrotfish_1"),
  list(unit = "Surgeonfish", species = "blue tang, doctorfish, ocean surgeonfish", group = "surgeonfishes"),
  list(unit = "Grunts", species = "bluestriped, white grunt", group = "grunts"),
  list(unit = "Snapper 3, 4, 5 (shallow)", species = "gray, lane, mutton snapper, schoolmaster", group = "snappers_shallow"),
  list(unit = "Snapper 6", species = "yellowtail snapper", group = "yellowtail_snapper"),
  list(unit = "Snapper 1, 2 (deep)", species = "black, blackfin, silk, vermilion, queen snapper", group = "snappers_deep"),
  list(unit = "Grouper 3–6", species = "coney, graysby, red hind, rock hind, black, red, tiger, yellowfin, misty grouper", group = "groupers_shallow"),
  list(unit = "Squirrelfish", species = "longspine squirrelfish", group = "squirrelfishes"),
  list(unit = "Angelfish", species = "French, gray, queen angelfish", group = "angelfishes"),
  list(unit = "Dolphinfish and wahoo", species = "*Coryphaena hippurus*, *Acanthocybium solandri*", group = "pelagics"),
  list(unit = "Non-FMP trap bycatch: boxfishes", species = "trunkfishes, cowfishes", group = "boxfishes"),
  list(unit = "Non-FMP trap bycatch: goatfishes", species = "spotted, yellow goatfish", group = "goatfishes"),
  list(unit = "Non-FMP trap bycatch: wrasses", species = "hogfish and other wrasses", group = "wrasses_hogfish"),
  list(unit = "Non-FMP: jacks", species = "bar, horse-eye, crevalle jack and others", group = "jacks"),
  list(unit = "Non-FMP trap bycatch: porgies", species = "jolthead, saucereye porgy and others", group = "porgies"))

ncrmp_groups <- c("parrotfish_2", "surgeonfishes", "grunts", "snappers_shallow", "groupers_shallow", "squirrelfishes",
                  "angelfishes", "queen_triggerfish", "boxfishes", "goatfishes", "wrasses_hogfish", "porgies")
src <- function(g) {
  pub_land <- if (g == "spiny_lobster") "SEDAR91-DW-09 (St. Croix lobster landings by gear 1975–2023); NOAA ACL monitoring (2020–2024)"
    else if (g == "queen_triggerfish") "SEDAR80-WP-10 (QT landings and trips by gear 1998–2019); NOAA ACL monitoring (2012–2024)"
    else if (g == "queen_conch") "NOAA ACL monitoring, Queen Conch FMP (2012–2019) and St. Croix FMP (2020–2024); SEDAR 14 (landings reported as cleaned meat from 2004; ×1.5 to uncleaned/soft tissue)"
    else if (g == "pelagics") "NOAA ACL monitoring, St. Croix FMP (dolphinfish, wahoo 2020–2024)"
    else if (g == "parrotfish_1") "none (harvest prohibited)"
    else if (g %in% c("boxfishes", "goatfishes", "wrasses_hogfish", "jacks", "porgies")) "NOAA historical ACL monitoring, Reef Fish FMP (2012–2019); not monitored after 2019"
    else "NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024)"
  stat_land <- if (g %in% c("spiny_lobster", "queen_triggerfish")) "real (published); gear split published"
    else if (g == "queen_conch") "real 2012–2024; converted to soft-tissue weight (×1.5 from 2004, CV 0.15); earlier years from composition (assumption); all dive"
    else if (g == "parrotfish_1") "zero (prohibited)"
    else if (g %in% c("boxfishes", "goatfishes", "wrasses_hogfish", "jacks", "porgies")) "real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed"
    else "real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed"
  fi_pub <- if (g %in% ncrmp_groups) "NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670)"
    else if (g == "spiny_lobster") "none accepted: SEDAR 91 rejected the UVI/SEFSC and NPS fishery-independent studies as indices (short series, small samples); NCRMP counts fish only"
    else if (g == "queen_conch") "NOAA SEFSC radial surveys NE St. Croix 2010–2011 (Doerr & Hill 2018: 68.5 adults and 233.5 juveniles per ha); SEAMAP-C and DPNR conch surveys (Gordon 2002, 2010)"
    else if (g == "pelagics") "none (highly migratory); ICCAT/regional CPUE"
    else if (g == "parrotfish_1") "NCRMP RVC (rare in counts); NCEI 0172377 parrotfish 2001–2016"
    else "NCRMP RVC (rarely encountered in point counts)"
  fi_stat <- if (g %in% ncrmp_groups) "real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation"
    else if (g == "queen_conch") "real: 2010–2011 survey anchors biomass (266 t soft tissue; island expansion an assumption, q CV 0.7)"
    else if (g == "queen_triggerfish") "real" else "not available (prior only)"
  lh_pub <- if (g == "spiny_lobster") "SEDAR 91 St. Croix data workshop (M 0.34; L∞ 184 mm CL, K 0.24; L50 91–92 mm CL; St. Croix TIP length–weight); SeaLifeBase (AquaMaps thermal range)"
    else if (g == "queen_triggerfish") "St. Croix QT SAR 2024 (M 0.18, K 0.15, Linf 43 cm, L50 21.4 cm); SEDAR80-RD02 (USVI age and growth)"
    else if (g == "queen_conch") "SEDAR 14 (St. Croix growth L∞ 241.7 mm, K 0.42; meat weight–length; adult M 0.52 at 4.25 yr); Stoner & Ray-Culp 2000 (mating ceases below ~50 adults/ha)"
    else "FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis"
  private <- if (g == "parrotfish_1") "—"
    else "SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records"
  bench <- if (g == "spiny_lobster") "SEDAR 91 St. Croix (2025): MSY proxy 165,852 lb whole weight (used in calibration), SSB/SSB_SPR30% 2.83, F/F_SPR30% 0.12; OFL 210,977, ABC 186,063, proposed ACL 176,760 lb (Framework Action 4)"
    else if (g == "queen_triggerfish") "St. Croix QT SAR 2024: long-term yield at F_SPR40% 22,025 lb (used in calibration); OFL 22,773 lb"
    else if (g %in% c("pelagics", "queen_conch", "parrotfish_2", "snappers_shallow", "snappers_deep", "yellowtail_snapper", "grunts", "groupers_shallow", "squirrelfishes", "surgeonfishes", "angelfishes")) "ACL only (Federal Register 2022-19409); no assessment"
    else "none"
  list(pub_land = pub_land, stat_land = stat_land, fi_pub = fi_pub, fi_stat = fi_stat, lh_pub = lh_pub, private = private, bench = bench)
}

out <- c("# Data Requirements, Sources and Model Sensitivity",
  "",
  "This document lists every data requirement of CaribTTM for the St. Croix trap fishery. For each Fishery Management Plan (FMP) unit it gives the likely **public** and **private (confidential or unpublished)** sources, the **current status** of the input in the model, and the model's **sensitivity** to it. The tables are generated from the project inputs and the model outputs by `docs/data_requirements/build_data_requirements.R`.",
  "",
  "**How sensitivity is measured.** Two complementary formal analyses are reported:",
  "",
  "1. **Global (prior) sensitivity: Sobol' total-order index (ST).** This is the share of the variance of log reference-year MMSY that a data source's uncertainty explains, including its interactions with other inputs (Saltelli et al. 2010; Jansen 1999). It comes from a grouped Saltelli design with one factor per data source, and 90% bootstrap intervals are shown in parentheses. Values range from 0 (no influence) to 1 (all variance). ST answers the question: **how much uncertainty would remain if we learned everything except this data source?**",
  "2. **Posterior data influence (leave-one-source-out).** Each likelihood component of the calibrated model is removed in turn: the two assessment MSY proxies and each group's catch-feasibility constraint. The posterior is re-weighted, and the shift of the posterior median MMSY and the change in interval width are reported. This answers: **how much does this data source currently drive the calibrated answer?** NCRMP surveys are not likelihood terms. They set each surveyed group's biomass inside every draw (survey-anchored partitioning), so their influence is measured by the Sobol' `biomass surveys` factor.",
  "",
  "The two measures can disagree, and that is informative. A data source can matter a great deal in the prior (large ST) yet already be well constrained in the posterior by another source, or the reverse.",
  "",
  "Sobol' runs and settings: `Projects/StThomas_Trap/run_sobol.R`; methods: Technical Memorandum, chapter \"Uncertainty, calibration, validation and robustness\", and Model Description §21–22.",
  "")

checklist <- data.frame(
  area = c(rep("Fishery-dependent", 6), rep("Fishery-independent and assessment", 5), rep("Life history and ecology", 7), rep("Habitat and production", 6), rep("Environment and disturbance", 5)),
  req = c("Commercial landings by year, FMP unit and gear (1983–present)", "Reporting expansion factor (unreported share of removals)", "Fishing effort by gear (trips; ideally trap hauls, soak days, dive hours)", "Gear split of each unit's landings", "Recreational and subsistence removals", "Length compositions of the catch (TIP)",
          "Fishery-independent biomass density by unit and habitat stratum (with survey frame)", "Survey detectability / availability (share of the stock on the survey frame)", "Assessment benchmarks (equilibrium MSY or proxy, OFL, ABC, ACL)", "Standardized CPUE and survey indices (for validation)", "No-take area extent by habitat",
          "Natural mortality (M)", "Growth, length–weight and maturity (per-recruit MSY fraction x)", "Gear selectivity (L50 by unit)", "Production-to-biomass ratio (P/B)", "Diet composition by trophic pool", "Habitat use (preference matrix)", "Larval supply / open-recruitment share and immigration",
          "Habitat areas (benthic map, bathymetry)", "Benthic net primary production by habitat", "Pelagic net primary production", "Food-web fraction of NPP", "Trophic transfer efficiency", "Biomass of non-fishery competitor groups",
          "Sea-surface temperature, degree heating weeks, light attenuation", "Coral cover, bleaching mortality, coral growth", "Sargassum and lionfish indices", "Hurricane tracks, intensity and damage (NPP, coral, traps)", "Initial (1983) depletion"),
  input = c("landings.csv", "settings.csv: catch_expansion, catch_expansion_cv", "effort.csv", "landings.csv: gear", "landings.csv (gear = recreational)", "data-raw/life_history (selectivity)",
            "indices.csv (type = absolute, role = anchor)", "indices.csv: q_prior, q_cv", "benchmarks.csv", "indices.csv (role = validate)", "habitats.csv: closed_fraction",
            "groups.csv: m_nat, m_nat_cv", "groups.csv: x_msy, bmsy_k", "build_life_history_priors.R", "groups.csv: pb, pb_cv", "diet.csv", "habitat_preference.csv", "groups.csv: open_recruitment, immigration_t",
            "habitats.csv: area_km2", "habitats.csv: npp_value, npp_cv", "habitats.csv (pelagic); env_covariates: npp_pelagic_index", "habitats.csv: food_web_fraction", "habitats.csv: tte", "groups.csv (group_type = competitor)",
            "env_covariates.csv", "env_covariates.csv: coral_cover; settings", "env_covariates.csv; env_response.csv", "disturbances.csv", "groups.csv: init_depletion"),
  status = c("Published: lobster (SEDAR91-DW-09) and QT (SEDAR80-WP-10) by gear; other units 2012–2024 from NOAA ACL monitoring; earlier years reconstructed (assumption)", "Published: St. Croix 1974–2002 (SEDAR80-RD17), 1.41 ± 32%", "Published 1998–2019 (all species, by gear); other years derived", "Published for lobster and QT; expert shares for other units", "Not available", "QT published (SEDAR80-WP-06); others not used",
             "NCRMP 2015–2021 for 12 reef-fish units (2021 held out); none for lobster, conch, deepwater snappers, pelagics", "Prior from habitat-use share (CV 0.5)", "Lobster and QT equilibrium MSY proxies; ACLs for others (comparison only)", "QT survey index, QT and lobster CPUE (held out)", "NCRMP sample frame (East End MP no-take share assumed 0.3)",
             "Assessments (lobster, QT); FishBase (Then et al. 2015) for others", "FishBase / assessments; per-recruit priors", "Assumed 15 cm TL; lobster legal minimum", "Opitz (1996) and FishBase", "Opitz (1996); Randall (1967); FishBase TL", "Expert-informed (CV 0.2)", "Literature magnitudes (Kough et al. 2013; Antoni 2017)",
             "NCCOS benthic map; ETOPO 2022 (API)", "Literature rates; deep shelf from light (API)", "Satellite NPP ensemble (API)", "Expert judgement (0.2–0.5)", "0.15 ± 20%", "Opitz (1996)",
             "Public APIs (Coral Reef Watch, OC-CCI, Pathfinder)", "NCRMP 2017–2021; earlier approximate; rates literature-typical", "AFAI (API); NCRMP lionfish densities", "HURDAT2 (API); loss magnitudes assumed", "Expert judgement"),
  factor = c("landings", "landings", "landings", "landings", "", "life_history_x",
             "biomass_surveys", "biomass_surveys", "", "", "",
             "natural_mortality", "life_history_x", "life_history_x", "production_biomass", "diet", "habitat_preference", "recruitment_supply",
             "habitat_areas", "benthic_npp", "pelagic_npp", "food_web_fraction", "transfer_efficiency", "biomass_competitors",
             "environment", "coral_herbivory", "environment", "disturbance", "initial_depletion"),
  stringsAsFactors = FALSE)
checklist <- rbind(checklist[1:11, ], data.frame(area = "Fishery-independent and assessment",
  req = "Annual abundance series for recruitment variability (survey trends; recruit or puerulus surveys)",
  input = "indices.csv (role = anchor or trend); settings: rec_sd, rec_ar1",
  status = "NCRMP 2015–2019 and the QT visual survey 2001–2019 condition the recruitment deviations of 12 groups; none for lobster, conch or deepwater snappers",
  factor = "recruitment_variability", stringsAsFactors = FALSE), checklist[-(1:11), ])
st_tot <- vapply(checklist$factor, function(f) if (!nzchar(f)) "posterior only / not modelled" else fmt_si("total", f), "")
out <- c(out, "## Complete list of data requirements", "",
  "Every input the model uses, grouped by area, with its input file and field, its status in the St. Croix configuration, and the Sobol' factor through which its uncertainty is propagated (total-order index on total trap-focus MMSY). Benchmarks and validation indices enter only the calibration or validation, not the prior.", "",
  "| # | Area | Data requirement | Model input | Status (St. Croix) | Sobol' ST on total MMSY |", "|---|---|---|---|---|---|",
  sprintf("| %d | %s | %s | `%s` | %s | %s |", seq_len(nrow(checklist)), checklist$area, checklist$req, checklist$input, checklist$status, st_tot), "")
if (!is.null(sob)) {
  tot <- sob[sob$output == "total", ]; tot <- tot[order(-tot$ST), ]
  out <- c(out, "## 1. Overall ranking: which data sources matter most for total trap-fishery MMSY", "",
    "| Rank | Data source (Sobol' factor) | First-order S1 (90% CI) | Total-order ST (90% CI) |", "|---|---|---|---|",
    sprintf("| %d | %s | %.2f (%.2f–%.2f) | %.2f (%.2f–%.2f) |", seq_len(nrow(tot)), gsub("_", " ", tot$factor),
            pmax(0, tot$S1), pmax(0, tot$S1_lo), pmax(0, tot$S1_hi), pmax(0, tot$ST), pmax(0, tot$ST_lo), pmax(0, tot$ST_hi)), "",
    sprintf("Design: N = %s base samples × (21 factors + 2) = %s model evaluations, each with survey anchoring. Output: log of summed 2022–2024 MMSY of the 13 trap-focus groups. Bootstrap: 300 replicates.", nb, format(nb * 23, big.mark = ",")), "")
}

# ---- key findings (computed) --------------------------------------------------
if (!is.null(sob)) {
  ST <- function(o, f) sum(pmax(0, sob$ST[sob$output == o & sob$factor %in% f]))
  unit_g <- vapply(units, `[[`, "", "group"); unit_n <- setNames(vapply(units, `[[`, "", "unit"), unit_g)
  unit_g <- intersect(unit_g, unique(sob$output))
  top <- vapply(unit_g, function(g) { z <- sob[sob$output == g, ]; z$factor[which.max(z$ST)] }, "")
  energy <- c("benthic_npp", "transfer_efficiency", "food_web_fraction", "production_biomass", "biomass_competitors", "pelagic_npp", "carbon_conversion")
  e_units <- unit_g[vapply(unit_g, function(g) ST(g, energy) > 0.3, NA) & !unit_g %in% ncrmp_groups]
  l_units <- unit_g[vapply(unit_g, function(g) ST(g, "landings") > 0.1, NA)]
  p_units <- unit_g[vapply(unit_g, function(g) ST(g, "process_error") > 0.1, NA)]
  zero <- sob$factor[sob$output == "total" & sob$ST < 0.005]
  lst <- function(x) { x <- unit_n[x]; if (length(x) < 2) x else paste(paste(x[-length(x)], collapse = "; "), "and", x[length(x)]) }
  bi <- function(g) { if (is.null(infl)) return(NULL); z <- infl[infl$group == g & infl$data_source == paste0("Assessment benchmark: ", g), ]
    if (!nrow(z)) NULL else sprintf("%s (median %+.0f%%, interval ×%.1f)", unit_n[g], 100 * (exp(z$shift_median_log) - 1), z$width_ratio) }
  out <- c(out, "## Key findings", "",
    sprintf("1. **Fishery-independent surveys are the most valuable data, through two routes.** Together they explain %.0f%% of the variance of total trap-fishery MMSY.\n   * **Survey biomass level** (ST %.2f): NCRMP sampling error and detectability, or the biomass prior where no survey exists. For surveyed units the detectability prior dominates by construction. Its CV is 0.5, against a sampling-error CV of 0.13–0.19 for the three-survey mean, and it expresses what share of each unit's stock lies on the hard-bottom survey frame and is seen by divers.\n   * **Recruitment variability in the survey years** (ST %.2f). Surveys anchor productivity, so an unknown recruitment pulse in the survey years changes the productivity the model infers from them. This factor is large for every surveyed unit (ST 0.30–0.51) and near zero for units without surveys. Longer and more frequent survey series, which the calibration already uses to condition the deviations, reduce it directly.\n\n   One of these two factors is the top-ranked source for %d of %d FMP and model units.",
            100 * min(1, ST("total", c("biomass_surveys", "recruitment_variability"))), ST("total", "biomass_surveys"), ST("total", "recruitment_variability"),
            sum(top %in% c("biomass_surveys", "recruitment_variability")), length(top)),
    sprintf("2. **Life history is next.** Natural mortality (ST %.2f) and the per-recruit MSY fraction x, which depends on growth, maturity and selectivity (ST %.2f), together explain about a quarter to a third of the variance. MMSY = x·M·K, so these scale yield directly once surveys fix biomass.",
            ST("total", "natural_mortality"), ST("total", "life_history_x")),
    sprintf("3. **For units without a survey, the energy budget matters.** Benthic NPP, transfer efficiency, food-web fraction, P/B and competitor biomass have a combined ST above 0.3 for: %s. For these units, primary-production and food-web studies (or a biomass survey) would reduce uncertainty most.", lst(e_units)),
    sprintf("4. **Landings data matter where catch is large relative to the stock.** For %s, the historical landings and expansion factor have ST > 0.1: catch is large relative to these stocks, so the landings record shapes the biomass path the surveys are matched against. Except for queen triggerfish (published from 1998), their pre-2012 landings are reconstructed from all-species totals and 2012–2016 composition (an assumption). Species-level confidential landings (SEFSC CCL) would resolve this.", lst(l_units)),
    if (length(p_units)) sprintf("5. **Process variability matters for** %s (process-error ST > 0.1). Annual process deviations change the biomass path under the observed landings, and therefore the productivity needed to match the survey biomass. Longer and more frequent survey series would average this out.", lst(p_units)) else NULL,
    sprintf("%s. **Not priorities for MMSY:** %s (ST < 0.005). Recruitment supply here means the open-recruitment share and immigration, not year-to-year recruitment variability. Coral–herbivory and recruitment supply act only in projections or leave MMSY = x·M·K unchanged by construction. They still matter for projected status and scenario results.",
            if (length(p_units)) "6" else "5", paste(gsub("_", " ", zero), collapse = ", ")),
    if (!is.null(infl)) sprintf("%s. **In the calibrated posterior, the assessment MSY proxies dominate for the two assessed stocks.** Removing a stock's proxy changes it substantially: %s. Each catch-feasibility constraint shifts its unit's median by at most %.0f%%.",
            if (length(p_units)) "7" else "6", paste(c(bi("spiny_lobster"), bi("queen_triggerfish")), collapse = "; "),
            100 * max(abs(exp(infl$shift_median_log[grepl("^Landings", infl$data_source) & !grepl("all groups", infl$data_source) & mapply(function(a, b) grepl(b, a), infl$data_source, infl$group)]) - 1))) else NULL,
    if (!is.null(loo <- rd("validation_loo_benchmarks.csv"))) {
      q <- loo[grepl("^queen", loo$held_out), ]; l <- loo[grepl("^spiny", loo$held_out), ]
      sprintf("%s. **Surveys and the assessment disagree on queen triggerfish scale.** With its MSY proxy withheld, the survey-anchored model predicts %s lb (90%% %s–%s) against the assessment's %s lb, about %.1f× higher. Lobster, which has no survey, is predicted at %s lb against %s lb, inside its wide interval. Either NCRMP detectability for queen triggerfish is higher than the habitat-use prior assumes (more of the stock is counted), or the per-recruit yield fraction is lower than the SAR life history implies. A detectability calibration would resolve this directly.",
              if (length(p_units)) "8" else "7", format(round(q$pred_p50, -2), big.mark = ","), format(round(q$pred_p05, -2), big.mark = ","), format(round(q$pred_p95, -2), big.mark = ","),
              format(q$benchmark_lb, big.mark = ","), q$ratio_pred_to_benchmark, format(round(l$pred_p50, -3), big.mark = ","), format(l$benchmark_lb, big.mark = ","))
    } else NULL,
    "",
    "**Recommended data priorities** (by expected variance reduction and feasibility):", "",
    "1. **More frequent surveys and survey detectability.** Annual rather than biennial NCRMP surveys would pin down the recruitment state in the survey years (the top Sobol' factor). Calibrate diver counts against an absolute method (paired trap–visual or video surveys), and extend surveys to the 30–100 m shelf and Lang Bank.",
    "2. **Biomass surveys for unsurveyed units.** Lobster and conch density surveys (DPNR/UVI, SEAMAP-C), and deepwater snapper and pelagic indices.",
    "3. **Life history.** St. Croix otolith ages (SEFSC) and TIP lengths for growth, M and selectivity of the reef-fish units, especially parrotfish, surgeonfish, squirrelfish and goatfish (life-history ST 0.1–0.4).",
    "4. **Species-level landings.** Confidential SEFSC Caribbean Commercial Landings by species and gear, 1983–2011, to replace the composition reconstruction for snappers, angelfishes and groupers.",
    "5. **Energy-budget studies.** St. Croix benthic production, transfer efficiency and competitor biomass, which matter mainly for lobster, yellowtail and deepwater snappers, jacks and pelagics.", "")
}
# ---- ecosystem-level requirements --------------------------------------------
eco <- data.frame(
  req = c("Benthic primary production by habitat", "Pelagic primary production", "Trophic transfer efficiency",
          "Food-web (detrital) fraction of NPP", "Habitat areas and quality (coral cover)", "Biomass of non-fishery competitors",
          "Diet composition", "Habitat use (preferences)", "Environmental drivers (SST, DHW, Kd490, Sargassum, lionfish)",
          "Hurricanes, trap losses and ghost fishing", "Coral growth, bleaching and herbivory", "Larval supply / connectivity",
          "Initial (1983) depletion", "Reporting expansion factor"),
  factor = c("benthic_npp", "pelagic_npp", "transfer_efficiency", "food_web_fraction", "habitat_areas", "biomass_surveys",
             "diet", "habitat_preference", "environment", "disturbance", "coral_herbivory", "recruitment_supply",
             "initial_depletion", "landings"),
  public = c("Literature rates (Adey & Steneck 1985 St. Croix; Naumann et al. 2013; Juman 2005a; Wanders 1976; Gattuso et al. 1998); deeper shelf from ETOPO 2022 + OC-CCI Kd490 + SeaWiFS/MODIS PAR (APIs)",
             "Satellite NPP ensemble (MODIS VGPM, VIIRS; NOAA PFEG ERDDAP); computed VGPM/Eppley (OC-CCI, CRW, PAR); CMIP6 projections",
             "Literature (Pauly & Christensen 1995; SEDAR103-DW-20); Ecopath models (Opitz 1996)",
             "Ecopath detritus flows (Opitz 1996); literature",
             "NOAA NCCOS 2002 USVI benthic habitat map (ArcGIS REST); NCRMP sample frame (NTOT); NCRMP benthic surveys (coral cover 2017–2021); ETOPO 2022",
             "Opitz (1996) balanced model; NCRMP RVC (small reef fish); literature on invertebrate densities",
             "Randall (1967); Opitz (1996); FishBase trophic levels; stable-isotope studies",
             "NCRMP occupancy by stratum (public data); FishBase/SeaLifeBase habitat fields",
             "Coral Reef Watch, Pathfinder, OC-CCI, USF AFAI (NOAA ERDDAP APIs); NCRMP lionfish density (NCEI)",
             "NHC HURDAT2 (API); Clark et al. 2012 (NOAA TM NOS NCCOS 147, trap loss); Renchen et al. 2010; Arthur et al. 2014",
             "NCRMP benthic surveys (NCEI); Mumby et al. 2006, 2007",
             "Kough, Paris & Butler 2013; Antoni 2017 (QT genetics); biophysical connectivity models",
             "SEDAR assessments (relative biomass trajectories); historical CPUE",
             "SEDAR80-RD17 (St. Croix expansion factors 1974–2002)"),
  private = c("St. Croix-specific benthic metabolism measurements (UVI, NPS Buck Island; unpublished)", "—",
              "Site-specific Ecopath/EwE updates (unpublished)", "—",
              "Higher-resolution habitat maps (NCCOS 2017 for STT/STJ only; St. Croix update needed)",
              "UVI/DPNR invertebrate surveys (unpublished)", "Gut-content and isotope data (UVI theses)",
              "Telemetry (e.g., SEDAR80-RD03 QT home range, St. Croix)", "TCRMP temperature loggers (UVI, by request)",
              "DPNR trap-loss reports after hurricanes; disaster-assistance records", "TCRMP benthic time series (UVI, by request)",
              "CARICOOS/biophysical model output (by request)", "—", "DPNR license and compliance records"),
  stringsAsFactors = FALSE)
out <- c(out, "## 2. Ecosystem-level data requirements", "",
  "| Data requirement | Public sources | Private / unpublished sources | Sobol' ST on total MMSY (90% CI) | Rank |", "|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s |", eco$req, eco$public, eco$private, vapply(eco$factor, function(f) fmt_si("total", f), ""),
          vapply(eco$factor, function(f) rank_lab("total", f), "")), "")
# ---- by FMP unit ---------------------------------------------------------------
out <- c(out, "## 3. Data requirements and sources by FMP unit", "",
  "Sensitivity columns give the Sobol' total-order index of **that unit's** log MMSY to each data source (90% bootstrap interval) and its rank among the 21 data-source factors. For groups without a survey, the `biomass surveys` factor is the uncertainty of the biomass prior that a survey would replace. The last column gives the posterior effect of removing the unit's own catch-feasibility constraint or assessment benchmark from the calibration.", "")
summ_rows <- list()
for (u in units) {
  g <- u$group; s <- src(g)
  o <- g
  rows <- data.frame(
    req = c("Commercial landings by year and gear", "Fishing effort (trips, traps hauled, soak time, dive hours)",
            "Fishery-independent abundance / biomass", "Life history (natural mortality, growth, maturity, selectivity)",
            "Assessment reference points / benchmarks", "Habitat use and diet", "Length compositions (catch)"),
    pub = c(s$pub_land, "SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019)", s$fi_pub, s$lh_pub, s$bench,
            "Randall (1967); FishBase/SeaLifeBase; NCRMP strata", if (g == "queen_triggerfish") "SEDAR80-WP-06 (St. Croix TIP lengths)" else if (g == "spiny_lobster") "SEDAR 91 St. Croix TIP lengths (21,100 carapace lengths 1981–2023; no size difference among gears)" else if (g == "queen_conch") "SEDAR 14; Doerr & Hill (2018) shell length and lip thickness" else "SEDAR data-workshop summaries where assessed"),
    priv = c(s$private, "SEFSC/DPNR commercial trip reports; DPNR licenses", if (g %in% c("spiny_lobster", "queen_conch")) "DPNR/UVI survey data (unpublished)" else "TCRMP fish data (UVI, by request)",
             "SEFSC Caribbean Fisheries Branch otolith ageing data", "—", "Telemetry and gut-content studies (unpublished)", "SEFSC TIP database (confidential)"),
    status = c(s$stat_land, "real 1998–2019 (all species); other years derived from landings (assumption)", s$fi_stat,
               if (g %in% c("spiny_lobster", "queen_triggerfish")) "assessment values" else if (g == "queen_conch") "SEDAR 14 values (per-recruit x 0.28, M 0.4); maturity length and Allee threshold 0.2 K assumed" else "FishBase-derived priors (per-recruit x, M)",
               if (g %in% c("spiny_lobster", "queen_triggerfish")) "real (calibration anchor)" else "comparison only",
               "expert-informed preferences (CV 0.2); Opitz/Randall diets", "used only to derive selectivity (assumption 15 cm)"),
    fac = I(list("landings", "landings", "biomass_surveys", c("life_history_x", "natural_mortality", "production_biomass"),
                 "none", c("habitat_preference", "diet"), "life_history_x")),
    stringsAsFactors = FALSE)
  sens <- vapply(rows$fac, function(f) if (length(f) == 1 && f == "none") "not in prior (posterior only)" else fmt_si(o, f), "")
  rk <- vapply(rows$fac, function(f) if (length(f) == 1 && f == "none") "" else rank_lab(o, f), "")
  pinf <- c(infl_lab(g, "landings"), "—", "survey anchors biomass in every draw (see Sobol')", "—", infl_lab(g, "bench"), "—", "—")
  out <- c(out, sprintf("### %s", u$unit), "", sprintf("Species: %s. Model group: `%s`.", u$species, g), "",
    "| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |", "|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s | %s |", rows$req, rows$pub, rows$priv, rows$status, sens, rk,
            if (g %in% ncrmp_groups) pinf else replace(pinf, 3, "—")), "")
  summ_rows[[g]] <- data.frame(unit = u$unit, surveys = fmt_si(o, "biomass_surveys"), life = fmt_si(o, c("life_history_x", "natural_mortality", "production_biomass")),
                               landings = fmt_si(o, "landings"), habitat = fmt_si(o, c("habitat_preference", "diet")),
                               production = fmt_si(o, c("benthic_npp", "transfer_efficiency", "food_web_fraction")))
}
sm <- do.call(rbind, summ_rows)
out <- c(out, "## 4. Summary matrix: Sobol' total-order index by FMP unit and data type", "",
  "| FMP unit | Biomass surveys | Life history (x, M, P/B) | Landings and expansion | Habitat use and diet | Primary production and transfer |", "|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s |", sm$unit, sm$surveys, sm$life, sm$landings, sm$habitat, sm$production), "",
  "Notes: indices of grouped factors are summed (an upper bound on their joint total effect). Groups outside the trap focus (queen conch, yellowtail, deepwater snappers, jacks, pelagics) are carried in the food web but not calibrated, so their sensitivities describe prior uncertainty only.", "")
writeLines(out, "docs/data_requirements.md")
message("Wrote docs/data_requirements.md (", length(out), " lines)")
