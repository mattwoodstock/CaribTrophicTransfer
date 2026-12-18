# ==============================================================================
# Split the St. Thomas/St. John inputs into data/ (documented values only) and data_assumed/
# (complete, runnable).
# ==============================================================================
# data_assumed/ is the complete input set: every value the model needs, including
# expert-judgement values, reconstructed series and placeholder CVs. This script writes
# data/ as a copy of data_assumed/ in which every assumed cell is blank, and lists each
# blanked cell in data_assumed/assumption_register.csv (file, row, column, assumed value,
# category, basis).
#
# What counts as assumed (project decision):
#   expert      expert judgement or an unsourced magnitude
#   reconstructed  series reconstructed from another series (e.g. pre-2012 landings from
#               all-species totals x a later composition), filled confidential cells,
#               carried-forward years
#   placeholder_cv  uncertainty (CV/SD) set by convention rather than estimated
#   statistical_tuning  likelihood/penalty tuning or thresholds chosen without a source
# Rule: a value stays in data/ only if it has a documented source or a documented
# derivation from documented inputs; anything chosen without a source is assumed.
# Values from meta-analyses (e.g. Thorson et al. 2014 sigma_R and rho), from published
# assessments, surveys and data products, and values derived from them by a documented
# method stay in data/.
#
# data/ will not run until its blanks are filled: the model stops and names each missing
# value. Fill data/ from new sources, or copy individual values from data_assumed/.
#
# Run from the repository root:  Rscript Projects/StThomas_Trap/data-raw/build_data_split.R
# ==============================================================================
proj <- "Projects/StThomas_Trap"
src <- file.path(proj, "data_assumed"); dst <- file.path(proj, "data")
rd <- function(f) utils::read.csv(file.path(src, f), check.names = FALSE, stringsAsFactors = FALSE)
reg <- list()
blank <- function(d, file, rows, cols, category, basis, key = 1) {
  rows <- which(rows)
  for (cc in cols) {
    if (!cc %in% names(d)) next
    v <- d[[cc]][rows]; keep <- !(is.na(v) | v == "")
    if (any(keep)) {
      rk <- if (is.character(key)) do.call(paste, c(lapply(key, function(k) d[[k]][rows[keep]]), sep = " | ")) else rows[keep] + 1
      reg[[length(reg) + 1]] <<- data.frame(file = file, row = rk, column = cc, assumed_value = as.character(v[keep]),
                                            category = category, basis = basis, stringsAsFactors = FALSE)
    }
    d[[cc]][rows] <- NA
  }
  d
}
wr <- function(d, f) utils::write.csv(d, file.path(dst, f), row.names = FALSE, na = "")
has <- function(x, pat) grepl(pat, x, ignore.case = TRUE)

unlink(dst, recursive = TRUE); dir.create(dst)
file.copy(file.path(src, "acquired"), dst, recursive = TRUE)
for (f in c("gears.csv", "diet.csv", "scenarios.csv", "data_sources.csv", "disturbances.csv", "nccos_class_map.csv"))
  file.copy(file.path(src, f), file.path(dst, f))

# ---- groups.csv ----------------------------------------------------------------
g <- rd("groups.csv"); fmp <- g$group_type == "fmp"; all <- rep(TRUE, nrow(g)); k <- "group"
g <- blank(g, "groups.csv", all, c("init_depletion", "init_depletion_cv"), "expert",
           "Depletion in 1983 relative to K: expert judgement (no pre-1983 catch or survey data)", k)
g <- blank(g, "groups.csv", all, "refuge_dependence", "expert", "Share of biomass dependent on no-take refuges: expert judgement", k)
g <- blank(g, "groups.csv", all, c("open_recruitment", "open_recruitment_cv"), "expert",
           "Fraction of recruitment supplied from outside the island: expert judgement (lobster larval connectivity)", k)
g <- blank(g, "groups.csv", all, "nursery_dependence", "expert", "Strength of nursery-habitat dependence: expert judgement", k)
g <- blank(g, "groups.csv", all, c("allee_threshold", "allee_threshold_cv"), "expert", "Conch Allee density threshold: expert judgement", k)
g <- blank(g, "groups.csv", all, "energy_density_kJ_g", "expert", "Energy density: no source recorded", k)
g <- blank(g, "groups.csv", all, "process_sd", "placeholder_cv", "Process-error SD set by convention (0.05)", k)
g <- blank(g, "groups.csv", !has(g$reference, "m_nat_cv derived"), "m_nat_cv", "placeholder_cv",
           "Uncertainty set by convention (derived from the trait database where >= 3 M estimates exist)", k)
g <- blank(g, "groups.csv", all, c("partition_cv", "landings_conversion_cv"), "placeholder_cv",
           "Uncertainty set by convention, not estimated", k)
g <- blank(g, "groups.csv", !fmp, c("x_msy", "x_msy_cv", "bmsy_k"), "expert",
           "Non-FMP groups: Schaefer default x = 0.5, B_MSY/K = 0.5 (no life-history analysis)", k)
lc_basis <- paste("Per-recruit value (build_life_history_priors.R) that rests on assumed length at first capture",
  "(traps min(15 cm, 0.6 Linf); hook-and-line = Lm; CV 0.2-0.3), trait CV 0.2, steepness SD 0.1 and, for lobster and",
  "queen triggerfish, an assumed open-recruitment share; documented inputs: M, growth, maturity, L-W, steepness 0.75",
  "(Myers et al. 1999), lobster legal size 8.9 cm CL. Fill from catch length compositions (TIP) for selectivity.")
g <- blank(g, "groups.csv", fmp, c("x_msy", "x_msy_cv", "bmsy_k"), "expert", lc_basis, k)
reg[[length(reg) + 1]] <- data.frame(file = "life_history_draws.csv", row = "all", column = "all",
  assumed_value = "6800 per-recruit draws (group, M, x_msy, Fmsy_over_M, bmsy_k)", category = "expert",
  basis = paste("File omitted from data/.", lc_basis), stringsAsFactors = FALSE)
g <- blank(g, "groups.csv", has(g$data_status, "^(ASSUMPTION|PLACEHOLDER)"), "partition_value", "expert",
           "No matched Opitz (1996) group: wide-prior placeholder biomass", k)
wr(g, "groups.csv")

# ---- habitat_preference.csv: all expert judgement --------------------------------
hp <- rd("habitat_preference.csv")
hp <- blank(hp, "habitat_preference.csv", rep(TRUE, nrow(hp)), setdiff(names(hp), c("group", "data_status", "reference")),
            "expert", "Habitat preference weights: expert judgement (derivable from NCRMP density by habitat stratum)", "group")
wr(hp, "habitat_preference.csv")

# ---- habitats.csv -----------------------------------------------------------------
h <- rd("habitats.csv"); allh <- rep(TRUE, nrow(h))
h <- blank(h, "habitats.csv", allh, c("food_web_fraction", "food_web_fraction_cv"), "expert",
           "Fraction of NPP entering the metazoan food web: expert judgement (0.2-0.5)", "habitat")
h <- blank(h, "habitats.csv", allh, c("tte_cv", "area_cv"), "placeholder_cv", "Uncertainty set by convention", "habitat")
h <- blank(h, "habitats.csv", allh, "tte", "expert",
           "Trophic transfer efficiency 0.15: no source recorded (literature mean ~0.10; Pauly & Christensen 1995)", "habitat")
h <- blank(h, "habitats.csv", h$habitat %in% c("seagrass", "macroalgae"), "npp_cv", "placeholder_cv",
           "NPP CV not taken from the cited study (seagrass CV 0.5 stated as an assumption; macroalgae has no SD)", "habitat")
h <- blank(h, "habitats.csv", h$quality_model == "coral", c("quality_ref", "init_quality"), "expert",
           "Reference and initial coral cover: no source recorded", "habitat")
h <- blank(h, "habitats.csv", has(h$data_status, "closed_fraction PLACEHOLDER|closed_fraction derived.*ASSUMPTION"), "closed_fraction", "expert",
           "No-take share approximated (replace with a GIS overlay of VI Coral Reef NM / STEER / VI National Park no-take zones)", "habitat")
h <- blank(h, "habitats.csv", has(h$data_status, "area PLACEHOLDER"), "area_km2", "expert",
           "Pelagic area = shelf + 10 km buffer (convention)", "habitat")
wr(h, "habitats.csv")

# ---- env_covariates.csv ---------------------------------------------------------
e <- rd("env_covariates.csv")
ea <- has(e$data_status, "^(PLACEHOLDER|ASSUMPTION|approximate)")
e <- blank(e, "env_covariates.csv", ea, c("value", "sd"), "reconstructed",
           "Placeholder or extrapolated covariate (API-acquired series in acquired/ replace SST, DHW and pelagic NPP)",
           c("variable", "year"))
wr(e, "env_covariates.csv")

# ---- env_response.csv -------------------------------------------------------------
r <- rd("env_response.csv"); ra <- has(r$data_status, "PLACEHOLDER"); rk <- c("group", "variable", "target")
r <- blank(r, "env_response.csv", ra, c("sensitivity", "sensitivity_cv", "threshold"), "expert",
           "Response magnitude: placeholder", rk)
r <- blank(r, "env_response.csv", !ra & r$type != "thermal_performance", "sensitivity_cv", "placeholder_cv", "Uncertainty set by convention", rk)
wr(r, "env_response.csv")

# ---- landings.csv / effort.csv ------------------------------------------------------
l <- rd("landings.csv")
l <- blank(l, "landings.csv", has(l$data_status, "^ASSUMPTION"), "landings_lb", "reconstructed",
           "Reconstructed (all-species totals x later composition; filled confidential cells; carried-forward years)",
           c("year", "gear", "group"))
l <- blank(l, "landings.csv", !is.na(l$landings_lb) & has(l$data_status, "gear split ASSUMPTION"), "landings_lb", "expert",
           "Published group total split among gears by expert shares (carried over from the St. Croix case study; no STT/STJ gear split by species group is published)", c("year", "gear", "group"))
wr(l, "landings.csv")
ef <- rd("effort.csv")
ef <- blank(ef, "effort.csv", has(ef$data_status, "^ASSUMPTION"), "effort", "reconstructed",
            "Trips reconstructed from landings / mean landings-per-trip", c("year", "gear"))
wr(ef, "effort.csv")

# ---- indices.csv / benchmarks.csv ---------------------------------------------------
ix <- rd("indices.csv"); ik <- c("index", "year")
ix <- blank(ix, "indices.csv", ix$role == "validate" & ix$fishery_dependent %in% c(TRUE, "TRUE"), "cv", "placeholder_cv",
            "Nominal CPUE CV set by convention (0.3)", ik)
ix <- blank(ix, "indices.csv", rep(TRUE, nrow(ix)), "q_prior", "expert",
            "Survey detectability prior from the expert habitat-use weights", ik)
ix <- blank(ix, "indices.csv", rep(TRUE, nrow(ix)), "q_cv", "placeholder_cv", "Uncertainty set by convention (0.5)", ik)
wr(ix, "indices.csv")
b <- rd("benchmarks.csv")
b <- blank(b, "benchmarks.csv", rep(TRUE, nrow(b)), "sir_cv", "placeholder_cv",
           "Calibration CV on the benchmark set by convention", c("group", "metric"))
wr(b, "benchmarks.csv")

# ---- settings.csv ---------------------------------------------------------------------
s <- rd("settings.csv")
exp_keys <- c("coral_growth", "coral_max_cover", "bleach_mort_per_dhw", "ghost_efficiency", "ghost_half_life",
              "herbivory_elasticity")
cv_keys <- c("c_to_ww_cv", "bleach_mort_cv", "coral_growth_cv", "disturbance_loss_cv", "ghost_efficiency_cv",
             "herbivory_elasticity_cv", "landings_cv", "effort_cv", "pref_cv", "index_avail_sd")
s <- blank(s, "settings.csv", s$key %in% exp_keys, "value", "expert", "Unsourced or placeholder magnitude (see notes)", "key")
s <- blank(s, "settings.csv", s$key %in% cv_keys, "value", "placeholder_cv", "Uncertainty set by convention", "key")
tune_keys <- c("diet_concentration", "index_min_cv", "catch_feasibility_cv", "anchor_misfit_sd", "eu_safe", "eu_caution")
s <- blank(s, "settings.csv", s$key %in% tune_keys, "value", "statistical_tuning",
           "Likelihood or penalty tuning, or a threshold, chosen without a source", "key")
wr(s, "settings.csv")

rg <- do.call(rbind, reg)
utils::write.csv(rg, file.path(src, "assumption_register.csv"), row.names = FALSE)
cat(sprintf("data/ written; %d assumed cells blanked (%s)\n", nrow(rg),
            paste(names(table(rg$category)), table(rg$category), sep = " ", collapse = ", ")))
print(table(rg$file, rg$category))
