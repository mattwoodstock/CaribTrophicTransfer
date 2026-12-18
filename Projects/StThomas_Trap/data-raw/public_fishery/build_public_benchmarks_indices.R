# ==============================================================================
# Benchmarks and validation indices from public St. Thomas/St. John assessment documents
# ==============================================================================
# Calibration benchmark (use_in_sir = TRUE): equilibrium MSY proxy, closest in meaning to MMSY.
#   spiny lobster: SEDAR 91 St. Thomas/St. John base model MSY proxy (SPR30%) 58.93 t
#     (SD 5.68 t) = 129,918 lb whole weight (SEDAR 91 STT/STJ SAR, 2025, Table 8.4)
# Queen triggerfish: the SEDAR 80 STT/STJ SAR (SEFSC 2024) gives OFL projections at F_SPR40%
#   (Table 10) that fall from 283,918 lb (2024) to 148,223 lb (2027) and have not reached
#   equilibrium, so no long-term yield is published. OFL/ABC/ACL are kept for comparison only.
# Comparison rows (use_in_sir = FALSE): OFL/ABC/ACL from the SAR, the CFMC SSC (April 2024) and
#   the NOAA Fisheries ACL monitoring page (St. Thomas and St. John FMP).
# Validation indices (role = validate, or trend for the RVC index):
#   NCRMP RVC standardized queen triggerfish index 2002-2019 (STT/STJ SAR Table 4)
#   nominal queen triggerfish CPUE = QT lb / QT trips, 2000-2019 (SEDAR80-WP-10 Table 3)
#   nominal spiny lobster CPUE = lb / trips, 1990-2023 (SEDAR91-DW-08 Table 3)
# NCRMP absolute biomass rows are added by data-raw/ncrmp/build_ncrmp_inputs.R.
#   Rscript Projects/StThomas_Trap/data-raw/public_fishery/build_public_benchmarks_indices.R  (repo root)
# ==============================================================================
pd <- "Projects/StThomas_Trap"; pf <- file.path(pd, "data-raw/public_fishery"); dd <- file.path(pd, "data_assumed")
acl_ref <- "NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP"
b <- function(group, metric, value, use, cv, year, status, ref)
  data.frame(group = group, metric = metric, value_lb = value, basis = "model", use_in_sir = use, sir_cv = cv, year = year,
             data_status = status, reference = ref, stringsAsFactors = FALSE)
bm <- rbind(
  b("spiny_lobster", "MSY_proxy", round(58.93 * 2204.62), TRUE, 0.25, 2023, "published",
    "SEDAR 91 St. Thomas/St. John SAR (2025) Table 8.4: base-model MSY proxy (SPR30%) 58.93 t, SD 5.68 t; lb whole weight"),
  b("spiny_lobster", "ACL", 133207, FALSE, NA, 2024, "published", acl_ref),
  b("queen_triggerfish", "OFL", 283918, FALSE, NA, 2024, "published", "STT/STJ queen triggerfish SAR (SEFSC 2024) Table 10, reference model (M x1.0, initial catch x1.0)"),
  b("queen_triggerfish", "OFL", 193378, FALSE, NA, 2025, "published", "STT/STJ queen triggerfish SAR (SEFSC 2024) Table 10, reference model"),
  b("queen_triggerfish", "ABC", 97809, FALSE, NA, 2025, "published", "CFMC SSC April 2024 meeting summary (SEDAR 80, Tier 3b)"),
  b("queen_triggerfish", "ACL", 92919, FALSE, NA, 2026, "published", paste0(acl_ref, "; Framework Action 3 final rule (2026)")),
  b("parrotfish_2", "ACL", 60026, FALSE, NA, 2024, "published", acl_ref),
  b("surgeonfishes", "ACL", 22630, FALSE, NA, 2024, "published", acl_ref),
  b("grunts", "ACL", 30581 + 2319, FALSE, NA, 2024, "published", paste(acl_ref, "(Grunts 1 + Grunts 2)")),
  b("groupers_shallow", "ACL", 65030 + 2254 + 390, FALSE, NA, 2024, "published", paste(acl_ref, "(Grouper 3 + 4 + 5)")),
  b("snappers_shallow", "ACL", 30784, FALSE, NA, 2024, "published", paste(acl_ref, "(Snapper 3)")),
  b("yellowtail_snapper", "ACL", 88952, FALSE, NA, 2024, "published", paste(acl_ref, "(Snapper 4)")),
  b("snappers_deep", "ACL", 20090 + 568, FALSE, NA, 2024, "published", paste(acl_ref, "(Snapper 1 + Snapper 2)")),
  b("angelfishes", "ACL", 18297, FALSE, NA, 2024, "published", acl_ref),
  b("jacks", "ACL", 44665, FALSE, NA, 2024, "published", paste(acl_ref, "(blue runner)")),
  b("porgies", "ACL", 29039, FALSE, NA, 2024, "published", acl_ref),
  b("wrasses_hogfish", "ACL", 2951, FALSE, NA, 2024, "published", paste(acl_ref, "(hogfish)")),
  b("pelagics", "ACL", 9778 + 6879, FALSE, NA, 2024, "published", paste(acl_ref, "(dolphin + wahoo)")))
write.csv(bm, file.path(dd, "benchmarks.csv"), row.names = FALSE, na = "")
ix <- read.csv(file.path(dd, "indices.csv"), stringsAsFactors = FALSE)
ix <- ix[grepl("^NCRMP_abs_", ix$index), ]
rvc <- read.csv(file.path(pf, "stt_qt_rvc_index_2002_2019.csv"))
tt <- read.csv(file.path(pf, "stt_total_landings_trips_2000_2019.csv"))
lb <- read.csv(file.path(pf, "stt_lobster_landings_1975_2023.csv")); lb <- lb[lb$year >= 1990, ]
mk <- function(year, index, group, value, cv, role, status, ref, fd) data.frame(year = year, index = index, group = group, value = value,
  cv = cv, lambda = 1, role = role, data_status = status, reference = ref, type = "relative", q_prior = NA, q_cv = NA,
  fishery_dependent = fd, stringsAsFactors = FALSE)
for (cc in c("type", "q_prior", "q_cv", "fishery_dependent")) if (!cc %in% names(ix)) ix[[cc]] <- NA
ix$fishery_dependent <- FALSE
ix <- rbind(ix,
  mk(rvc$year, "RVC_QT_standardized", "queen_triggerfish", rvc$index, pmax(0.2, rvc$se_log), "trend", "published",
     "NCRMP/NPS reef visual census standardized index, St. Thomas and St. John QT SAR (SEFSC 2024) Table 4", FALSE),
  mk(tt$year, "CPUE_QT_nominal", "queen_triggerfish", round(tt$qt_landings_lb / tt$qt_trips, 3), 0.3, "validate",
     "published (nominal, unstandardized)", "QT landings / QT trips, SEDAR80-WP-10 Table 3", TRUE),
  mk(lb$year, "CPUE_lobster_nominal", "spiny_lobster", round(lb$total_lb / lb$trips, 3), 0.3, "validate",
     "published (nominal, unstandardized)", "Lobster landings / trips, SEDAR91-DW-08 Table 3", TRUE))
write.csv(ix, file.path(dd, "indices.csv"), row.names = FALSE, na = "")
print(table(ix$index, ix$role))
