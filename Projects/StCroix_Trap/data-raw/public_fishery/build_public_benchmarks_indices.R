# ==============================================================================
# Benchmarks and validation indices from public assessment documents
# ==============================================================================
# Benchmarks used in calibration (use_in_sir = TRUE) are equilibrium MSY proxies,
# which are closer in meaning to the TTM's MMSY than OFLs:
#   spiny lobster: MSY proxy (yield at SPR30%) = 127,000 lb, SD 14,900 (SEDAR91-RD20 Table 4.2)
#   queen triggerfish: long-term yield at F_SPR40% (reference model, recruitment at recent levels)
#     = 22,025 lb in 2027 (St. Croix QT SAR, SEFSC 2024, Table 10)
# OFL/ABC/ACL rows are kept for comparison only.
# Validation indices (role = validate; real data):
#   NCRMP RVC standardized queen triggerfish index 2001-2019 (SAR Table 4)
#   nominal queen triggerfish CPUE = QT lb / QT trips, 1998-2019 (SEDAR80-WP-10 Table 6)
#   nominal spiny lobster CPUE = lb / trips, 1990-2023 (SEDAR91-DW-09 Table 3)
# Placeholder indices are removed. NCRMP absolute biomass (role = fit) is added by
# data-raw/ncrmp/build_ncrmp_inputs.R.
# ==============================================================================
pd <- "Projects/StCroix_Trap"; pf <- file.path(pd, "data-raw/public_fishery")
bm <- read.csv(file.path(pd, "data/benchmarks.csv"), stringsAsFactors = FALSE)
bm$use_in_sir <- FALSE
bm <- bm[!bm$metric %in% "MSY_proxy", ]
bm <- rbind(bm, data.frame(group = c("spiny_lobster", "queen_triggerfish"), metric = "MSY_proxy",
  value_lb = c(127000, 22025), use_in_sir = TRUE, sir_cv = 0.25, year = c(2021, 2027), data_status = "published",
  reference = c("SEDAR 57 St. Croix update (SEDAR91-RD20) Table 4.2: equilibrium retained yield at SPR30% proxy, SD 14,900 lb",
                "St. Croix queen triggerfish SAR (SEFSC 2024) Table 10: long-term yield at F_SPR40% (reference model)"),
  stringsAsFactors = FALSE))
write.csv(bm, file.path(pd, "data/benchmarks.csv"), row.names = FALSE, na = "")
ix <- read.csv(file.path(pd, "data/indices.csv"), stringsAsFactors = FALSE)
ix <- ix[grepl("^NCRMP_abs_", ix$index), ]
rvc <- read.csv(file.path(pf, "stx_qt_rvc_index_2001_2019.csv"))
tt <- read.csv(file.path(pf, "stx_total_landings_trips_1998_2019.csv"))
lb <- read.csv(file.path(pf, "stx_lobster_landings_1978_2023.csv")); lb <- lb[lb$year >= 1990, ]
mk <- function(year, index, group, value, cv, status, ref, fd) data.frame(year = year, index = index, group = group, value = value,
  cv = cv, lambda = 1, role = "validate", data_status = status, reference = ref, type = "relative", q_prior = NA, q_cv = NA,
  fishery_dependent = fd, stringsAsFactors = FALSE)
for (cc in c("type", "q_prior", "q_cv", "fishery_dependent")) if (!cc %in% names(ix)) ix[[cc]] <- NA
ix$fishery_dependent <- FALSE
ix <- rbind(ix,
  mk(rvc$year, "RVC_QT_standardized", "queen_triggerfish", rvc$index, pmax(0.2, rvc$se_log), "published",
     "NCRMP/NCCOS reef visual census standardized index, St. Croix QT SAR (SEFSC 2024) Table 4", FALSE),
  mk(tt$year, "CPUE_QT_nominal", "queen_triggerfish", round(tt$qt_landings_lb / tt$qt_trips, 3), 0.3, "published (nominal, unstandardized)",
     "QT landings / QT trips, SEDAR80-WP-10 Table 6", TRUE),
  mk(lb$year, "CPUE_lobster_nominal", "spiny_lobster", round(lb$total_lb / lb$trips, 3), 0.3, "published (nominal, unstandardized)",
     "Lobster landings / trips, SEDAR91-DW-09 Table 3", TRUE))
write.csv(ix, file.path(pd, "data/indices.csv"), row.names = FALSE, na = "")
print(table(ix$index, ix$role))
