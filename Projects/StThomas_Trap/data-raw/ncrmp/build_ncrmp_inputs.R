# ==============================================================================
# NCRMP St. Thomas/St. John reef-fish survey -> absolute biomass indices and no-take shares
# ==============================================================================
# Data: NCRMP USVI fish surveys (NOAA NCEI accessions 0151727 [2013], 0224406 [2015], 0176080 [2017],
#       0216069 [2019], 0270582 [2021]), region STTSTJ; analysis-ready stationary point counts and
#       sample-frame NTOT (50 m grid cells by stratum and management zone).
# Method: stratified mean biomass density (Cochran 1977) with strata = habitat x depth x
#       management zone, weighted by NTOT; biomass (t) = density (g m-2 = t km-2) x frame
#       area (sum NTOT x 0.0025 km2). Fish weight from FishBase length-weight (species map).
# Outputs:
#   data-raw/ncrmp/ncrmp_stt_biomass.csv  biomass by group and year with CV
#   rows appended to data_assumed/indices.csv     type = absolute, role = fit, q prior = share of the
#                                         group's habitat use on the survey frame (reef + pavement)
#   habitats.csv closed_fraction          no-take share of the survey frame: VI Coral Reef National
#                                         Monument (VICR, no-take; Presidential Proclamation 7399, 2001)
#                                         + St. Thomas East End Reserves (STEER) x 0.3 and VI National Park
#                                         (VIIS) x 0 (fishing allowed under park rules): both ASSUMPTION
# Notes: the 2017 package lacks an NTOT table, so the 2019 frame is used for 2017 (ASSUMPTION). NCRMP counts fish only: no lobster or conch.
#   Rscript Projects/StThomas_Trap/data-raw/ncrmp/build_ncrmp_inputs.R   (from the repository root)
# ==============================================================================
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
pd <- "Projects/StThomas_Trap"; rawd <- file.path(pd, "data-raw/ncrmp/raw")
sm <- read.csv(file.path(pd, "data-raw/fishbase/ncrmp_species_map.csv"), stringsAsFactors = FALSE)
sm$species_cd <- toupper(trimws(sm$species_cd))
files <- list(`2013` = c("NCRMP_USVI2013_Fish_Data01_AnalysisReady.csv", "NCRMP_USVI2013_Fish_Data02_NTOT.csv"),
              `2015` = c("NCRMP_USVI2015_Fish_Data01_AnalysisReady.csv", "NCRMP_USVI2015_Fish_Data02_NTOT.csv"),
              `2017` = c("NCRMP_USVI2017_Fish_Data01_AnalysisReady.csv", "NCRMP_USVI2019_Fish_Data04_NTOT.csv"),
              `2019` = c("NCRMP_USVI2019_Fish_Data01_AnalysisReady.csv", "NCRMP_USVI2019_Fish_Data04_NTOT.csv"),
              `2021` = c("NCRMP_USVI2021_Fish_Data01_AnalysisReady.csv", "NCRMP_USVI2021_Fish_Data04_NTOT.csv"))
res <- list(); frame_km2 <- NA
for (y in names(files)) {
  a <- read.csv(file.path(rawd, files[[y]][1]), stringsAsFactors = FALSE)
  a <- a[a$REGION == "STTSTJ", ]
  a$ADMIN[a$ADMIN == "STEE"] <- "STEER"   # 2017 package abbreviates St. Thomas East End Reserves
  fish <- data.frame(year = as.integer(y), psu = as.character(a$PRIMARY_SAMPLE_UNIT), station = as.character(a$STATION_NR),
                     strat = paste(a$STRAT, a$ADMIN, sep = "_"), species_cd = toupper(trimws(a$SPECIES_CD)),
                     num = as.numeric(a$NUM), len = as.numeric(a$LEN), area_m2 = 177, stringsAsFactors = FALSE)
  fish <- fish[!is.na(fish$num), ]
  nt <- read.csv(file.path(rawd, files[[y]][2]), stringsAsFactors = FALSE); nt <- nt[nt$REGION == "STTSTJ", ]
  strata <- aggregate(NTOT ~ strat, data = data.frame(strat = paste(nt$STRAT, nt$ADMIN, sep = "_"), NTOT = nt$NTOT), sum)
  names(strata) <- c("strat", "ntot")
  frame_km2 <- sum(strata$ntot) * 0.0025
  d <- ncrmp_stratified_biomass(fish, sm, strata)
  d$frame_km2 <- frame_km2; d$biomass_t <- d$density_g_m2 * frame_km2
  res[[y]] <- d
  message(y, ": ", length(unique(fish$psu)), " PSUs, frame ", round(frame_km2, 1), " km2")
}
bio <- do.call(rbind, res)
write.csv(bio, file.path(pd, "data-raw/ncrmp/ncrmp_stt_biomass.csv"), row.names = FALSE)
print(stats::aggregate(biomass_t ~ group, data = bio, FUN = function(z) round(mean(z), 1)))

# ---- q prior: share of each group's benthic habitat use on the survey frame ----
proj <- read_ttm_project(pd, data_dir = "data_assumed")
h <- proj$habitats; bn <- h$habitat[h$type == "benthic"]
use <- sweep(proj$pref_matrix[, bn, drop = FALSE], 2, h$area_km2[match(bn, h$habitat)], "*")
use <- use / rowSums(use)
frame_share <- rowSums(use[, intersect(c("coral_reef", "colonized_pavement"), bn), drop = FALSE])
foc <- focus_groups(proj)
ix <- read.csv(file.path(pd, "data_assumed/indices.csv"), stringsAsFactors = FALSE)
ix <- ix[!grepl("^NCRMP_abs_", ix$index), ]
new <- bio[bio$group %in% foc & bio$biomass_t > 0, ]
add <- data.frame(year = new$year, index = paste0("NCRMP_abs_", new$group), group = new$group,
                  value = round(new$biomass_t, 3), cv = round(pmax(0.2, new$cv), 3), lambda = 1, role = ifelse(new$year <= 2019, "anchor", "validate"),
                  data_status = "published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass",
                  reference = "Stratified biomass (t) on the hard-bottom survey frame; q prior = habitat-use share on frame (detectability 1, CV 0.5); 2013-2019 anchor partitioning, 2021 held out",
                  type = "absolute", q_prior = round(frame_share[new$group], 3), q_cv = 0.5, stringsAsFactors = FALSE)
for (cc in setdiff(names(add), names(ix))) ix[[cc]] <- NA
for (cc in setdiff(names(ix), names(add))) add[[cc]] <- NA
ix <- rbind(ix, add[, names(ix)])
write.csv(ix, file.path(pd, "data_assumed/indices.csv"), row.names = FALSE, na = "")

# ---- no-take shares from the sample frame ----
nt <- read.csv(file.path(rawd, "NCRMP_USVI2021_Fish_Data04_NTOT.csv"), stringsAsFactors = FALSE); nt <- nt[nt$REGION == "STTSTJ", ]
map <- c(AGRF = "coral_reef", PTRF = "coral_reef", SCR = "coral_reef", PVMT = "colonized_pavement", BDRK = "colonized_pavement", HARD = "colonized_pavement")
nt$hab <- map[nt$HABITAT_CD]; notake <- c(VICR = 1, STEER = 0.3, VIIS = 0, OPEN = 0)
cf <- sapply(c("coral_reef", "colonized_pavement"), function(hb) {
  z <- nt[nt$hab %in% hb, ]; tot <- sum(z$NTOT)
  sum(z$NTOT * notake[z$ADMIN], na.rm = TRUE) / tot })
print(round(cf, 3))
hb <- read.csv(file.path(pd, "data_assumed/habitats.csv"), stringsAsFactors = FALSE, check.names = FALSE)
for (k in names(cf)) {
  i <- hb$habitat == k; hb$closed_fraction[i] <- round(cf[[k]], 3)
  hb$data_status[i] <- paste0("area from NCCOS API; NPP published; closed_fraction derived: NCRMP STT/STJ frame ",
    "(VI Coral Reef NM no-take, data; STEER no-take share 0.3 and VI National Park 0 = ASSUMPTION)")
}
write.csv(hb, file.path(pd, "data_assumed/habitats.csv"), row.names = FALSE, na = "")

# ---- lionfish: NCRMP STT/STJ density (Pterois volitans, PTE VOLI) relative to the 2013-2019 mean ----
lf <- do.call(rbind, lapply(names(files), function(y) {
  a <- read.csv(file.path(rawd, files[[y]][1]), stringsAsFactors = FALSE); a <- a[a$REGION == "STTSTJ", ]
  st <- unique(a[, c("PRIMARY_SAMPLE_UNIT", "STATION_NR")])
  n <- sum(as.numeric(a$NUM[toupper(trimws(a$SPECIES_CD)) == "PTE VOLI"]), na.rm = TRUE)
  data.frame(year = as.integer(y), per100m2 = n / (nrow(st) * 177) * 100, stations = nrow(st))
}))
lf$rel <- lf$per100m2 / mean(lf$per100m2[lf$year <= 2019])
write.csv(lf, file.path(pd, "data-raw/ncrmp/ncrmp_stt_lionfish.csv"), row.names = FALSE)
print(lf)
ec <- read.csv(file.path(pd, "data_assumed/env_covariates.csv"), stringsAsFactors = FALSE)
k <- which(ec$variable == "lionfish" & ec$year >= min(lf$year))
yy <- ec$year[k]
ec$value[k] <- round(ifelse(yy <= max(lf$year), stats::approx(lf$year, lf$rel, xout = pmin(yy, max(lf$year)))$y, lf$rel[lf$year == max(lf$year)]), 3)
obs <- yy %in% lf$year
ec$source[k] <- ifelse(obs, "NCRMP St. Thomas/St. John RVC lionfish density relative to 2013-2019 mean",
                       ifelse(yy > max(lf$year), "held at 2021 NCRMP level", "interpolated between NCRMP surveys"))
ec$data_status[k] <- ifelse(obs, "published (NCRMP)", ifelse(yy > max(lf$year), "ASSUMPTION", "derived (interpolation)"))
ec$sd[k] <- ifelse(obs, 0.25, 0.3)
write.csv(ec, file.path(pd, "data_assumed/env_covariates.csv"), row.names = FALSE)
