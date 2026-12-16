# ==============================================================================
# NCRMP St. Thomas/St. John benthic surveys -> stratified live hard-coral cover (reef strata)
# ==============================================================================
# Data: NCRMP USVI benthic surveys (NCEI 0176081 [2017], 0215460 [2019], 0270849 [2021]).
# Live coral = scleractinian categories (Millepora excluded). Station cover = sum of hard,
# soft-bottom and rubble percentages of coral categories; PSU mean of stations; stratified mean
# over reef strata (AGRF, PTRF, SCR) by habitat x depth x zone, weighted by NTOT (Cochran 1977).
# Output: rows replacing coral_cover for these years in data_assumed/env_covariates.csv (sd = stratified SE).
# ==============================================================================
pd <- "Projects/StThomas_Trap"; rawd <- file.path(pd, "data-raw/ncrmp/raw_benthic")
coral_pref <- c("POR", "ORB", "SID", "STE", "AGA", "PSE", "MON", "MAD", "COL", "ACR", "DIP", "SCO", "FAV", "HEL",
                "MEA", "EUS", "MUS", "MYC", "ISO", "MAN", "SOL", "CLA", "OCU", "DEN")
out <- list()
for (y in c(2017, 2019, 2021)) {
  b <- read.csv(file.path(rawd, sprintf("NCRMP_USVI%d_Benthic_Data01_BenthicCover.csv", y)), stringsAsFactors = FALSE)
  b <- b[b$REGION == "STTSTJ" & b$HABITAT_CD %in% c("AGRF", "PTRF", "SCR"), ]
  code <- toupper(b$COVER_CAT_CD)
  isc <- substr(code, 1, 3) %in% coral_pref | code == "DIC STOK"
  b$cov <- ifelse(isc, rowSums(b[, c("HARDBOTTOM_P", "SOFTBOTTOM_P", "RUBBLE_P")], na.rm = TRUE), 0)
  st <- aggregate(cov ~ PRIMARY_SAMPLE_UNIT + STATION_NR + STRAT + ADMIN, data = b, FUN = sum)
  psu <- aggregate(cov ~ PRIMARY_SAMPLE_UNIT + STRAT + ADMIN, data = st, FUN = mean)
  psu$s <- paste(psu$STRAT, psu$ADMIN)
  nt <- read.csv(file.path(rawd, sprintf("NCRMP_USVI%d_Benthic_Data04_NTOT.csv", y)), stringsAsFactors = FALSE)
  nt <- nt[nt$REGION == "STTSTJ" & nt$HABITAT_CD %in% c("AGRF", "PTRF", "SCR"), ]
  nt <- aggregate(NTOT ~ s, data = data.frame(s = paste(nt$STRAT, nt$ADMIN), NTOT = nt$NTOT), sum)
  hs <- do.call(rbind, lapply(split(psu, psu$s), function(z) data.frame(s = z$s[1], m = mean(z$cov), v = if (nrow(z) > 1) var(z$cov) else 0, n = nrow(z))))
  hs$W <- nt$NTOT[match(hs$s, nt$s)]; hs <- hs[!is.na(hs$W), ]; hs$W <- hs$W / sum(hs$W)
  m <- sum(hs$W * hs$m) / 100; se <- sqrt(sum(hs$W^2 * hs$v / pmax(hs$n, 1))) / 100
  out[[as.character(y)]] <- data.frame(year = y, cover = m, se = se, n_psu = nrow(psu))
}
cc <- do.call(rbind, out); print(cc)
ec <- read.csv(file.path(pd, "data_assumed/env_covariates.csv"), stringsAsFactors = FALSE)
k <- ec$variable == "coral_cover" & ec$year %in% cc$year
ec$value[k] <- round(cc$cover[match(ec$year[k], cc$year)], 4)
ec$sd[k] <- round(pmax(0.005, cc$se[match(ec$year[k], cc$year)]), 4)
ec$source[k] <- "NCRMP St. Thomas/St. John benthic surveys (NCEI 0176081/0215460/0270849), stratified live coral cover on reef strata"
ec$data_status[k] <- "published (NCRMP)"
write.csv(ec, file.path(pd, "data_assumed/env_covariates.csv"), row.names = FALSE)
write.csv(cc, file.path(pd, "data-raw/ncrmp/ncrmp_stt_coral_cover.csv"), row.names = FALSE)
