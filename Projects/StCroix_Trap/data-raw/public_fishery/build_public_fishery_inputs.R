# ==============================================================================
# Build St. Croix landings, effort, benchmarks and expansion prior from PUBLIC data
# ==============================================================================
# Inputs (data-raw/public_fishery/, produced by parse_public_sources.py from the
# downloaded documents in data-raw/sedar/pdf/):
#   stx_total_landings_trips_1998_2019.csv  SEDAR80-WP-10 Table 6 (all-species totals)
#   stx_trips_by_gear_1998_2019.csv         SEDAR80-WP-10 Table 8 (all-species trips by gear)
#   stx_qt_landings_by_gear_1998_2019.csv   SEDAR80-WP-10 Table 7 (queen triggerfish by gear)
#   stx_reported_expanded_1974_2002.csv     SEDAR80-RD17 Table 21 (reported/expanded totals)
#   stx_acl_landings_2012_2024.csv          NOAA Fisheries ACL monitoring (by complex)
#   stx_lobster_landings_1978_2023.csv      SEDAR91-DW-09 Tables 3-4 (spiny lobster, traps/diving)
# Gaps are filled with explicitly labelled ASSUMPTIONS (see data_status of each row):
#   * 1983-2011 complex composition = mean 2012-2016 composition of reef-fish landings
#   * 1983-1997 all-species total = RD17 reported total x (WP-10 / RD17) ratio in 1998-2002
#   * 2020-2024 landings of complexes no longer monitored (boxfish, goatfish, wrasses, jacks, porgies)
#     = their 2016-2019 mean
#   * gear split of complexes without public gear data = previous expert-informed shares
#   * effort 1983-1997 and 2020-2024 = all-species landings / mean CPUE of adjacent years
# Outputs (data/): landings.csv, effort.csv, gears.csv; benchmarks.csv rows; settings expansion prior.
#   Rscript Projects/StCroix_Trap/data-raw/public_fishery/build_public_fishery_inputs.R   (repo root)
# ==============================================================================
pf <- "Projects/StCroix_Trap/data-raw/public_fishery"; dd <- "Projects/StCroix_Trap/data"
rd <- function(f) read.csv(file.path(pf, f), stringsAsFactors = FALSE)
tot <- rd("stx_total_landings_trips_1998_2019.csv")
trp <- rd("stx_trips_by_gear_1998_2019.csv")
qtg <- rd("stx_qt_landings_by_gear_1998_2019.csv")
rde <- rd("stx_reported_expanded_1974_2002.csv")
acl <- rd("stx_acl_landings_2012_2024.csv")
lob <- rd("stx_lobster_landings_1978_2023.csv")
yrs <- 1983:2024
gears <- c("trap", "dive", "hook_line", "other")

# ---- all-species reported total ------------------------------------------------
ov <- intersect(1998:2002, rde$year)
ratio <- mean(tot$total_landings_lb[match(ov, tot$year)] / rde$reported_lb[match(ov, rde$year)])
total <- setNames(rep(NA_real_, length(yrs)), yrs)
total[as.character(tot$year)] <- tot$total_landings_lb
early <- rde[rde$year %in% 1983:1997, ]
total[as.character(early$year)] <- early$reported_lb * ratio

# ---- complex landings from ACL monitoring --------------------------------------
cur <- acl[!grepl("^OLD:", acl$complex) & acl$year >= 2020, ]
old <- acl[grepl("^OLD:", acl$complex), ]; old$complex <- sub("^OLD:", "", old$complex)
get_cur <- function(pat) { z <- cur[grepl(pat, cur$complex), ]; tapply(z$landings_lb, z$year, sum, na.rm = TRUE) }
get_old <- function(pat) { z <- old[grepl(pat, old$complex), ]; tapply(z$landings_lb, z$year, sum, na.rm = TRUE) }
snap_cur <- list(shallow = get_cur("^Snapper [345]"), yellowtail = get_cur("^Snapper 6"), deep = get_cur("^Snapper [12]"))
snap_share <- sapply(snap_cur, sum) / sum(sapply(snap_cur, sum))
L <- list()      # group -> named vector of reported landings by year
src <- list()    # group -> named vector of source labels
put <- function(g, v, s) {
  if (is.null(L[[g]])) { L[[g]] <<- setNames(rep(NA_real_, length(yrs)), yrs); src[[g]] <<- setNames(rep(NA_character_, length(yrs)), yrs) }
  k <- intersect(names(v), as.character(yrs)); k <- k[!is.na(v[k])]
  L[[g]][k] <<- v[k]; src[[g]][k] <<- s
}
pub_acl <- "published: NOAA Fisheries ACL monitoring (St. Croix)"
pub_hist <- "published: NOAA Fisheries historical ACL monitoring, St. Croix Reef Fish/Conch FMP"
# 2012-2019 (historical monitoring units)
put("angelfishes", get_old("^Angelfish"), pub_hist); put("boxfishes", get_old("^Boxfish"), pub_hist)
put("goatfishes", get_old("^Goatfish"), pub_hist); put("groupers_shallow", get_old("^Groupers"), pub_hist)
put("grunts", get_old("^Grunts"), pub_hist); put("jacks", get_old("^Jacks"), pub_hist)
put("parrotfish_2", get_old("^Parrotfish"), pub_hist); put("porgies", get_old("^Scups"), pub_hist)
put("squirrelfishes", get_old("^Squirrelfish"), pub_hist); put("surgeonfishes", get_old("^Surgeonfish"), pub_hist)
put("wrasses_hogfish", get_old("^Wrasses"), pub_hist)
sn <- get_old("^Snappers")
put("snappers_shallow", sn * snap_share[["shallow"]], paste(pub_hist, "(Snappers split by 2020-2024 shares: ASSUMPTION)"))
put("yellowtail_snapper", sn * snap_share[["yellowtail"]], paste(pub_hist, "(Snappers split by 2020-2024 shares: ASSUMPTION)"))
put("snappers_deep", sn * snap_share[["deep"]], paste(pub_hist, "(Snappers split by 2020-2024 shares: ASSUMPTION)"))
put("queen_conch", get_cur("^Queen conch"), pub_acl); put("queen_conch", get_old("^Queen conch"), pub_hist)
# 2020-2024 (St. Croix FMP units)
put("parrotfish_2", get_cur("^Parrotfish 2"), pub_acl); put("surgeonfishes", get_cur("^Surgeonfish"), pub_acl)
put("grunts", get_cur("^Grunts"), pub_acl); put("groupers_shallow", get_cur("^Grouper"), pub_acl)
put("squirrelfishes", get_cur("^Squirrelfish"), pub_acl); put("angelfishes", get_cur("^Angelfish"), pub_acl)
put("snappers_shallow", snap_cur$shallow, pub_acl); put("yellowtail_snapper", snap_cur$yellowtail, pub_acl)
put("snappers_deep", snap_cur$deep, pub_acl)
put("pelagics", get_cur("^Dolphinfish|^Wahoo"), pub_acl)
# queen triggerfish: WP-10 1998-2019, ACL 2020-2024
put("queen_triggerfish", setNames(tot$qt_landings_lb, tot$year), "published: SEDAR80-WP-10 Table 6")
put("queen_triggerfish", get_cur("^Triggerfish"), pub_acl)
# spiny lobster: SEDAR91-DW-09 1983-2023 (+ 2024 ACL)
put("spiny_lobster", setNames(lob$total_lb, lob$year), "published: SEDAR91-DW-09 Table 3")
put("spiny_lobster", get_cur("^Spiny Lobster")[c("2024")], pub_acl)
# confidential cells -> mean of the disclosed years of that group (ASSUMPTION)
for (g in names(L)) {
  na_mid <- which(is.na(L[[g]]) & as.numeric(names(L[[g]])) >= 2012)
  if (length(na_mid)) {
    v <- L[[g]][as.numeric(names(L[[g]])) >= 2012]; m <- mean(v, na.rm = TRUE)
    nn <- names(L[[g]])[na_mid]
    if (g %in% c("boxfishes", "goatfishes", "wrasses_hogfish", "jacks", "porgies") ) {
      m2 <- mean(L[[g]][as.character(2016:2019)], na.rm = TRUE)
      L[[g]][nn[as.numeric(nn) >= 2020]] <- m2; src[[g]][nn[as.numeric(nn) >= 2020]] <- "ASSUMPTION: 2016-2019 mean (no longer monitored after 2019)"
      nn <- nn[as.numeric(nn) < 2020]
    }
    if (length(nn)) { L[[g]][nn] <- m; src[[g]][nn] <- "ASSUMPTION: confidential cell filled with the group mean" }
  }
}
# lobster gaps (confidential 1985, 1989): linear interpolation
lv <- L[["spiny_lobster"]]; miss <- is.na(lv)
lv[miss] <- stats::approx(as.numeric(names(lv))[!miss], lv[!miss], xout = as.numeric(names(lv))[miss], rule = 2)$y
src[["spiny_lobster"]][miss] <- "ASSUMPTION: confidential year interpolated"; L[["spiny_lobster"]] <- lv
# ---- 1983-2011 reef-fish composition from 2012-2016 shares of the all-species residual ----
reef <- c("angelfishes", "boxfishes", "goatfishes", "groupers_shallow", "grunts", "jacks", "parrotfish_2", "porgies",
          "squirrelfishes", "surgeonfishes", "wrasses_hogfish", "snappers_shallow", "yellowtail_snapper", "snappers_deep",
          "queen_conch", "pelagics")
ref <- as.character(2012:2016)
known <- function(y) sum(c(L$spiny_lobster[y], L$queen_triggerfish[y]), na.rm = TRUE)
resid_ref <- sapply(ref, function(y) total[y] - known(y))
share <- sapply(reef, function(g) { v <- L[[g]][ref]; if (all(is.na(v))) NA else mean(v / resid_ref, na.rm = TRUE) })
# pelagics before 2020: share of the 2020-2024 all-reported total (ASSUMPTION)
tot2024 <- sapply(as.character(2020:2024), function(y) sum(sapply(names(L), function(g) L[[g]][y]), na.rm = TRUE))
share["pelagics"] <- mean(L$pelagics[as.character(2020:2024)] / tot2024)
for (g in reef) for (y in as.character(1983:2019)) if (is.na(L[[g]][y]) && !is.na(total[y])) {
  r <- total[y] - known(y)
  if (g == "queen_triggerfish") next
  L[[g]][y] <- max(0, r * share[[g]]); src[[g]][y] <- "ASSUMPTION: all-species total (WP-10 / RD17) x mean 2012-2016 composition"
}
for (y in as.character(1983:1997)) if (is.na(L$queen_triggerfish[y])) {
  qs <- mean(L$queen_triggerfish[as.character(1998:2002)] / total[as.character(1998:2002)])
  L$queen_triggerfish[y] <- total[y] * qs; src$queen_triggerfish[y] <- "ASSUMPTION: all-species total x mean 1998-2002 QT share"
}
# ---- gear split ----------------------------------------------------------------
old_l <- read.csv(file.path(dd, "landings.csv"), stringsAsFactors = FALSE)
old_l$gear[old_l$gear %in% c("trap_fish", "trap_lobster")] <- "trap"
gs <- aggregate(landings_lb ~ group + gear, data = old_l, sum)
gs <- do.call(rbind, lapply(split(gs, gs$group), function(z) { z$share <- z$landings_lb / sum(z$landings_lb); z }))
qt_share <- function(y) {
  r <- qtg[qtg$year == as.numeric(y), ]
  if (!nrow(r)) r <- data.frame(pots_traps_lb = mean(qtg$pots_traps_lb[qtg$year %in% 2015:2019], na.rm = TRUE),
                                diving_lb = mean(qtg$diving_lb[qtg$year %in% 2015:2019], na.rm = TRUE),
                                hook_line_lb = mean(qtg$hook_line_lb[qtg$year %in% 2015:2019], na.rm = TRUE),
                                other_lb = mean(qtg$other_lb[qtg$year %in% 2015:2019], na.rm = TRUE))
  v <- c(trap = r$pots_traps_lb, dive = r$diving_lb, hook_line = r$hook_line_lb, other = r$other_lb); v[is.na(v)] <- 0
  v / sum(v)
}
lob_share <- function(y) {
  r <- lob[lob$year == as.numeric(y), ]
  if (!nrow(r) || is.na(r$traps_lb) || is.na(r$diving_lb)) { tr <- mean(lob$traps_lb / lob$total_lb, na.rm = TRUE); dv <- mean(lob$diving_lb / lob$total_lb, na.rm = TRUE) }
  else { tr <- r$traps_lb / r$total_lb; dv <- r$diving_lb / r$total_lb }
  v <- c(trap = tr, dive = dv, hook_line = 0, other = max(0, 1 - tr - dv)); v / sum(v)
}
rows <- list()
for (g in names(L)) for (y in names(L[[g]])) {
  v <- L[[g]][y]; if (is.na(v) || v <= 0) next
  sh <- if (g == "queen_triggerfish") qt_share(y) else if (g == "spiny_lobster") lob_share(y) else {
    z <- gs[gs$group == g, ]; if (!nrow(z)) c(trap = 1, dive = 0, hook_line = 0, other = 0) else setNames(z$share, z$gear) }
  gst <- if (g %in% c("queen_triggerfish", "spiny_lobster")) "gear split published (WP-10 / DW-09)" else "gear split ASSUMPTION (expert shares)"
  for (ge in names(sh)) if (sh[[ge]] > 0)
    rows[[length(rows) + 1]] <- data.frame(year = as.integer(y), gear = ge, group = g, landings_lb = round(v * sh[[ge]]),
                                           data_status = paste0(src[[g]][y], "; ", gst))
}
lan <- do.call(rbind, rows); lan <- lan[lan$landings_lb > 0, ]
lan <- lan[order(lan$group, lan$year, lan$gear), ]
write.csv(lan, file.path(dd, "landings.csv"), row.names = FALSE)
# ---- effort (all-species trips by gear) -----------------------------------------
eff <- data.frame(year = trp$year, trap = trp$pots_traps_trips, dive = trp$diving_trips, hook_line = trp$hook_line_trips, other = trp$other_trips)
cpue_early <- colMeans(eff[eff$year %in% 1998:2000, gears] / total[as.character(1998:2000)])
cpue_late <- colMeans(eff[eff$year %in% 2015:2017, gears] / total[as.character(2015:2017)])
tot_late <- sapply(as.character(2020:2024), function(y) sum(lan$landings_lb[lan$year == as.numeric(y)]))
er <- list()
for (y in yrs) {
  if (y %in% eff$year) { v <- unlist(eff[eff$year == y, gears]); s <- "published: SEDAR80-WP-10 Table 8 (all-species trips)" }
  else if (y < 1998) { v <- total[as.character(y)] * cpue_early; s <- "ASSUMPTION: all-species landings / mean 1998-2000 landings-per-trip" }
  else { v <- tot_late[as.character(y)] * cpue_late; s <- "ASSUMPTION: all-species landings / mean 2015-2017 landings-per-trip" }
  er[[length(er) + 1]] <- data.frame(year = y, gear = gears, effort = round(v), units = "trips", data_status = s)
}
write.csv(do.call(rbind, er), file.path(dd, "effort.csv"), row.names = FALSE)
write.csv(data.frame(gear = gears,
  description = c("Pots and traps (fish and lobster traps combined, as reported in USVI logbooks)", "Free/SCUBA diving (spear and hand)",
                  "Hook and line (handline, rod and reel, troll)", "Other gears (nets, seines, longline)"),
  effort_units = "trips"), file.path(dd, "gears.csv"), row.names = FALSE)
# ---- expansion factor prior ------------------------------------------------------
ef <- rde[rde$year >= 1983 & rde$reported_lb > 0, ]; efv <- ef$expanded_lb / ef$reported_lb
cat(sprintf("Expansion factor 1983-2002: mean %.2f sd %.2f\n", mean(efv), stats::sd(efv)))
st <- read.csv(file.path(dd, "settings.csv"), stringsAsFactors = FALSE)
st$value[st$key == "catch_expansion"] <- round(mean(efv), 2)
st$notes[st$key == "catch_expansion"] <- sprintf("Mean St. Croix expansion factor EF1 1983-2002 = %.2f (SEDAR80-RD17 Table 21; EF1 understates non-reporting)", mean(efv))
st$value[st$key == "catch_expansion_cv"] <- round(stats::sd(efv) / mean(efv), 2)
st$notes[st$key == "catch_expansion_cv"] <- "CV of annual EF1 1983-2002 (SEDAR80-RD17)"
write.csv(st, file.path(dd, "settings.csv"), row.names = FALSE)
print(aggregate(landings_lb ~ group, data = lan[lan$year %in% 2022:2024, ], FUN = function(x) round(sum(x) / 3)))
