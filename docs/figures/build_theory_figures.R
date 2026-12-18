# ==============================================================================
# Theory figures for the CaribTTM documentation (docs/model_theory.md)
# ==============================================================================
#   Rscript docs/figures/build_theory_figures.R
# Writes docs/figures/theory/th*.png. Species-level values are published values only:
#   U.S. South Atlantic SEDAR (BAM) benchmarks .... published_reference_points.csv
#   Gulf of America and U.S. Caribbean SEDAR (SS3) published_reference_points_gulf_caribbean.csv
#   all U.S. stocks, RAM Legacy v4.61 ............. ram_us_reference_points.csv (extract_ram_us.R)
#   reports reviewed, used or not, and why ........ sedar_reports_reviewed.csv
# plus meta-analyses cited in the captions and model inputs documented in env_response.csv.
# ==============================================================================
suppressPackageStartupMessages({
  if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
  library(ggplot2)
})
out <- "docs/figures/theory"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
pal <- ttm_palette(); th <- CaribTTM:::.theme_ttm
ink <- "#333333"; muted <- "#7a7a7a"; grid_c <- "#d9d9d9"
save <- function(p, f, w = 10, h = 5.6) ggsave(file.path(out, f), p, width = w, height = h, dpi = 200, bg = "white")

# ---- published reference points ----------------------------------------------
# Only values printed in published stock assessments (SEDAR) are used; see
# docs/figures/theory/published_reference_points.csv (table numbers and URLs).
# Unfished total biomass is the published B divided by the published B/B_unfished
# in the same row of the assessment's time-series table.
pub <- read.csv(file.path(out, "published_reference_points.csv"), stringsAsFactors = FALSE)
pub$B_unfished <- pub$B_t / pub$B_over_Bunfished_t
pub$ratio <- pub$B_ref / pub$B_unfished
pub$F_M <- pub$F_ref / pub$M
lb_to_mt <- 0.45359237
msy_t <- ifelse(pub$MSY_units %in% c("1000 lb", "1000 lb whole"), pub$MSY * lb_to_mt, NA)   # gutted weights excluded
b0_t <- ifelse(pub$B_ref_units == "mt", pub$B_unfished, pub$B_unfished * lb_to_mt)
pub$x <- msy_t / (pub$M * b0_t)
pub$type <- ifelse(grepl("proxy", pub$benchmark_basis), "SPR proxy (not MSY)",
             ifelse(grepl("mean recruitment", pub$benchmark_basis), "MSY, mean recruitment (no stock-recruit)",
                    "MSY, Beverton-Holt stock-recruit"))
pub$label <- sprintf("%s (%s)", pub$common, pub$assessment)
pub$n <- pt_shape(pmin(0.95, pmax(0.05, pub$ratio)))
write.csv(pub, file.path(out, "published_reference_points_derived.csv"), row.names = FALSE)
msy <- pub[pub$type == "MSY, Beverton-Holt stock-recruit", ]
cat(sprintf("%d MSY-based assessments: B_MSY/B_unfished median %.2f, range %.2f-%.2f\n",
            nrow(msy), median(msy$ratio), min(msy$ratio), max(msy$ratio)))

# ==============================================================================
# th01: model structure
# ==============================================================================
bx <- data.frame(
  x = c(1, 1, 3.1, 3.1, 5.2, 5.2, 7.3, 7.3, 9.4),
  y = c(4, 2, 4, 2, 4, 2, 4, 2, 3),
  lab = c("Habitat area x NPP\n(maps, satellite, literature)", "Pelagic NPP\n(satellite ensemble)",
          "Trophic-level pools\nTL1-TL4 per habitat\n(transfer efficiency)", "Fishing feedback\n(last year's catch\nremoved from pools)",
          "Partition among\nconsumers\n(diet x habitat x biomass)", "Survey anchoring\n(NCRMP biomass)",
          "Capacity K = P / M\nMMSY = x M K", "Life history\n(per-recruit x,\nB_MSY/K, M)",
          "Biomass dynamics\n(Pella-Tomlinson,\ncatch, recruitment\ndeviations, SIR)"),
  type = c("input", "input", "core", "core", "core", "data", "core", "data", "core"))
ar <- data.frame(x  = c(1.85, 1.3, 3.95, 3.1, 6.05, 5.2, 8.0, 8.0, 7.3),
                 y  = c(4,    2.3, 4,    2.4, 4,    2.3, 3.85, 2.15, 2.4),
                 xe = c(2.3,  2.5, 4.4,  3.1, 6.5,  5.2, 8.75, 8.75, 7.3),
                 ye = c(4,    3.6, 4,    3.55, 4,   3.6, 3.35, 2.65, 3.7))
fb <- data.frame(x = c(9.4, 9.4, 3.1), y = c(2.4, 1.3, 1.3), xe = c(9.4, 3.1, 3.1), ye = c(1.3, 1.3, 1.6))
p <- ggplot() +
  geom_segment(data = ar, aes(x, y, xend = xe, yend = ye), colour = muted, linewidth = 0.6,
               arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")) +
  geom_segment(data = fb, aes(x, y, xend = xe, yend = ye), colour = pal[2], linewidth = 0.6, linetype = 2,
               arrow = grid::arrow(length = grid::unit(c(0, 0, 2.5), "mm"), type = "closed")) +
  geom_label(data = bx, aes(x, y, label = lab, fill = type), size = 3, colour = ink, label.size = 0,
             label.padding = grid::unit(5, "pt"), lineheight = 0.95) +
  annotate("text", x = 6.25, y = 1.15, label = "catch feeds back to the pools the next year", size = 3, colour = pal[2]) +
  scale_fill_manual(values = c(input = "#e3eefb", core = "#fdebe2", data = "#dff3eb"),
                    labels = c(input = "Energy input", core = "Model process", data = "Data constraint"), name = NULL) +
  coord_cartesian(xlim = c(0.2, 10.3), ylim = c(1, 4.5)) + theme_void(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", colour = ink)) +
  guides(fill = guide_legend(override.aes = list(label = ""))) +
  labs(title = "CaribTTM baseline structure: energy in, yield out")
save(p, "th01_structure.png", 11, 5.2)

# ==============================================================================
# th02: trophic transfer
# ==============================================================================
tt <- expand.grid(TL = 1:4, tte = c(0.10, 0.15, 0.20))
tt$P <- tt$tte^(tt$TL - 1)
p <- ggplot(tt, aes(TL, P, colour = factor(tte))) + geom_line(linewidth = 0.9) + geom_point(size = 2.5) +
  scale_y_log10(labels = function(z) paste0(signif(100 * z, 2), "%")) +
  scale_colour_manual(values = pal[c(2, 1, 3)], name = "Transfer efficiency") +
  annotate("text", x = 3.05, y = 0.0045, hjust = 0, size = 3, colour = muted,
           label = "Mean of 48 trophic models ~10%\n(Pauly & Christensen 1995); SEDAR103-DW-20 default 15%") +
  labs(title = "Production reaching each trophic level, as a share of primary production",
       subtitle = "Lindeman spine: P(TL k+1) = TTE x P(TL k). A 10% vs 20% efficiency changes TL4 production 8-fold",
       x = "Trophic level", y = "Production (% of NPP, log scale)") + th()
save(p, "th02_transfer.png", 9, 5)

# ==============================================================================
# th03: why K = P/M rather than P/(P/B)
# ==============================================================================
fm <- data.frame(FM = seq(0, 2, length.out = 101)); fm$ratio <- 1 + fm$FM
p <- ggplot(fm, aes(FM, ratio)) + geom_line(colour = pal[1], linewidth = 1) +
  geom_hline(yintercept = 1, colour = muted, linetype = 2) +
  annotate("point", x = c(0.5, 1), y = c(1.5, 2), colour = pal[2], size = 3) +
  annotate("text", x = c(0.5, 1), y = c(1.5, 2), hjust = -0.15, vjust = 1.2, size = 3.2, colour = ink,
           label = c("F = M/2: K understated by 1/3", "F = M: K understated by half")) +
  labs(title = "Using Ecopath P/B (= Z) as the turnover rate understates unfished biomass",
       subtitle = "K = P/M for an unfished stock. In an exploited Ecopath model P/B = Z = M + F, so P/(P/B) = K x M/(M + F)",
       x = "Fishing mortality relative to natural mortality, F/M, when the Ecopath model was built",
       y = "K(P/M) / K(P/Z)") + th()
save(p, "th03_k_over_m.png", 9, 5)

# ==============================================================================
# th04: published F_MSY/M and x = MSY/(M B0)
# ==============================================================================
d4 <- pub[pub$type != "SPR proxy (not MSY)", ]
d4$label <- factor(d4$label, levels = d4$label[order(d4$F_M)])
tcol <- c("MSY, Beverton-Holt stock-recruit" = pal[1], "MSY, mean recruitment (no stock-recruit)" = pal[2])
pa <- ggplot(d4, aes(F_M, label, colour = type)) + geom_vline(xintercept = 0.87, colour = muted, linetype = 3) +
  geom_point(size = 2.8) +
  annotate("text", x = 0.92, y = nrow(d4) + 0.45, hjust = 0, size = 2.9, colour = muted, label = "teleost mean 0.87 (Zhou et al. 2012)") +
  scale_colour_manual(values = tcol, name = NULL) + scale_x_continuous(limits = c(0, NA)) +
  labs(title = "a. F_MSY / M", x = "F_MSY / M (published F_MSY and M)", y = NULL) +
  th() + theme(legend.position = "bottom")
d4b <- d4[is.finite(d4$x), ]
pb <- ggplot(d4b, aes(x, factor(label, levels = levels(d4$label)), colour = type)) +
  geom_vline(xintercept = 0.5, colour = pal[2], linetype = 2) + geom_point(size = 2.8) +
  annotate("text", x = 0.48, y = 0.7, hjust = 1, size = 2.9, colour = pal[2], label = "Gulland (1971) x = 0.5") +
  scale_colour_manual(values = tcol, name = NULL) + scale_x_continuous(limits = c(0, 0.6)) +
  scale_y_discrete(drop = FALSE) +
  labs(title = "b. x = MSY / (M B0)", x = "x (published MSY, M and unfished biomass)", y = NULL) +
  th() + theme(axis.text.y = element_blank())
p <- patchwork::wrap_plots(pa, pb, widths = c(1, 0.8), guides = "collect") +
  patchwork::plot_annotation(title = "Published MSY reference points relative to natural mortality, U.S. South Atlantic SEDAR assessments",
                             subtitle = "x excludes stocks whose MSY is reported in gutted weight (gag, golden tilefish)",
                             theme = theme(plot.title = element_text(face = "bold", colour = ink), plot.subtitle = element_text(colour = muted),
                                                           legend.position = "bottom"))
save(p, "th04_xmsy.png", 11, 5.4)

# ==============================================================================
# th05: Pella-Tomlinson shape and published B_ref/B0, all three southeast U.S. regions
# ==============================================================================
# South Atlantic: total biomass B_ref/B_unfished (BAM) plus SSB ratios where stated.
# Gulf of America and U.S. Caribbean: SSB_ref/SSB0 from the MSRA benchmark tables
# (Stock Synthesis), published_reference_points_gulf_caribbean.csv.
gc <- read.csv(file.path(out, "published_reference_points_gulf_caribbean.csv"), stringsAsFactors = FALSE)
gc$ratio <- gc$SSB_ref / gc$SSB0
# Beverton-Holt identity: at a fixed SPR target, SSB/SSB0 = (4 h SPR - (1 - h)) / (5h - 1)
gc$spr <- suppressWarnings(as.numeric(sub(".*?(\\d+)% SPR.*", "\\1", gc$benchmark_basis))) / 100
gc$bh_check <- (4 * gc$steepness * gc$spr - (1 - gc$steepness)) / (5 * gc$steepness - 1)
write.csv(gc, file.path(out, "published_reference_points_gulf_caribbean_derived.csv"), row.names = FALSE)
se <- rbind(
  data.frame(region = "U.S. South Atlantic", label = pub$label, ratio = pub$ratio, steepness = pub$steepness,
             basis = pub$benchmark_basis,
             type = ifelse(pub$type == "SPR proxy (not MSY)", "SPR proxy", ifelse(grepl("mean", pub$type), "MSY, total biomass (mean recruitment)", "MSY, total biomass"))),
  data.frame(region = "U.S. South Atlantic", label = paste(pub$label[is.finite(pub$SSBref_over_SSB0_published)], "SSB"),
             ratio = pub$SSBref_over_SSB0_published[is.finite(pub$SSBref_over_SSB0_published)],
             steepness = pub$steepness[is.finite(pub$SSBref_over_SSB0_published)], basis = "MSY", type = "MSY, SSB"),
  data.frame(region = gc$region, label = sprintf("%s, %s (%s)", gc$common, gc$stock, gc$assessment), ratio = gc$ratio,
             steepness = gc$steepness, basis = gc$benchmark_basis,
             type = ifelse(gc$benchmark_basis == "MSY", "MSY, SSB", "SPR proxy")))
se$label <- sub(", Gulf of America \\(", " (", se$label)
se$label <- gsub(" \\((SEDAR[^()]*) \\(([0-9]{4})\\)\\)", " (\\1, \\2)", se$label)
se$label <- sub("^(.*) (\\(SEDAR[^)]*\\)) SSB$", "\\1, SSB \\2", se$label)
se$region <- factor(se$region, levels = c("U.S. South Atlantic", "U.S. Gulf of America", "U.S. Caribbean"))
se$n <- pt_shape(pmin(0.95, pmax(0.05, se$ratio)))
se$hlab <- ifelse(is.finite(se$steepness), sprintf("h = %.2f", se$steepness),
                  ifelse(grepl("proxy", se$basis), sub(" SPR proxy", "", se$basis), "mean rec."))
se$hlab[se$type == "SPR proxy" & is.finite(se$steepness)] <- sprintf("%s, h = %.2f",
  sub("^(F[0-9]+%|Fmax).*", "\\1", se$basis[se$type == "SPR proxy" & is.finite(se$steepness)]),
  se$steepness[se$type == "SPR proxy" & is.finite(se$steepness)])
write.csv(se, file.path(out, "southeast_ratios_plotted.csv"), row.names = FALSE)
m5 <- se[se$type != "SPR proxy", ]
cat(sprintf("Southeast MSY-based ratios (n = %d): median %.2f, range %.2f-%.2f\n", nrow(m5), median(m5$ratio), min(m5$ratio), max(m5$ratio)))
cat(sprintf("Southeast SPR-proxy SSB ratios (n = %d): median %.2f, range %.2f-%.2f\n", sum(se$type == "SPR proxy"),
            median(se$ratio[se$type == "SPR proxy"]), min(se$ratio[se$type == "SPR proxy"]), max(se$ratio[se$type == "SPR proxy"])))

nn <- data.frame(n = seq(0.25, 7, length.out = 400)); nn$b <- nn$n^(1 / (1 - nn$n)); nn$b[abs(nn$n - 1) < 1e-6] <- exp(-1)
ref <- data.frame(lab = c("Fox (n -> 1)", "Thorson et al. (2012) mean SB_MSY/SB0", "Schaefer (n = 2)"), r = c(exp(-1), 0.40, 0.5))
ref$n <- c(1, pt_shape(0.40), 2)
tcol5 <- c("MSY, total biomass" = pal[1], "MSY, total biomass (mean recruitment)" = pal[2], "MSY, SSB" = pal[3], "SPR proxy" = muted)
tsh5 <- c("MSY, total biomass" = 16, "MSY, total biomass (mean recruitment)" = 15, "MSY, SSB" = 18, "SPR proxy" = 17)
pa <- ggplot(nn, aes(n, b)) + geom_line(colour = ink, linewidth = 0.9) +
  geom_point(data = m5, aes(n, ratio, colour = type, shape = type), size = 3) +
  geom_point(data = ref, aes(n, r), shape = 23, fill = "white", colour = ink, size = 3) +
  geom_text(data = ref, aes(n, r, label = lab), hjust = -0.1, vjust = c(1.7, -0.9, -0.9), size = 2.9, colour = ink) +
  scale_colour_manual(values = tcol5, name = NULL, drop = TRUE) + scale_shape_manual(values = tsh5, name = NULL, drop = TRUE) +
  coord_cartesian(xlim = c(0.25, 7), ylim = c(0.15, 0.75)) +
  labs(title = "a. B_MSY/K = n^(1/(1-n))",
       subtitle = "MSY-based published ratios, placed at\nthe n that reproduces each one", x = "Pella-Tomlinson shape n", y = "B_MSY / B0") +
  th() + theme(legend.position = "bottom", legend.direction = "vertical")
se$label <- factor(se$label, levels = unique(se$label[order(se$region, se$ratio)]))
pb <- ggplot(se, aes(ratio, label, colour = type, shape = type)) +
  geom_vline(xintercept = exp(-1), colour = muted, linetype = 3) + geom_vline(xintercept = 0.5, colour = muted, linetype = 2) +
  geom_vline(xintercept = 0.40, colour = pal[3], alpha = 0.6) +
  geom_point(size = 2.6) + geom_text(aes(label = hlab), nudge_y = 0.42, size = 2.3, show.legend = FALSE) +
  facet_grid(region ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = tcol5, name = NULL) + scale_shape_manual(values = tsh5, name = NULL) +
  scale_x_continuous(limits = c(0.15, 0.8), sec.axis = sec_axis(~ ., breaks = c(0.25, exp(-1), 0.5, 0.7),
                                                               labels = function(b) sprintf("n=%.2g", pt_shape(b)))) +
  labs(title = "b. By assessment and region", subtitle = "Lines: Fox (dotted), Thorson mean (green), Schaefer (dashed)\nGrey triangles: SPR proxies, not MSY",
       x = "Published B_ref / B0 (U.S. South Atlantic total biomass; others SSB)", y = NULL) +
  th() + theme(legend.position = "bottom", strip.text.y = element_text(angle = 0, face = "bold"), axis.text.y = element_text(size = 7.5))
p <- patchwork::wrap_plots(pa, pb, widths = c(0.85, 1.15))
save(p, "th05_pt_shape.png", 14, 9)

# ==============================================================================
# th06: all U.S. stocks (RAM Legacy v4.61) with the southeast SEDAR values
# ==============================================================================
ram <- read.csv(file.path(out, "ram_us_reference_points.csv"), stringsAsFactors = FALSE)
reg_lab <- c("US Alaska" = "Alaska", "US East Coast" = "Northeast (East Coast)", "US West Coast" = "West Coast",
             "US Southeast and Gulf" = "Southeast and Gulf of America", "US Hawaii" = "Hawaii")
r1 <- ram[is.finite(ram$SSBmsy_over_SSB0), ]
d6a <- rbind(data.frame(group = reg_lab[r1$region], ratio = r1$SSBmsy_over_SSB0, src = "RAM Legacy v4.61"),
             data.frame(group = paste("SEDAR:", as.character(m5$region)), ratio = m5$ratio, src = "SEDAR reports (this chapter)"))
r2 <- ram[is.finite(ram$Fmsy_over_M), ]
d4m <- pub[pub$type != "SPR proxy (not MSY)", ]
d6b <- rbind(data.frame(group = reg_lab[r2$region], fm = r2$Fmsy_over_M, src = "RAM Legacy v4.61"),
             data.frame(group = "SEDAR: U.S. South Atlantic", fm = d4m$F_M, src = "SEDAR reports (this chapter)"))
ord <- function(g, v) factor(g, levels = names(sort(tapply(v, g, median))))
d6a$group <- ord(d6a$group, d6a$ratio); d6b$group <- ord(d6b$group, d6b$fm)
scol <- c("RAM Legacy v4.61" = pal[1], "SEDAR reports (this chapter)" = pal[2])
cnt <- function(d, v) { k <- aggregate(v ~ group, data = transform(d, v = d[[v]]), FUN = length); k$lab <- paste0("n=", k$v); k }
ka <- cnt(d6a, "ratio"); kb <- cnt(d6b, "fm")
pa <- ggplot(d6a, aes(ratio, group, colour = src)) +
  geom_vline(xintercept = exp(-1), colour = muted, linetype = 3) + geom_vline(xintercept = 0.5, colour = muted, linetype = 2) + geom_vline(xintercept = 0.40, colour = pal[3], alpha = 0.6) +
  geom_boxplot(data = function(d) d[ave(seq_along(d$group), d$group, FUN = length) >= 5, ], aes(group = group), colour = muted, outlier.shape = NA, width = 0.5, fill = NA) +
  geom_point(position = position_jitter(height = 0.12, width = 0, seed = 1), size = 2.2, alpha = 0.85) +
  geom_text(data = ka, aes(x = 0.78, y = group, label = lab), inherit.aes = FALSE, size = 2.8, colour = muted) +
  scale_colour_manual(values = scol, name = NULL) + scale_x_continuous(limits = c(0.1, 0.8)) +
  labs(title = "a. B_MSY / B0", subtitle = "MSY-based only: total B for SEDAR South Atlantic,\nSSB otherwise. Boxes for groups with n >= 5", x = "B_MSY / B0", y = NULL) +
  th() + theme(legend.position = "bottom")
pb <- ggplot(d6b, aes(fm, group, colour = src)) + geom_vline(xintercept = 0.87, colour = muted, linetype = 3) +
  geom_boxplot(data = function(d) d[ave(seq_along(d$group), d$group, FUN = length) >= 5, ], aes(group = group), colour = muted, outlier.shape = NA, width = 0.5, fill = NA) +
  geom_point(position = position_jitter(height = 0.12, width = 0, seed = 1), size = 2.2, alpha = 0.85) +
  geom_text(data = kb, aes(x = 4.6, y = group, label = lab), inherit.aes = FALSE, size = 2.8, colour = muted) +
  annotate("text", x = 0.92, y = 0.55, hjust = 0, size = 2.8, colour = muted, label = "teleost mean 0.87 (Zhou et al. 2012)") +
  scale_colour_manual(values = scol, name = NULL) + scale_x_log10(limits = c(0.25, 5), breaks = c(0.25, 0.5, 1, 2, 4)) +
  labs(title = "b. F_MSY / M", subtitle = "Proxies excluded. SEDAR Gulf of America and\nCaribbean F are harvest rates, so not shown", x = "F_MSY / M (log scale)", y = NULL) +
  th() + theme(legend.position = "bottom")
p <- patchwork::wrap_plots(pa, pb, guides = "collect") +
  patchwork::plot_annotation(title = "Published reference points across U.S. stocks",
    subtitle = "RAM Legacy Stock Assessment Database v4.61 (values transcribed from each stock's assessment) and the SEDAR reports in this chapter",
    theme = theme(plot.title = element_text(face = "bold", colour = ink), plot.subtitle = element_text(colour = muted), legend.position = "bottom"))
save(p, "th06_us_reference_points.png", 13, 5.6)
cat(sprintf("RAM U.S.: SSB_MSY/SSB0 n = %d median %.2f; F_MSY/M n = %d median %.2f\n",
            nrow(r1), median(r1$SSBmsy_over_SSB0), nrow(r2), median(r2$Fmsy_over_M)))

# ==============================================================================
# th07: recruitment deviations
# ==============================================================================
set.seed(7); ny <- 42; yrs <- 1983 + 0:(ny - 1)
eps <- rnorm(ny)   # the same innovations for both cases, so only rho differs
sim_ar <- function(sd, rho) { e <- numeric(ny); e[1] <- sd * eps[1]
  for (t in 2:ny) e[t] <- rho * e[t - 1] + sqrt(1 - rho^2) * sd * eps[t]; e }
d7 <- rbind(data.frame(year = yrs, dev = sim_ar(0.6, 0.4), case = "Baseline: sigma_R 0.6, rho 0.4 (Thorson et al. 2014)"),
            data.frame(year = yrs, dev = sim_ar(0.6, 0), case = "No autocorrelation: sigma_R 0.6, rho 0"))
p <- ggplot(d7, aes(year, exp(dev))) + geom_hline(yintercept = 1, colour = muted) +
  geom_line(colour = pal[1]) + geom_point(colour = pal[1], size = 1.3) + facet_wrap(~case, ncol = 1) +
  scale_y_log10() +
  labs(title = "Recruitment deviations: one random draw of each process",
       subtitle = "Log-normal AR(1), same random innovations in both panels. Each year's deviation multiplies the recruitment\nthat replaces natural deaths; survey trends condition the draws in the SIR",
       x = NULL, y = "Recruitment multiplier (log scale)") + th()
save(p, "th07_recruitment.png", 9, 5.6)

# ==============================================================================
# th08: thermal performance
# ==============================================================================
er <- read.csv("Projects/StThomas_Trap/data_assumed/env_response.csv")
er <- er[er$type == "thermal_performance" & is.finite(er$t_opt), ]
tg <- seq(24, 33, by = 0.05)
d8 <- do.call(rbind, lapply(seq_len(nrow(er)), function(j) data.frame(group = er$group[j], sst = tg,
  m = exp(-0.5 * ((tg - er$t_opt[j]) / er$t_width[j])^2) / exp(-0.5 * ((er$baseline[j] - er$t_opt[j]) / er$t_width[j])^2))))
p <- ggplot(d8, aes(sst, m, group = group)) +
  annotate("rect", xmin = 26.5, xmax = 28.9, ymin = -Inf, ymax = Inf, fill = "#e3eefb") +
  annotate("text", x = 27.7, y = 0.08, label = "St. Croix annual\nmean SST range", size = 2.8, colour = muted) +
  geom_hline(yintercept = 1, colour = muted, linetype = 2) +
  geom_line(colour = pal[2], alpha = 0.6) +
  labs(title = "Thermal performance: production multiplier relative to the 1983-2024 mean SST",
       subtitle = sprintf("Gaussian curves from FishBase/AquaMaps temperature preferences (%d groups); used for climate projections", length(unique(er$group))),
       x = "Sea surface temperature (deg C)", y = "Production multiplier") + th()
save(p, "th08_thermal.png", 9, 5)

# ==============================================================================
# th09: optional processes - depensation forms and open recruitment
# ==============================================================================
z <- seq(0, 1, length.out = 300); n0 <- pt_shape(0.35); g0 <- abs(z - z^n0); g0 <- g0 / max(g0)
d9 <- rbind(data.frame(B = z, y = g0, form = "No depensation"),
            data.frame(B = z, y = g0 * z^2 / (z^2 + 0.2^2), form = "Earlier sigmoid (B/K)^2/((B/K)^2+0.2^2)"),
            data.frame(B = z, y = g0 * pmin(1, z / 0.2), form = "Revised: min(1, (B/K)/0.2)"))
pa <- ggplot(d9, aes(B, y, colour = form, linetype = form)) + geom_line(linewidth = 0.9) +
  geom_vline(xintercept = c(0.2, 0.35), colour = muted, linetype = 3) +
  annotate("text", x = c(0.2, 0.35), y = 1.04, label = c("theta", "B_MSY"), size = 3, colour = muted, parse = FALSE) +
  scale_colour_manual(values = c(pal[2], ink, pal[1]), name = NULL) + scale_linetype_manual(values = c(2, 1, 1), name = NULL) +
  labs(title = "a. Depensation (optional; off)", subtitle = "The sigmoid cut production 25% at B_MSY", x = "B / K", y = "Surplus production / MSY") +
  th() + theme(legend.position = "bottom", legend.direction = "vertical")
d9b <- do.call(rbind, lapply(c(0, 0.5, 0.8), function(phi)
  data.frame(B = z, phi = phi, y = (1 - phi) * g0 + phi * 2 * (1 - z))))   # local PT part + imported part 2xM(K - B), / MSY
pb <- ggplot(d9b, aes(B, y, colour = factor(phi))) + geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(ink, pal[3], pal[1]), name = "Imported share phi") +
  labs(title = "b. Open recruitment (optional; off)", subtitle = "Imported recruits do not depend on local biomass", x = "B / K", y = "Net production / MSY") +
  th() + theme(legend.position = "bottom")
if (requireNamespace("patchwork", quietly = TRUE)) save(patchwork::wrap_plots(pa, pb), "th09_optional.png", 11, 5.4)

# ==============================================================================
# th10: evidence map - which processes are in the baseline
# ==============================================================================
ev <- read.csv(text = "process,theory,data,status
Habitat NPP x area,3,3,baseline
Trophic transfer (Lindeman),3,2,baseline
Diet x habitat partitioning,2.6,2.4,baseline
K = P/M,3,2.6,baseline
Per-recruit x and B_MSY/K,3,2.2,baseline
Pella-Tomlinson production,3,2.4,baseline
Recruitment AR(1) + survey conditioning,2.8,2.6,baseline
No-take areas,2.6,3,baseline
Fishing feedback on pools,2.2,2.8,baseline
Thermal performance,2.4,2,baseline
Allee effect (conch),2.6,0.6,optional
Open recruitment,2.8,0.7,optional
Nursery dependence,2.4,0.8,optional
Coral refuge / coral dynamics,2,0.9,optional
Herbivory-coral feedback,2,0.5,optional
Ghost fishing,1.8,0.8,optional
Hurricane losses,1.8,1,optional
Lionfish / Sargassum,1.6,0.6,optional
Fixed immigration,1.2,0.3,optional
Extra process error,1.2,0.5,optional")
p <- ggplot(ev, aes(data, theory, colour = status)) +
  annotate("rect", xmin = 1.5, xmax = 3.2, ymin = 1.5, ymax = 3.2, fill = "#eef6ee") +
  annotate("text", x = 3.15, y = 1.58, hjust = 1, size = 3, colour = muted, label = "Baseline zone: strong theory AND documentable inputs") +
  geom_point(size = 3)
p <- p + (if (requireNamespace("ggrepel", quietly = TRUE)) ggrepel::geom_text_repel(aes(label = process), size = 3, show.legend = FALSE, max.overlaps = 30)
          else geom_text(aes(label = process), size = 2.8, vjust = -0.9, show.legend = FALSE)) +
  scale_colour_manual(values = c(baseline = pal[3], optional = pal[2]), labels = c("Baseline (on)", "Optional (off)"), name = NULL) +
  scale_x_continuous(limits = c(0, 3.2), breaks = c(0.5, 1.5, 2.5), labels = c("Expert or placeholder", "Partial / transferred", "Local or published data")) +
  scale_y_continuous(limits = c(1, 3.2), breaks = c(1.25, 2, 2.75), labels = c("Plausible", "Supported", "Established theory")) +
  labs(title = "Why each process is in or out of the baseline",
       subtitle = "Qualitative placement (judgement documented in docs/model_theory.md):\na process stays in the baseline only if both the theory and the inputs are strong",
       x = "Availability of inputs for the U.S. Caribbean", y = "Theoretical support") + th() + theme(legend.position = "bottom")
save(p, "th10_evidence_map.png", 10, 6.6)
cat("Figures written to", out, "\n")
