# ==============================================================================
# Plotting helpers (require ggplot2)
# ==============================================================================
# Colour roles follow a fixed, colour-vision-deficiency validated categorical
# order (series assigned in fixed order, never cycled) and a reserved status
# palette that is always paired with a text label.
# ==============================================================================

#' Categorical palette (fixed order)
#' @export
ttm_palette <- function() c("#2a78d6", "#eb6834", "#1baf7a", "#eda100",
                            "#e87ba4", "#008300", "#6250d6", "#e34948")

#' Status palette (reserved for status; always shown with labels)
#' @export
ttm_status_palette <- function() c("Below target" = "#0ca30c", "Caution" = "#fab219",
                                   "Overfishing" = "#ec835a", "Overfished" = "#d03b3b",
                                   "Prohibited" = "#8a8984")

.need_gg <- function() if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Install ggplot2 for plots")

.theme_ttm <- function(base = 11) {
  ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", colour = "#0b0b0b"),
      plot.subtitle = ggplot2::element_text(colour = "#52514e"),
      axis.text = ggplot2::element_text(colour = "#52514e"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e5e0", linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold"),
      legend.position = "top",
      plot.background = ggplot2::element_rect(fill = "#fcfcfb", colour = NA))
}

.scen_cols <- function(sc) setNames(ttm_palette()[seq_along(sc)], sc)

#' Primary production budget by habitat (median and 90% interval)
#' @param res `ttm_results`
#' @param scenario scenario
#' @export
plot_energy_budget <- function(res, scenario = "Baseline") {
  .need_gg()
  yy <- .ref_years(res)
  P1 <- apply(get_metric(res, "P1", scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  h <- res$proj$habitats
  df <- data.frame(habitat = colnames(P1), type = h$type,
                   p50 = apply(P1, 2, stats::median), lo = apply(P1, 2, stats::quantile, 0.05),
                   hi = apply(P1, 2, stats::quantile, 0.95))
  df$habitat <- factor(df$habitat, levels = df$habitat[order(df$p50)])
  ggplot2::ggplot(df, ggplot2::aes(y = habitat, x = p50)) +
    ggplot2::geom_col(fill = ttm_palette()[1], width = 0.6) +
    ggplot2::geom_errorbarh(ggplot2::aes(xmin = lo, xmax = hi), height = 0.2, colour = "#52514e") +
    ggplot2::scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    ggplot2::labs(title = "Primary production entering the food web",
                  subtitle = sprintf("t wet weight per year (median, 90%% interval), %s-%s", yy[1], utils::tail(yy, 1)),
                  x = "t WW / yr (log scale)", y = NULL) + .theme_ttm()
}

#' Group MMSY intervals with current catch and management benchmarks
#' @param res `ttm_results`
#' @param scenario scenario
#' @param fmp_only plot only FMP groups
#' @param units "lb" or "t"
#' @export
plot_reference_points <- function(res, scenario = "Baseline", fmp_only = TRUE, units = "lb") {
  .need_gg()
  rp <- reference_points(res, scenario)
  if (fmp_only) rp <- rp[rp$group_type == "fmp", ]
  sfx <- if (units == "lb") "_lb" else "_t"
  df <- data.frame(group = rp$group, lo = rp[[paste0("MMSY_p05", sfx)]], q25 = rp[[paste0("MMSY_p25", sfx)]],
                   med = rp[[paste0("MMSY_p50", sfx)]], q75 = rp[[paste0("MMSY_p75", sfx)]],
                   hi = rp[[paste0("MMSY_p95", sfx)]], catch = rp[[paste0("catch", sfx)]],
                   trap = ifelse(rp$trap_relevant, "Trap-caught", "Other gears"))
  df$group <- factor(df$group, levels = df$group[order(df$med)])
  p <- ggplot2::ggplot(df, ggplot2::aes(y = group)) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = lo, xmax = hi), colour = "#86b6ef", linewidth = 1.2) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = q25, xmax = q75), colour = ttm_palette()[1], linewidth = 3) +
    ggplot2::geom_point(ggplot2::aes(x = med, shape = "MMSY median"), colour = "#0b0b0b", size = 2.2) +
    ggplot2::geom_point(data = df[df$catch > 0.01 * df$lo, ],
                        ggplot2::aes(x = catch, shape = "Current catch (expanded)"),
                        colour = ttm_palette()[2], size = 2.6)
  bm <- res$proj$benchmarks
  if (is.null(bm)) {
    message("No 'benchmarks.csv' data found; skipping benchmark overlay in plot_reference_points().")
  } else if (units == "lb") {
    .require_cols(bm, c("group", "metric", "value_lb"), "benchmarks.csv")
    bm <- bm[bm$group %in% df$group, ]
    if (nrow(bm)) p <- p + ggplot2::geom_point(data = bm, ggplot2::aes(x = value_lb, y = group, shape = paste("Benchmark", metric)),
                                               colour = "#52514e", size = 2.4)
  }
  p + ggplot2::scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    ggplot2::scale_shape_manual(values = c("MMSY median" = 16, "Current catch (expanded)" = 17,
                                           "Benchmark MSY_proxy" = 18, "Benchmark OFL" = 5, "Benchmark ABC" = 0, "Benchmark ACL" = 4), name = NULL) +
    ggplot2::labs(title = "Group-level MMSY (prevailing conditions)",
                  subtitle = "Bars: 50% (dark) and 90% (light) intervals; log scale",
                  x = paste0("MMSY (", units, " / yr)"), y = NULL) + .theme_ttm()
}

#' Status stoplight across scenarios (catch / MMSY at end of projection)
#' @param res `ttm_results`
#' @param years years to average (default last 3 projection years)
#' @export
plot_scenario_status <- function(res, years = NULL) {
  .need_gg()
  st <- res$proj$settings
  if (is.null(years)) {
    proj_end <- .require_setting(st, "proj_end")
    years <- seq(proj_end - 2, proj_end)
  }
  rp <- do.call(rbind, lapply(res$scenarios, function(s) reference_points(res, s, years)))
  rp <- rp[rp$group_type == "fmp", ]
  rp$scenario <- factor(rp$scenario, levels = res$scenarios)
  ord <- rp[rp$scenario == "Baseline", ]; ord <- ord$group[order(ord$U_catch_over_MMSY)]
  rp$group <- factor(rp$group, levels = ord)
  rp$label <- ifelse(rp$harvest_allowed, sprintf("%.2f", rp$U_catch_over_MMSY), "-")
  ggplot2::ggplot(rp, ggplot2::aes(x = scenario, y = group, fill = status)) +
    ggplot2::geom_tile(colour = "#fcfcfb", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = label), size = 3, colour = "#0b0b0b") +
    ggplot2::scale_fill_manual(values = ttm_status_palette(), drop = FALSE, name = "Status") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(title = "Catch relative to MMSY across scenarios",
                  subtitle = sprintf("Median catch / MMSY, %d-%d. Overfished = B/BMSY < 0.5; Overfishing = catch > median MMSY (OFL proxy); Caution = catch > P* target",
                                     min(years), max(years)), x = NULL, y = NULL) +
    .theme_ttm() + ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 20, hjust = 0),
                                  panel.grid = ggplot2::element_blank(),
                                  plot.margin = ggplot2::margin(10, 60, 10, 10))
}

#' Projected trajectories for selected groups and scenarios
#' @param res `ttm_results`
#' @param metric "BBmsy", "MMSY", "B", "C", "U", "EU"
#' @param groups groups to show (default trap-relevant harvested groups)
#' @param scenarios scenarios
#' @export
plot_trajectories <- function(res, metric = "BBmsy", groups = NULL, scenarios = res$scenarios) {
  .need_gg()
  hist_end <- .require_setting(res$proj$settings, "hist_end")
  g <- res$proj$groups
  .require_cols(g, c("group", "trap_relevant", "harvest_allowed"), "groups.csv")
  if (is.null(groups)) {
    groups <- g$group[as.logical(g$trap_relevant) & as.logical(g$harvest_allowed)]
    if (!length(groups)) {
      stop("No trap-relevant harvested groups found in 'groups.csv' for plot_trajectories(). Pass 'groups' explicitly or set trap_relevant=TRUE and harvest_allowed=TRUE in 'groups.csv'.")
    }
  }
  df <- summarize_timeseries(res, metric, scenarios, groups)
  df$scenario <- factor(df$scenario, levels = scenarios)
  ylab <- switch(metric, BBmsy = "B / BMSY", U = "Catch / MMSY", EU = "Energy utilization (catch / production)",
                 paste(metric, "(t)"))
  base <- df[df$scenario == scenarios[1], ]
  p <- ggplot2::ggplot(df, ggplot2::aes(x = year, y = p50, colour = scenario)) +
    ggplot2::geom_ribbon(data = base, ggplot2::aes(ymin = p25, ymax = p75), fill = ttm_palette()[1],
                         alpha = 0.15, colour = NA) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_line(data = base, linewidth = 1.0) +
    ggplot2::geom_vline(xintercept = hist_end + 0.5, linetype = "dashed", colour = "#8a8984") +
    ggplot2::facet_wrap(~group, scales = "free_y") +
    ggplot2::scale_colour_manual(values = .scen_cols(scenarios), name = NULL) +
    ggplot2::labs(title = paste("Trajectories:", ylab),
                  subtitle = sprintf("Median by scenario; shaded = 50%% interval for %s; dashed line = start of projection", scenarios[1]),
                  x = NULL, y = ylab) + .theme_ttm()
  if (metric %in% c("BBmsy", "U")) p <- p + ggplot2::geom_hline(yintercept = 1, colour = "#52514e", linewidth = 0.3)
  p
}

#' Gear effort multipliers that keep every group at or below its gear-specific MMSY
#' @param ga output of [gear_allocation()]
#' @export
plot_effort_ceilings <- function(ga) {
  .need_gg()
  df <- ga$effort_ceilings
  df$label <- sprintf("choke: %s (%.0f%%)", df$choke_group, 100 * df$P_choke)
  ggplot2::ggplot(df, ggplot2::aes(y = gear)) +
    ggplot2::geom_vline(xintercept = 1, colour = "#52514e", linewidth = 0.3) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = effort_multiplier_p05, xmax = effort_multiplier_p95),
                            colour = "#86b6ef", linewidth = 1.2) +
    ggplot2::geom_point(ggplot2::aes(x = effort_multiplier_p50), colour = ttm_palette()[1], size = 2.6) +
    ggplot2::geom_point(ggplot2::aes(x = effort_multiplier_target), colour = ttm_palette()[2], shape = 18, size = 3) +
    ggplot2::geom_text(ggplot2::aes(x = effort_multiplier_p95, label = label), hjust = -0.05, size = 3, colour = "#52514e") +
    ggplot2::scale_x_log10(expand = ggplot2::expansion(mult = c(0.05, 0.6))) +
    ggplot2::labs(title = "Gear-specific effort ceilings and choke groups",
                  subtitle = "Multiplier of current effort that brings the most-limiting group to its gear MMSY\n(circle = median, diamond = P* target, bar = 90% interval; 1 = current effort)",
                  x = "Effort multiplier (log scale)", y = NULL) + .theme_ttm()
}

#' Habitat drivers through time: habitat quality index and benthic production
#' @param res `ttm_results`
#' @param habitat habitat to show quality for
#' @param scenarios scenarios
#' @export
plot_habitat_drivers <- function(res, habitat = "coral_reef", scenarios = res$scenarios) {
  .need_gg()
  hist_end <- .require_setting(res$proj$settings, "hist_end")
  .require_cols(res$proj$habitats, "habitat", "habitats.csv")
  if (!habitat %in% res$proj$habitats$habitat) {
    stop("Habitat '", habitat, "' not found in 'habitats.csv' for plot_habitat_drivers(). Add habitat '", habitat, "' to 'habitats.csv' or pass a valid 'habitat' name.")
  }
  out <- do.call(rbind, lapply(scenarios, function(s) {
    Q <- get_metric(res, "Q", s)[, , habitat]
    data.frame(scenario = s, year = as.integer(colnames(Q)),
               p50 = apply(Q, 2, stats::median), p25 = apply(Q, 2, stats::quantile, 0.25),
               p75 = apply(Q, 2, stats::quantile, 0.75))
  }))
  out$scenario <- factor(out$scenario, levels = scenarios)
  ggplot2::ggplot(out, ggplot2::aes(year, p50, colour = scenario, fill = scenario)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = p25, ymax = p75), alpha = 0.12, colour = NA) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::geom_vline(xintercept = hist_end + 0.5, linetype = "dashed", colour = "#8a8984") +
    ggplot2::scale_colour_manual(values = .scen_cols(scenarios), name = NULL) +
    ggplot2::scale_fill_manual(values = .scen_cols(scenarios), name = NULL) +
    ggplot2::labs(title = paste("Habitat quality index:", habitat),
                  subtitle = "Relative to reference (1 = reference condition); drives refuge-dependent capacity",
                  x = NULL, y = "Quality index") + .theme_ttm()
}

#' Prior vs SIR-conditioned MMSY for selected groups
#' @param res `ttm_results` with SIR applied
#' @param groups groups to show (default: groups used in SIR)
#' @export
plot_sir <- function(res, groups = NULL) {
  .need_gg()
  if (is.null(res$sir)) stop("No SIR calibration results ('res$sir') found for plot_sir(). Run apply_sir() or enable SIR in run_ttm().")
  if (is.null(groups)) {
    idx_g <- if (is.null(res$proj$indices)) {
      message("No 'indices.csv' data found; skipping index groups in plot_sir().")
      character(0)
    } else {
      .require_cols(res$proj$indices, "group", "indices.csv")
      unlist(strsplit(res$proj$indices$group, ";"))
    }
    bm <- res$proj$benchmarks
    bm_g <- if (is.null(bm)) {
      message("No 'benchmarks.csv' data found; skipping benchmark groups in plot_sir().")
      character(0)
    } else {
      .require_cols(bm, c("group", "use_in_sir"), "benchmarks.csv")
      bm$group[as.logical(bm$use_in_sir) %in% TRUE]
    }
    groups <- unique(c(idx_g, bm_g))
    if (!length(groups)) {
      stop("No groups available for plot_sir(). Pass 'groups' explicitly or supply 'indices.csv' / SIR 'benchmarks.csv'.")
    }
  }
  MM <- res$stage1$MMSY_ref[, groups, drop = FALSE]
  pr <- .prior_rows(res)   # undo the adaptive proposal so the "prior" curve is the prior
  df <- rbind(
    data.frame(dist = "Prior", group = rep(groups, each = length(pr)), MMSY_lb = t_to_lb(as.vector(MM[pr, , drop = FALSE]))),
    data.frame(dist = "SIR posterior", group = rep(groups, each = length(res$draws)),
               MMSY_lb = t_to_lb(as.vector(MM[res$draws, , drop = FALSE]))))
  p <- ggplot2::ggplot(df, ggplot2::aes(MMSY_lb, colour = dist, fill = dist)) +
    ggplot2::geom_density(alpha = 0.15, linewidth = 0.7) +
    ggplot2::facet_wrap(~group, scales = "free") +
    ggplot2::scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    ggplot2::scale_colour_manual(values = ttm_palette()[1:2], name = NULL) +
    ggplot2::scale_fill_manual(values = ttm_palette()[1:2], name = NULL) +
    ggplot2::labs(title = "MMSY: prior vs SIR-conditioned",
                  subtitle = sprintf("ESS = %.0f of %d draws", res$sir$ess, res$n_prior),
                  x = "MMSY (lb / yr, log scale)", y = "Density") + .theme_ttm()
  bm <- res$proj$benchmarks
  if (!is.null(bm)) {
    .require_cols(bm, c("group", "metric", "value_lb", "use_in_sir"), "benchmarks.csv")
    us <- as.logical(bm$use_in_sir)
    bm <- bm[bm$group %in% groups & (us %in% TRUE | (!any(us %in% TRUE) & bm$metric == "OFL")), ]
    if (nrow(bm)) p <- p + ggplot2::geom_vline(data = bm, ggplot2::aes(xintercept = value_lb), linetype = "dashed", colour = "#52514e")
  }
  p
}

#' Save the standard figure set
#' @param res `ttm_results`
#' @param dir output directory
#' @export
save_standard_plots <- function(res, dir) {
  .need_gg()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  sv <- function(p, f, w = 9, h = 6) ggplot2::ggsave(file.path(dir, f), p, width = w, height = h, dpi = 200, bg = "#fcfcfb")
  sv(plot_energy_budget(res), "fig01_energy_budget.png", 8, 4.5)
  sv(plot_reference_points(res), "fig02_group_mmsy.png", 9, 7)
  sv(plot_scenario_status(res), "fig03_scenario_status.png", 11, 7)
  sv(plot_trajectories(res, "BBmsy"), "fig04_bbmsy_trajectories.png", 12, 7)
  sv(plot_trajectories(res, "MMSY"), "fig05_mmsy_trajectories.png", 12, 7)
  if ("coral_reef" %in% res$proj$habitats$habitat) {
    sv(plot_habitat_drivers(res), "fig06_coral_quality.png", 9, 5)
  } else {
    message("Habitat 'coral_reef' not in 'habitats.csv'; skipping 'fig06_coral_quality.png'.")
  }
  if (length(res$proj$gear_names)) {
    sv(plot_effort_ceilings(gear_allocation(res)), "fig07_effort_ceilings.png", 10, 4.5)
  } else {
    message("No gears defined; skipping 'fig07_effort_ceilings.png'.")
  }
  if (!is.null(res$sir)) {
    sv(plot_sir(res), "fig08_sir.png", 10, 5)
  } else {
    message("No SIR results found; skipping 'fig08_sir.png'.")
  }
  if (!is.null(res$proj$env_covariates)) {
    sv(plot_environment(res$proj), "fig09_environment.png", 10, 6)
  } else {
    message("No 'env_covariates.csv' data found; skipping 'fig09_environment.png'.")
  }
  if (!is.null(res$proj$disturbances)) {
    sv(plot_disturbances(res$proj), "fig10_hurricanes.png", 10, 4)
  } else {
    message("No 'disturbances.csv' data found; skipping 'fig10_hurricanes.png'.")
  }
  invisible(list.files(dir, pattern = "png$", full.names = TRUE))
}

#' Environmental drivers panel (covariates and disturbance events)
#'
#' Small multiples of the historical covariates (with observation SD bands)
#' and a lollipop timeline of disturbance intensities.
#' @param proj a `ttm_project`
#' @param variables covariates to show
#' @param labels facet labels
#' @export
plot_environment <- function(proj, variables = c("sst", "dhw", "npp_pelagic_index", "coral_cover"),
                             labels = c("SST (degC, annual mean)", "Degree heating weeks (annual max)",
                                        "Pelagic NPP index (VGPM ensemble)", "Coral cover (proportion)")) {
  .need_gg()
  if (is.null(proj$env_covariates)) {
    stop("No 'env_covariates.csv' data found in project for plot_environment(). Add 'env_covariates.csv' to your project.")
  }
  .require_cols(proj$env_covariates, c("year", "variable", "value", "sd"), "env_covariates.csv")
  hist_start <- .require_setting(proj$settings, "hist_start")
  hist_end <- .require_setting(proj$settings, "hist_end")
  ec <- proj$env_covariates
  ec <- ec[ec$variable %in% variables & ec$year <= hist_end & ec$year >= hist_start, ]
  if (any(is.na(ec$sd))) {
    stop("Missing 'sd' values in 'env_covariates.csv' for plot_environment(). Supply explicit 'sd' values in 'env_covariates.csv'.")
  }
  ec$panel <- factor(labels[match(ec$variable, variables)], levels = labels)
  p1 <- ggplot2::ggplot(ec, ggplot2::aes(year, value)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = value - sd, ymax = value + sd), fill = "#86b6ef", alpha = 0.5) +
    ggplot2::geom_line(colour = ttm_palette()[1], linewidth = 0.8) +
    ggplot2::geom_point(colour = ttm_palette()[1], size = 1.2) +
    ggplot2::facet_wrap(~panel, scales = "free_y", ncol = 2) +
    ggplot2::labs(x = NULL, y = NULL, title = "Environmental drivers acquired from public APIs",
                  subtitle = "Lines: annual values; bands: observation uncertainty (+/- 1 SD) propagated in the Monte Carlo") +
    .theme_ttm()
  p1
}

#' Disturbance (hurricane) intensity timeline
#' @param proj a `ttm_project`
#' @export
plot_disturbances <- function(proj) {
  .need_gg()
  if (is.null(proj$disturbances)) {
    stop("No 'disturbances.csv' data found in project for plot_disturbances(). Add 'disturbances.csv' to your project.")
  }
  .require_cols(proj$disturbances, c("year", "event", "intensity"), "disturbances.csv")
  d <- proj$disturbances
  d <- d[!is.na(d$year) & !grepl("other gears", d$event), ]
  d$label <- sub("^Hurricane ", "", sub(" \\(AL[0-9]+\\)", "", d$event))
  d <- d[order(d$year, -d$intensity), ]
  lab <- d[d$intensity >= 0.3, ]
  # stagger labels of nearby events left/right to avoid overlap
  lab$hjust <- 0.5
  for (k in seq_len(nrow(lab))[-1]) if (lab$year[k] - lab$year[k - 1] < 5) {
    if (lab$hjust[k - 1] == 0.5) lab$hjust[k - 1] <- 1.05
    lab$hjust[k] <- -0.05
  }
  ggplot2::ggplot(d, ggplot2::aes(year, intensity)) +
    ggplot2::geom_segment(ggplot2::aes(xend = year, y = 0, yend = intensity), colour = "#86b6ef", linewidth = 1.2) +
    ggplot2::geom_point(colour = ttm_palette()[2], size = 3) +
    ggplot2::geom_text(data = lab, ggplot2::aes(label = paste(label, year), hjust = hjust),
                       vjust = -0.9, size = 3.2, colour = "#0b0b0b") +
    ggplot2::scale_y_continuous(limits = c(0, 1.15), breaks = c(0, 0.5, 1)) +
    ggplot2::labs(title = "Hurricane disturbance intensity (NHC HURDAT2)", x = NULL,
                  y = "Intensity (0-1)", subtitle = "Wind at closest approach x distance decay; losses scale with intensity") +
    .theme_ttm()
}

#' Tornado plot of global sensitivity (SRRC) for one output
#' @param sa output of [sensitivity_analysis()]
#' @param output output name
#' @export
plot_sensitivity <- function(sa, output = unique(sa$output)[1]) {
  .need_gg()
  d <- sa[sa$output == output, ]
  d$input <- factor(d$input, levels = rev(d$input[order(-abs(d$SRRC))]))
  d$sign <- ifelse(d$SRRC > 0, "increases output", "decreases output")
  ggplot2::ggplot(d, ggplot2::aes(SRRC, input, fill = sign)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_vline(xintercept = 0, colour = "#52514e", linewidth = 0.3) +
    ggplot2::scale_fill_manual(values = c("increases output" = ttm_palette()[1], "decreases output" = ttm_palette()[2]), name = NULL) +
    ggplot2::labs(title = paste("Global sensitivity:", output),
                  subtitle = sprintf("Standardized rank regression coefficients; rank-model R2 = %.2f", d$R2_rank_model[1]),
                  x = "SRRC", y = NULL) + .theme_ttm()
}

#' Out-of-sample predictions vs held-out observations
#' @param val output of [validate_out_of_sample()]
#' @export
plot_validation <- function(val) {
  .need_gg()
  o <- val$observations
  n_by <- table(o$index); one <- o[o$index %in% names(n_by)[n_by == 1], , drop = FALSE]
  many <- o[o$index %in% names(n_by)[n_by > 1], , drop = FALSE]
  ggplot2::ggplot(o, ggplot2::aes(year)) +
    ggplot2::geom_ribbon(data = many, ggplot2::aes(ymin = pred_p05, ymax = pred_p95), fill = "#86b6ef", alpha = 0.5) +
    ggplot2::geom_line(data = many, ggplot2::aes(y = pred_p50, colour = "Predicted (median)"), linewidth = 0.7) +
    ggplot2::geom_linerange(data = one, ggplot2::aes(ymin = pred_p05, ymax = pred_p95), colour = "#86b6ef", linewidth = 4) +
    ggplot2::geom_point(data = one, ggplot2::aes(y = pred_p50, colour = "Predicted (median)"), size = 2, shape = 15) +
    ggplot2::geom_point(ggplot2::aes(y = observed, colour = "Held-out observation"), size = 1.8) +
    ggplot2::facet_wrap(~index, scales = "free_y") +
    ggplot2::scale_colour_manual(values = c("Predicted (median)" = ttm_palette()[1], "Held-out observation" = ttm_palette()[2]), name = NULL) +
    ggplot2::labs(title = "Out-of-sample validation", subtitle = "90% predictive interval from calibration without these data",
                  x = NULL, y = "Index (or scale-free anomaly)") + .theme_ttm()
}

#' Leave-one-benchmark-out predictions
#' @param lb output of [loo_benchmarks()]
#' @export
plot_loo_benchmarks <- function(lb) {
  .need_gg()
  ggplot2::ggplot(lb, ggplot2::aes(y = held_out)) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = pred_p05, xmax = pred_p95), colour = "#86b6ef", linewidth = 3) +
    ggplot2::geom_point(ggplot2::aes(x = pred_p50, shape = "Predicted MMSY (median)"), colour = ttm_palette()[1], size = 3) +
    ggplot2::geom_point(ggplot2::aes(x = benchmark_lb, shape = "Held-out assessment benchmark"), colour = ttm_palette()[2], size = 3.5) +
    ggplot2::scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    ggplot2::scale_shape_manual(values = c("Predicted MMSY (median)" = 16, "Held-out assessment benchmark" = 18), name = NULL) +
    ggplot2::labs(title = "Leave-one-benchmark-out validation",
                  subtitle = "Each assessment benchmark predicted from a calibration that excludes it (bar = 90% interval)",
                  x = "lb / yr (log scale)", y = NULL) + .theme_ttm()
}

#' Ecosystem-overfishing indices through time with thresholds
#' @param eo output of [ecosystem_overfishing_indices()]
#' @export
plot_eco_indices <- function(eo) {
  .need_gg()
  th <- attr(eo, "thresholds")
  d <- rbind(data.frame(year = eo$year, index = "Ryther index (t / km2 / yr)", p50 = eo$ryther_p50, lo = eo$ryther_p05, hi = eo$ryther_p95),
             data.frame(year = eo$year, index = "Fogarty ratio (per mil)", p50 = eo$fogarty_permil_p50, lo = eo$fogarty_permil_p05, hi = eo$fogarty_permil_p95))
  thr <- rbind(data.frame(index = "Ryther index (t / km2 / yr)", y = th$ryther),
               data.frame(index = "Fogarty ratio (per mil)", y = th$fogarty))
  ggplot2::ggplot(d, ggplot2::aes(year, p50)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = "#86b6ef", alpha = 0.5) +
    ggplot2::geom_line(colour = ttm_palette()[1], linewidth = 0.8) +
    ggplot2::geom_hline(data = thr, ggplot2::aes(yintercept = y), linetype = "dashed", colour = ttm_palette()[2]) +
    ggplot2::facet_wrap(~index, scales = "free_y", ncol = 1) +
    ggplot2::labs(title = "Ecosystem-overfishing indices (Link & Watson 2019)",
                  subtitle = "Median and 90% interval; dashed lines = proposed thresholds", x = NULL, y = NULL) + .theme_ttm()
}

#' Structural ensemble: MMSY by variant for selected groups
#' @param ens output of [run_structural_ensemble()]
#' @param groups groups to show
#' @export
plot_ensemble <- function(ens, groups = c("spiny_lobster", "queen_triggerfish", "parrotfish_2", "grunts")) {
  .need_gg()
  d <- ens$by_variant[ens$by_variant$group %in% groups, ]
  d$variant <- factor(d$variant, levels = unique(ens$by_variant$variant))
  ggplot2::ggplot(d, ggplot2::aes(y = variant)) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = MMSY_p05_lb, xmax = MMSY_p95_lb), colour = "#86b6ef", linewidth = 2) +
    ggplot2::geom_point(ggplot2::aes(x = MMSY_p50_lb), colour = ttm_palette()[1], size = 2.4) +
    ggplot2::facet_wrap(~group, scales = "free_x") +
    ggplot2::scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
    ggplot2::labs(title = "Structural uncertainty: MMSY under alternative model assumptions",
                  subtitle = "Median and 90% interval per variant (lb / yr, log scale)", x = NULL, y = NULL) + .theme_ttm()
}

#' TTM MMSY vs catch-only MSY and assessment OFLs
#' @param mc output of [method_comparison()]
#' @export
plot_method_comparison <- function(mc) {
  .need_gg()
  d <- rbind(data.frame(group = mc$group, method = "TTM MMSY", p05 = mc$MMSY_p05_lb, p50 = mc$MMSY_p50_lb, p95 = mc$MMSY_p95_lb),
             data.frame(group = mc$group, method = "Catch-only (CMSY-style)", p05 = mc$CMSY_p05_lb, p50 = mc$CMSY_p50_lb, p95 = mc$CMSY_p95_lb))
  d <- d[is.finite(d$p50), ]
  d$group <- factor(d$group, levels = mc$group[order(mc$MMSY_p50_lb)])
  p <- ggplot2::ggplot(d, ggplot2::aes(y = group, colour = method)) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = p05, xmax = p95), linewidth = 1.6, position = ggplot2::position_dodge(width = 0.6)) +
    ggplot2::geom_point(ggplot2::aes(x = p50), size = 2.2, position = ggplot2::position_dodge(width = 0.6)) +
    ggplot2::scale_colour_manual(values = c("TTM MMSY" = ttm_palette()[1], "Catch-only (CMSY-style)" = ttm_palette()[2])) +
    ggplot2::scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE))
  if ("OFL_lb" %in% names(mc) && any(is.finite(mc$OFL_lb)))
    p <- p + ggplot2::geom_point(data = mc[is.finite(mc$OFL_lb), ], ggplot2::aes(x = OFL_lb, y = group), inherit.aes = FALSE,
                                 shape = 4, size = 3, stroke = 1.2, colour = "black")
  p + ggplot2::labs(title = "Independent comparator: TTM MMSY vs catch-only MSY",
                    subtitle = "Median and 90% interval (lb / yr, log scale); x = assessment OFL", x = NULL, y = NULL, colour = NULL) +
    .theme_ttm() + ggplot2::theme(legend.position = "top")
}

#' Value of information by data stream
#' @param voi output of [value_of_information()]
#' @param output which output to show
#' @export
plot_voi <- function(voi, output = "total_focus_MMSY") {
  .need_gg()
  d <- voi$streams[voi$streams$output == output & voi$streams$S1_sum > 0.005, ]
  d$data_stream <- factor(d$data_stream, levels = d$data_stream[order(d$S1_sum)])
  ggplot2::ggplot(d, ggplot2::aes(x = S1_sum, y = data_stream)) +
    ggplot2::geom_col(fill = ttm_palette()[1], width = 0.65) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", 100 * S1_sum)), hjust = -0.15, size = 3.4, colour = "#34474F") +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(title = "Value of information: share of MMSY variance each data stream could remove",
                  subtitle = sprintf("First-order variance contribution, %s (prior draws)", gsub("_", " ", output)), x = NULL, y = NULL) +
    .theme_ttm()
}

#' Closed-loop MSE performance
#' @param mse output of [run_mse()]
#' @export
plot_mse <- function(mse) {
  .need_gg()
  s <- mse$summary
  s$procedure <- factor(s$procedure, levels = s$procedure)
  d <- rbind(data.frame(procedure = s$procedure, metric = "P(any focus group < 0.5 BMSY in any year)", value = s$P_any_focus_overfished),
             if (!is.null(s$P_any_focus_overfished_dynB0))
               data.frame(procedure = s$procedure, metric = "P(any focus group < 0.5 BMSY, dynamic B0)", value = s$P_any_focus_overfished_dynB0),
             data.frame(procedure = s$procedure, metric = "Focus-group catch (k lb / yr)", value = s$focus_catch_lb_p50 / 1000),
             data.frame(procedure = s$procedure, metric = "Catch variability (AAV)", value = s$catch_AAV_p50),
             data.frame(procedure = s$procedure, metric = "Effort relative to 2024", value = s$effort_mult_p50))
  ggplot2::ggplot(d, ggplot2::aes(x = value, y = procedure)) +
    ggplot2::geom_col(fill = ttm_palette()[1], width = 0.6) +
    ggplot2::facet_wrap(~metric, scales = "free_x") +
    ggplot2::labs(title = "Closed-loop management strategy evaluation (final 10 projection years)",
                  subtitle = "Operating models = SIR-conditioned draws; procedures see noisy assessments or catch rates", x = NULL, y = NULL) +
    .theme_ttm()
}

#' Sobol' first- and total-order indices by data-source factor
#' @param s output of [sobol_analysis()]
#' @param outputs outputs to show (default: total and up to five groups)
#' @export
plot_sobol <- function(s, outputs = NULL) {
  .need_gg()
  if (is.null(outputs)) {
    outputs <- unique(s$output)
    if (!length(outputs)) stop("No outputs found in Sobol results 's' for plot_sobol().")
  }
  d <- s[s$output %in% outputs, ]
  ord <- stats::aggregate(ST ~ factor, data = d[d$output == outputs[1], ], FUN = mean)
  d$factor <- factor(d$factor, levels = ord$factor[order(ord$ST)])
  d$output <- factor(gsub("_", " ", d$output), levels = gsub("_", " ", outputs))
  dl <- rbind(data.frame(d[, c("output", "factor")], index = "Total order (ST)", val = d$ST, lo = d$ST_lo, hi = d$ST_hi),
              data.frame(d[, c("output", "factor")], index = "First order (S1)", val = d$S1, lo = d$S1_lo, hi = d$S1_hi))
  ggplot2::ggplot(dl, ggplot2::aes(y = factor, x = pmax(val, 0), fill = index)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
    ggplot2::geom_errorbarh(ggplot2::aes(xmin = pmax(lo, 0), xmax = pmax(hi, 0)), position = ggplot2::position_dodge(width = 0.75),
                            height = 0.25, colour = "#52514e", linewidth = 0.3) +
    ggplot2::facet_wrap(~output, scales = "free_x") +
    ggplot2::scale_fill_manual(values = c("Total order (ST)" = ttm_palette()[1], "First order (S1)" = ttm_palette()[4]), name = NULL) +
    ggplot2::labs(title = "Formal global sensitivity: Sobol' indices of log MMSY by data source",
                  subtitle = "Share of output variance (bars: estimate; whiskers: 90% bootstrap interval)", x = NULL, y = NULL) +
    .theme_ttm() + ggplot2::theme(legend.position = "top")
}
