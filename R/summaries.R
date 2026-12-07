# ==============================================================================
# Reference points, guild aggregation, gear allocation and SPF hand-off tables
# ==============================================================================
.benchmark_model_lb <- function(bm, groups) {
  if (is.null(bm) || !nrow(bm)) return(numeric(0))
  .require_cols(bm, c("group", "value_lb", "basis"), "benchmarks.csv")
  val <- as.numeric(bm$value_lb)
  if (any(is.na(val) | !is.finite(val))) {
    stop("Missing or non-finite 'value_lb' in 'benchmarks.csv'. Add numeric 'value_lb' values in 'benchmarks.csv'.")
  }
  if (any(is.na(bm$basis) | trimws(as.character(bm$basis)) == "")) {
    stop("Missing 'basis' in 'benchmarks.csv'. Set 'basis' to 'reported' or 'model' in 'benchmarks.csv'.")
  }
  cf <- if (!is.null(groups) && "landings_conversion" %in% names(groups)) {
    as.numeric(groups$landings_conversion[match(bm$group, groups$group)])
  } else {
    rep(NA_real_, nrow(bm))
  }
  y0 <- if (!is.null(groups) && "landings_conversion_from" %in% names(groups)) {
    as.numeric(groups$landings_conversion_from[match(bm$group, groups$group)])
  } else {
    rep(NA_real_, nrow(bm))
  }
  active <- !is.na(cf) & is.finite(cf) & cf > 0
  if ("year" %in% names(bm)) {
    active <- active & (is.na(y0) | is.na(bm$year) | as.numeric(bm$year) >= y0)
  } else {
    active <- active & is.na(y0)
  }
  basis <- tolower(trimws(as.character(bm$basis)))
  apply_conv <- active & (basis %in% c("reported", "landings", "meat", "tail"))
  val[apply_conv] <- val[apply_conv] * cf[apply_conv]
  val
}

.probs <- c(p05 = 0.05, p25 = 0.25, p50 = 0.50, p75 = 0.75, p95 = 0.95)

.q <- function(x, probs = .probs) {
  x <- x[is.finite(x)]
  if (!length(x)) return(setNames(rep(NA_real_, length(probs) + 1), c("mean", names(probs))))
  c(mean = mean(x), setNames(stats::quantile(x, probs, names = FALSE), names(probs)))
}

#' Extract a metric array for the draws in use (prior or SIR-resampled)
#' @param res `ttm_results`
#' @param metric one of B, K, K0, P, P0, MMSY, MMSY0, C, F, Cg, P1, Q, Eff
#' @param scenario scenario name
#' @export
get_metric <- function(res, metric, scenario = "Baseline") {
  if (is.null(res$results[[scenario]])) {
    stop("Scenario '", scenario, "' not found in simulation results. Run run_ttm() with scenario '", scenario, "'.")
  }
  a <- res$results[[scenario]][[metric]]
  if (is.null(a)) {
    stop("Metric '", metric, "' not found in simulation results for scenario '", scenario, "'.")
  }
  rows <- if (is.null(res$row_of_draw)) res$draws else res$row_of_draw[res$draws]
  idx <- c(list(rows), rep(list(TRUE), length(dim(a)) - 1))
  do.call(`[`, c(list(a), idx, list(drop = FALSE)))
}

.ref_years <- function(res, years = NULL) {
  st <- res$proj$settings
  if (is.null(years)) {
    hist_end <- .require_setting(st, "hist_end")
    ref_yrs <- .require_setting(st, "ref_years")
    years <- seq(hist_end - ref_yrs + 1, hist_end)
  }
  as.character(years)
}

#' Time series quantiles of any group-level metric
#' @param res `ttm_results`
#' @param metric metric name (see [get_metric()]); also "BBmsy" (B / (bmsy_k K)),
#'   "U" (C/MMSY) and "EU" (C/P).
#' @param scenarios scenarios to include
#' @param groups optional subset of groups
#' @export
summarize_timeseries <- function(res, metric = "MMSY", scenarios = res$scenarios, groups = NULL) {
  if (is.null(scenarios) || !length(scenarios)) {
    stop("No scenarios supplied to summarize_timeseries(). Pass 'scenarios' or define scenarios in 'scenarios.csv'.")
  }
  out <- list()
  for (s in scenarios) {
    a <- switch(metric,
                BBmsy = get_metric(res, "B", s) / get_metric(res, "BMSY", s),
                U = get_metric(res, "C", s) / get_metric(res, "MMSY", s),
                EU = get_metric(res, "C", s) / get_metric(res, "P", s),
                get_metric(res, metric, s))
    yrs <- dimnames(a)[[2]]; gr <- dimnames(a)[[3]]
    if (!is.null(groups)) gr <- intersect(gr, groups)
    for (gi in gr) for (y in yrs) {
      qq <- .q(a[, y, gi])
      out[[length(out) + 1]] <- data.frame(scenario = s, year = as.integer(y), group = gi,
                                           metric = metric, t(qq), check.names = FALSE)
    }
  }
  do.call(rbind, out)
}

#' Group-level reference points (the core TTM deliverable)
#'
#' Computed over the reference years (default: last `ref_years` of the
#' historical period) and averaged within each draw before taking quantiles.
#'
#' * `MMSY_*`: prevailing-conditions MMSY quantiles (t WW/yr), includes
#'   trophic feedback of current fishing on prey pools.
#' * `MMSY0_p50`: MMSY with no fishing feedback (ecosystem potential).
#' * `OFL_proxy_t`: median MMSY (50% probability of overfishing, SEDAR103-DW-20).
#' * `target_t`: MMSY at percentile `settings$pstar` (e.g., 40%).
#' * `P_overfishing`: share of draws where catch > MMSY.
#' * `P_overfished`: share of draws with B/BMSY < `settings$bbmsy_overfished`.
#' * `landings_shortfall`: median (over draws) of the largest annual share of
#'   historical landings the simulated stock could not support (0 = feasible).
#' * `EU`: energy utilization ratio = catch / production.
#' @param res `ttm_results`
#' @param scenario scenario
#' @param years reference years (default last `ref_years` of history)
#' @export
reference_points <- function(res, scenario = "Baseline", years = NULL, basis = c("model", "reported")) {
  basis <- match.arg(basis)
  proj <- res$proj; g <- proj$groups; st <- proj$settings
  pstar <- .require_setting(st, "pstar")
  bbmsy_thr <- .require_setting(st, "bbmsy_overfished")
  .require_cols(g, c("group", "fmp_complex", "guild", "group_type", "trap_relevant", "harvest_allowed", "data_tier"),
                "groups.csv")
  yy <- .ref_years(res, years)
  m <- function(metric) apply(get_metric(res, metric, scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  MMSY <- m("MMSY"); MMSY0 <- m("MMSY0"); K <- m("K"); K0 <- m("K0")
  BMSY <- m("BMSY"); B <- m("B"); C <- m("C"); P <- m("P")
  TL <- res$TL[res$draws, , drop = FALSE]
  if (is.null(res$catch_shortfall)) {
    message("No 'catch_shortfall' data found in results; setting landings_shortfall to NA.")
  }
  rows <- lapply(g$group, function(gi) {
    mm <- .q(MMSY[, gi])
    data.frame(
      scenario = scenario, group = gi, fmp_complex = g[gi, "fmp_complex"],
      guild = g[gi, "guild"],
      group_type = g[gi, "group_type"], trap_relevant = g[gi, "trap_relevant"],
      harvest_allowed = g[gi, "harvest_allowed"], data_tier = g[gi, "data_tier"],
      TL = stats::median(TL[, gi]),
      B0_t = stats::median(K0[, gi]), K_t = stats::median(K[, gi]),
      B_t = stats::median(B[, gi]), B_over_BMSY = stats::median(B[, gi] / BMSY[, gi]),
      MMSY_mean_t = mm[["mean"]], MMSY_p05_t = mm[["p05"]], MMSY_p25_t = mm[["p25"]],
      MMSY_p50_t = mm[["p50"]], MMSY_p75_t = mm[["p75"]], MMSY_p95_t = mm[["p95"]],
      MMSY_cv = stats::sd(MMSY[, gi]) / mean(MMSY[, gi]),
      MMSY0_p50_t = stats::median(MMSY0[, gi]),
      OFL_proxy_t = mm[["p50"]],
      target_t = unname(stats::quantile(MMSY[, gi], pstar)),
      production_p50_t = stats::median(P[, gi]),
      catch_t = stats::median(C[, gi]),
      EU = stats::median(C[, gi] / P[, gi]),
      U_catch_over_MMSY = stats::median(C[, gi] / MMSY[, gi]),
      P_overfishing = mean(C[, gi] > MMSY[, gi]),
      P_overfished = mean(B[, gi] / BMSY[, gi] < bbmsy_thr),
      landings_shortfall = if (is.null(res$catch_shortfall)) NA_real_ else
        round(stats::median(res$catch_shortfall[res$draws, gi]), 4),
      stringsAsFactors = FALSE)
  })
  rp <- do.call(rbind, rows)
  calibrated <- if (is.null(res$sir)) rep(TRUE, nrow(rp)) else rp$group %in% focus_groups(res$proj)
  rp$calibrated <- calibrated
  rp$status <- with(rp, ifelse(!harvest_allowed, "Prohibited",
                               ifelse(!calibrated, "Outside focus (uncalibrated)",
                                      ifelse(B_over_BMSY < bbmsy_thr, "Overfished",
                                             ifelse(catch_t > OFL_proxy_t, "Overfishing",
                                                    ifelse(catch_t > target_t, "Caution", "Below target"))))))
  lb <- grep("_t$", names(rp), value = TRUE)
  for (nm in lb) rp[[sub("_t$", "_lb", nm)]] <- t_to_lb(rp[[nm]])
  rp$basis <- basis
  if (basis == "reported" && "landings_conversion" %in% names(g)) {
    cf <- as.numeric(g$landings_conversion[match(rp$group, g$group)])
    ok <- !is.na(cf) & is.finite(cf) & cf > 0
    for (nm in grep("_(t|lb)$", names(rp), value = TRUE)) {
      rp[[nm]][ok] <- rp[[nm]][ok] / cf[ok]
    }
  }
  rp
}

#' Aggregate MMSY to guilds (or any grouping column of groups.csv)
#'
#' Sums draw-level MMSY across member groups before taking quantiles, so
#' guild uncertainty correctly reflects covariance among groups.
#' @param res `ttm_results`
#' @param by grouping column in groups.csv (e.g., "guild", "fmp_complex", "group_type")
#' @param scenario scenario
#' @param years reference years
#' @param fmp_only only aggregate FMP groups
#' @export
aggregate_mmsy <- function(res, by = "guild", scenario = "Baseline", years = NULL, fmp_only = TRUE) {
  g <- res$proj$groups
  if (!by %in% names(g)) {
    stop("Column '", by, "' not found in 'groups.csv'. Add column '", by, "' to 'groups.csv' or choose another grouping column.")
  }
  pstar <- .require_setting(res$proj$settings, "pstar")
  yy <- .ref_years(res, years)
  MMSY <- apply(get_metric(res, "MMSY", scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  C <- apply(get_metric(res, "C", scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  keep <- if (fmp_only) g$group_type == "fmp" else rep(TRUE, nrow(g))
  lv <- unique(g[[by]][keep])
  do.call(rbind, lapply(lv, function(l) {
    gi <- g$group[keep & g[[by]] == l]
    tot <- rowSums(MMSY[, gi, drop = FALSE]); ct <- rowSums(C[, gi, drop = FALSE])
    qq <- .q(tot)
    data.frame(scenario = scenario, level = by, name = l, n_groups = length(gi),
               MMSY_p05_t = qq[["p05"]], MMSY_p50_t = qq[["p50"]], MMSY_p95_t = qq[["p95"]],
               target_t = unname(stats::quantile(tot, pstar)),
               catch_t = stats::median(ct), P_overfishing = mean(ct > tot),
               MMSY_p50_lb = t_to_lb(qq[["p50"]]), catch_lb = t_to_lb(stats::median(ct)))
  }))
}

#' Gear-specific MMSY, targeting matrix, effort ceilings and choke groups
#'
#' Two allocation rules:
#' * `catch_share` (default): MMSY_g,i = MMSY_i * C_g,i / sum_g C_g,i
#'   (each group's MMSY is split among gears by their share of its catch).
#' * `slide`: MMSY_g,i = MMSY_i * W_g,i * E_g / sum(E), W_g,i = C_g,i / sum_i C_g,i
#'   (SEDAR 103 presentation, slide 11).
#'
#' For each gear the effort multiplier that would bring catch of every group to
#' its gear-specific MMSY is m_g = min_i (MMSY_g,i / C_g,i) (catch assumed
#' proportional to effort). The minimizing group is the choke group. Effort
#' ceiling = m_g * reference effort. Computed draw by draw.
#' @param res `ttm_results`
#' @param scenario scenario
#' @param years reference years
#' @param method allocation rule
#' @param stat which MMSY quantity to allocate: "MMSY" (prevailing) or "MMSY0"
#' @param focus_only if TRUE (default) and the run used SIR, only SIR-calibrated focus groups
#'   (see `sir_feasibility_groups`) can be choke groups; uncalibrated groups are excluded
#' @export
gear_allocation <- function(res, scenario = "Baseline", years = NULL,
                            method = res$proj$settings$gear_alloc_method, stat = "MMSY",
                            focus_only = TRUE) {
  proj <- res$proj; g <- proj$groups; gears <- proj$gear_names
  if (is.null(method) || !nzchar(as.character(method)) || is.na(method)) {
    stop("Missing 'gear_alloc_method' in 'settings.csv' and gear_allocation(). Add 'gear_alloc_method' ('catch_share' or 'slide') to 'settings.csv'.")
  }
  pstar <- .require_setting(proj$settings, "pstar")
  # choke candidates: SIR-calibrated (focus) groups only, unless focus_only = FALSE
  cand <- if (focus_only && !is.null(res$sir)) g$group %in% focus_groups(proj) else rep(TRUE, nrow(g))
  if (!length(gears)) stop("No gears defined in 'gears.csv' or 'landings.csv'. Add gear definitions to 'gears.csv'.")
  yy <- .ref_years(res, years)
  MMSY <- apply(get_metric(res, stat, scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  Cg <- apply(get_metric(res, "Cg", scenario)[, yy, , , drop = FALSE], c(1, 3, 4), mean)
  Eff <- apply(get_metric(res, "Eff", scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  nd <- dim(Cg)[1]; ng <- nrow(g); nge <- length(gears)
  alloc <- array(0, c(nd, nge, ng), dimnames = list(NULL, gears, g$group))
  for (d in seq_len(nd)) {
    cg <- Cg[d, , , drop = FALSE][1, , ]
    if (is.null(dim(cg))) cg <- matrix(cg, nge, ng, dimnames = list(gears, g$group))
    a <- if (method == "slide") {
      W <- cg / pmax(rowSums(cg), 1e-12)
      sweep(W, 1, Eff[d, ] / sum(Eff[d, ]), "*")
    } else if (method == "catch_share") {
      sweep(cg, 2, pmax(colSums(cg), 1e-12), "/")
    } else {
      stop("Unknown 'gear_alloc_method' ('", method, "'). Set 'gear_alloc_method' in 'settings.csv' to 'catch_share' or 'slide'.")
    }
    alloc[d, , ] <- sweep(a, 2, MMSY[d, ], "*")
  }
  targeting <- do.call(rbind, lapply(gears, function(ge) {
    cg <- apply(Cg[, ge, , drop = FALSE], 3, stats::median)
    tot_g <- apply(Cg[, , , drop = FALSE], c(2, 3), stats::median)
    data.frame(gear = ge, group = g$group, catch_t = cg,
               composition_W = cg / max(sum(cg), 1e-12),
               share_of_group_catch = cg / pmax(colSums(tot_g), 1e-12))
  }))
  gear_mmsy <- do.call(rbind, lapply(gears, function(ge) do.call(rbind, lapply(g$group, function(gi) {
    qq <- .q(alloc[, ge, gi]); cc <- stats::median(Cg[, ge, gi])
    data.frame(gear = ge, group = gi, MMSY_gear_p05_t = qq[["p05"]], MMSY_gear_p50_t = qq[["p50"]],
               MMSY_gear_p95_t = qq[["p95"]],
               MMSY_gear_target_t = unname(stats::quantile(alloc[, ge, gi], pstar)),
               catch_t = cc, ratio_MMSY_to_catch = ifelse(cc > 0, qq[["p50"]] / cc, NA_real_),
               MMSY_gear_p50_lb = t_to_lb(qq[["p50"]]), catch_lb = t_to_lb(cc))
  }))))
  gear_mmsy <- gear_mmsy[gear_mmsy$catch_t > 0 | gear_mmsy$MMSY_gear_p50_t > 0, ]
  ceil <- do.call(rbind, lapply(gears, function(ge) {
    m <- numeric(nd); choke <- character(nd)
    for (d in seq_len(nd)) {
      cc <- Cg[d, ge, ]; ok <- cc > 1e-9 & g$harvest_allowed & cand
      if (!any(ok)) { m[d] <- NA_real_; choke[d] <- NA_character_; next }
      rr <- alloc[d, ge, ok] / cc[ok]
      m[d] <- min(rr); choke[d] <- g$group[ok][which.min(rr)]
    }
    tab <- sort(table(choke), decreasing = TRUE)
    mq <- .q(m)
    data.frame(gear = ge, effort_ref = stats::median(Eff[, ge]),
               effort_multiplier_p05 = mq[["p05"]], effort_multiplier_p50 = mq[["p50"]],
               effort_multiplier_p95 = mq[["p95"]],
               effort_multiplier_target = unname(stats::quantile(m, pstar, na.rm = TRUE)),
               effort_ceiling_p50 = mq[["p50"]] * stats::median(Eff[, ge]),
               effort_ceiling_target = unname(stats::quantile(m, pstar, na.rm = TRUE)) *
                 stats::median(Eff[, ge]),
               choke_group = if (length(tab)) names(tab)[1] else NA_character_,
               P_choke = if (length(tab)) as.numeric(tab[1]) / nd else NA_real_,
               choke_alternatives = paste(sprintf("%s (%.0f%%)", names(tab), 100 * tab / nd), collapse = "; "))
  }))
  list(targeting = targeting, gear_mmsy = gear_mmsy, effort_ceilings = ceil, draws = alloc,
       method = method)
}

#' Ecosystem indicators through time (SEDAR103-DW-20 triggers)
#'
#' Total catch, mean trophic level of the catch, pelagic:demersal catch ratio,
#' total FMP MMSY, aggregate catch/MMSY, benthic and pelagic primary production.
#' @param res `ttm_results`
#' @param scenarios scenarios
#' @export
ecosystem_indicators <- function(res, scenarios = res$scenarios) {
  if (is.null(scenarios) || !length(scenarios)) {
    stop("No scenarios supplied to ecosystem_indicators(). Pass 'scenarios' or define scenarios in 'scenarios.csv'.")
  }
  g <- res$proj$groups; fmp <- g$group_type == "fmp"; h <- res$proj$habitats
  .require_cols(h, "type", "habitats.csv")
  TL <- res$TL[res$draws, , drop = FALSE]; bf <- res$bfrac[res$draws, , drop = FALSE]
  out <- list()
  for (s in scenarios) {
    C <- get_metric(res, "C", s); MM <- get_metric(res, "MMSY", s); P1 <- get_metric(res, "P1", s)
    B <- get_metric(res, "B", s)
    yrs <- dimnames(C)[[2]]
    for (y in yrs) {
      c_ <- C[, y, fmp, drop = FALSE][, 1, ]; c_ <- matrix(c_, nrow = dim(C)[1])
      tl <- TL[, fmp, drop = FALSE]; b <- bf[, fmp, drop = FALSE]
      tot <- rowSums(c_)
      ind <- list(
        total_catch_t = tot,
        mean_TL_catch = rowSums(c_ * tl) / pmax(tot, 1e-12),
        pelagic_demersal_ratio = rowSums(c_ * (1 - b)) / pmax(rowSums(c_ * b), 1e-12),
        total_MMSY_t = rowSums(matrix(MM[, y, fmp, drop = FALSE], nrow = dim(C)[1])),
        catch_over_MMSY = tot / rowSums(matrix(MM[, y, fmp, drop = FALSE], nrow = dim(C)[1])),
        fmp_biomass_t = rowSums(matrix(B[, y, fmp, drop = FALSE], nrow = dim(C)[1])),
        benthic_P1_t = rowSums(matrix(P1[, y, h$type == "benthic", drop = FALSE], nrow = dim(C)[1])),
        pelagic_P1_t = rowSums(matrix(P1[, y, h$type == "pelagic", drop = FALSE], nrow = dim(C)[1])))
      for (nm in names(ind)) {
        qq <- .q(ind[[nm]])
        out[[length(out) + 1]] <- data.frame(scenario = s, year = as.integer(y), indicator = nm,
                                             t(qq), check.names = FALSE)
      }
    }
  }
  do.call(rbind, out)
}

#' Compare TTM reference points with management benchmarks (OFL/ABC/ACL)
#' @param res `ttm_results`
#' @param scenario scenario
#' @export
benchmark_comparison <- function(res, scenario = "Baseline") {
  bm <- res$proj$benchmarks
  if (is.null(bm)) {
    message("No 'benchmarks.csv' data found; skipping benchmark comparison.")
    return(NULL)
  }
  .require_cols(bm, c("group", "value_lb", "basis"), "benchmarks.csv")
  if (any(is.na(bm$basis) | trimws(as.character(bm$basis)) == "")) {
    stop("Missing 'basis' in 'benchmarks.csv'. Set 'basis' to 'reported' or 'model' in 'benchmarks.csv'.")
  }
  rp <- reference_points(res, scenario, basis = "model")
  bm <- merge(bm, rp[, c("group", "MMSY_p05_lb", "MMSY_p50_lb", "MMSY_p95_lb", "target_lb", "catch_lb")],
              by = "group", all.x = TRUE)
  bm$basis <- tolower(trimws(as.character(bm$basis)))
  bm$value_model_lb <- .benchmark_model_lb(bm, res$proj$groups)
  bm$ratio_MMSYp50_to_benchmark <- bm$MMSY_p50_lb / bm$value_model_lb
  bm
}

#' Write all tables needed by a stochastic production frontier (SPF) analysis
#'
#' Files written to `dir`:
#' * `spf_group_reference_points.csv` - group MMSY quantiles, OFL proxy, target,
#'   B/BMSY, EU, status (t and lb) for `scenario` over the reference years
#'   (the last `ref_years` historical years)
#' * `spf_scenario_reference_points.csv` - the same for every scenario over the
#'   final three projection years (scenarios diverge only after `hist_end`)
#' * `spf_guild_mmsy.csv` - guild and FMP-complex aggregates
#' * `spf_gear_targeting_matrix.csv` - catch composition W_g,i and catch shares
#' * `spf_gear_mmsy.csv` - gear x group MMSY allocation
#' * `spf_gear_effort_ceilings.csv` - effort multipliers / ceilings + choke groups
#' * `spf_mmsy_draws.csv` - draw-level group MMSY (full distribution)
#' * `spf_mmsy_timeseries.csv` - MMSY quantiles by scenario and year
#' * `ecosystem_indicators.csv`, `benchmark_comparison.csv`, `sir_diagnostics.csv`
#' @param res `ttm_results`
#' @param dir output directory
#' @param scenario scenario for reference-point tables
#' @export
write_spf_inputs <- function(res, dir, scenario = "Baseline") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  w <- function(x, f) if (!is.null(x)) utils::write.csv(x, file.path(dir, f), row.names = FALSE)
  ry <- .ref_years(res)
  rp <- reference_points(res, scenario)
  w(cbind(years = paste(range(ry), collapse = "-"), rp), "spf_group_reference_points.csv")
  st <- res$proj$settings
  hist_end <- .require_setting(st, "hist_end")
  proj_end <- .require_setting(st, "proj_end")
  if (proj_end > hist_end) {
    py <- seq(max(hist_end + 1, proj_end - 2), proj_end)
    rs <- do.call(rbind, lapply(res$scenarios, function(s) reference_points(res, s, py)))
    w(cbind(years = paste(range(py), collapse = "-"), rs), "spf_scenario_reference_points.csv")
  } else {
    message("No projection years beyond 'hist_end' (", hist_end, "); skipping 'spf_scenario_reference_points.csv'.")
  }
  gl <- rbind(aggregate_mmsy(res, "guild", scenario), aggregate_mmsy(res, "fmp_complex", scenario))
  w(gl, "spf_guild_mmsy.csv")
  if (length(res$proj$gear_names)) {
    ga <- gear_allocation(res, scenario)
    w(ga$targeting, "spf_gear_targeting_matrix.csv")
    w(ga$gear_mmsy, "spf_gear_mmsy.csv")
    w(ga$effort_ceilings, "spf_gear_effort_ceilings.csv")
  } else {
    message("No gear definitions found; skipping gear SPF output tables.")
  }
  yy <- .ref_years(res)
  MM <- apply(get_metric(res, "MMSY", scenario)[, yy, , drop = FALSE], c(1, 3), mean)
  w(data.frame(draw = res$draws, MM, check.names = FALSE), "spf_mmsy_draws.csv")
  w(summarize_timeseries(res, "MMSY"), "spf_mmsy_timeseries.csv")
  w(ecosystem_indicators(res), "ecosystem_indicators.csv")
  w(benchmark_comparison(res, scenario), "benchmark_comparison.csv")
  if (!is.null(res$sir)) {
    # per-draw likelihood components, only for draws with non-negligible weight
    keep <- which(res$sir$weights > 1e-6 * max(res$sir$weights))
    d <- data.frame(draw = keep, weight = res$sir$weights[keep], res$sir$nll[keep, , drop = FALSE])
    w(d[order(-d$weight), ], "sir_diagnostics.csv")
  } else {
    message("No SIR results found; skipping 'sir_diagnostics.csv'.")
  }
  invisible(list.files(dir, full.names = TRUE))
}

#' Ecological and fishery process diagnostics
#'
#' Medians across retained draws of the processes added for ecological
#' realism: fishable (non-MPA) fraction, nursery-habitat index, ghost-fishing
#' removals (lb, summed over the historical period and over the projection), and
#' coral habitat quality at the end of the projection in each scenario.
#' @param res `ttm_results`
#' @param groups groups to report (default: focus groups)
#' @export
process_diagnostics <- function(res, groups = intersect(focus_groups(res$proj), res$proj$groups$group)) {
  st <- res$proj$settings
  hist_end <- .require_setting(st, "hist_end")
  proj_end <- .require_setting(st, "proj_end")
  yrs <- as.character(res$proj$years)
  hy <- yrs[as.numeric(yrs) <= hist_end]
  med <- function(a, yy, f = mean) apply(a[, yy, groups, drop = FALSE], 3, function(z) stats::median(apply(z, 1, f)))
  out <- data.frame(group = groups,
                    fishable_fraction = med(get_metric(res, "fopen"), as.character(hist_end)),
                    nursery_index_hist_end = med(get_metric(res, "nursery"), as.character(hist_end)),
                    nursery_index_proj_end = med(get_metric(res, "nursery"), as.character(proj_end)),
                    ghost_removals_hist_lb = t_to_lb(med(get_metric(res, "ghost"), hy, sum)),
                    landings_hist_lb = t_to_lb(med(get_metric(res, "C"), hy, sum)), row.names = NULL)
  out$ghost_share_of_catch <- out$ghost_removals_hist_lb / pmax(out$landings_hist_lb, 1e-9)
  cq <- vapply(res$scenarios, function(s) {
    Q <- res$results[[s]]$Q
    if (is.null(Q) || !"coral_reef" %in% dimnames(Q)[[3]]) return(NA_real_)
    rows <- if (is.null(res$row_of_draw)) res$draws else res$row_of_draw[res$draws]
    stats::median(Q[rows, as.character(proj_end), "coral_reef"])
  }, numeric(1))
  attr(out, "coral_quality_proj_end") <- cq
  out
}
