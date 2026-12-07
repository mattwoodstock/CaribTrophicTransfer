# ==============================================================================
# Project input files: reading, defaults and validation
# ==============================================================================
# A project is a directory containing CSV files (see docs/input_dictionary.md):
#   settings.csv            key,value[,notes]               REQUIRED
#   habitats.csv            one row per habitat              REQUIRED
#   groups.csv              one row per functional group     REQUIRED
#   diet.csv                group x energy-pool fractions    REQUIRED
#   habitat_preference.csv  group x benthic habitat affinity REQUIRED
#   gears.csv               gear list                        optional
#   landings.csv            year,gear,group,landings_lb      optional
#   effort.csv              year,gear,effort                 optional
#   env_covariates.csv      year,variable,value              optional
#   env_response.csv        group,variable,type,...          optional
#   disturbances.csv        year,event,...                   optional
#   indices.csv             year,index,group,value,cv        optional (SIR)
#   benchmarks.csv          group,metric,value_lb,...        optional
#   scenarios.csv           scenario,driver,target,...       optional
# ==============================================================================

#' Energy pool names used by the diet matrix
#'
#' B_ = benthic pathway, P_ = pelagic pathway, TL1-TL4 = trophic level of the
#' prey pool (TL1 = primary producers + detritus).
#' @export
ttm_pools <- function() c(paste0("B_TL", 1:4), paste0("P_TL", 1:4))

#' Default model settings
#'
#' Every setting can be overridden in `settings.csv`.
#' @export
ttm_default_settings <- function() {
  list(
    project_name          = "TTM project",
    hist_start            = 2000,
    hist_end              = 2024,
    proj_end              = 2045,
    ref_years             = 3,      # years at end of history used for reference points
    substeps              = 12,     # sub-annual integration steps for biomass dynamics
    c_to_ww               = 9,      # g WW per g C (Pauly & Christensen 1995)
    c_to_ww_cv            = 0.1,
    n_draws               = 500,
    seed                  = 1,
    diet_concentration    = 50,     # Dirichlet concentration (0 = no diet uncertainty)
    catch_expansion       = 1.0,    # multiplier on reported landings (under-reporting)
    catch_expansion_cv    = 0.0,
    fishing_feedback      = TRUE,   # remove last-year catch from TL pools
    pstar                 = 0.40,   # percentile of MMSY used as target (paper: 40%)
    gear_alloc_method     = "catch_share",  # or "slide" (SEDAR103 slide 11)
    q_years               = 3,      # years used to estimate catchability
    eu_safe               = 0.60,   # energy-utilization thresholds
    eu_caution            = 0.90,
    coral_growth          = 0.10,   # intrinsic coral cover growth (yr^-1)
    coral_max_cover       = 0.30,   # carrying capacity of coral cover (proportion)
    bleach_dhw_threshold  = 4,      # DHW (deg C-weeks) above which mortality begins
    bleach_mort_per_dhw   = 0.03,   # proportional cover loss per DHW above threshold
    bleach_mort_cv        = 0.3,
    sir_resample          = 0,      # 0 = no SIR; otherwise number of resamples
    sir_adaptive_rounds   = 0,      # adaptive importance-sampling rounds (proposal refit on partition priors)
    sir_feasibility_groups = "all", # groups constraining calibration: all, trap, or a ;-separated list
    cores                 = 1,      # parallel cores for Stage-1 draws (Unix; mclapply)
    sir_catch_feasibility = TRUE,   # SRA-style penalty when landings exceed what the stock supports
    catch_feasibility_cv  = 0.1,
    bbmsy_overfished      = 0.5,    # B/BMSY below which a group is flagged Overfished
    index_min_cv          = 0.2,
    landings_cv           = 0,      # default observation CV of each landings record
    effort_cv             = 0,      # default observation CV of each effort record
    pref_cv               = 0,      # CV on habitat preferences
    coral_growth_cv       = 0,
    disturbance_loss_cv   = 0,      # CV of a common multiplier on disturbance loss magnitudes
    holdout_from_year     = NA,     # index observations from this year onward are held out (validation)
    ryther_low            = 1,      # Ryther index thresholds (t km-2 yr-1): practical limit ~1, extreme 3 (Link & Watson 2019)
    ryther_high           = 3,
    fogarty_low           = 0.22,   # Fogarty ratio thresholds (per mil; Link & Watson 2019)
    fogarty_high          = 0.92,
    use_acquired          = TRUE,   # merge API-acquired data (data/acquired/) where user left blanks
    domain_lon_min        = NA,     # domain bounding box used by data acquisition
    domain_lon_max        = NA,
    domain_lat_min        = NA,
    domain_lat_max        = NA,
    effort_creep          = 0,      # annual catchability increase applied to fishery-dependent (CPUE) indices
    effort_response       = 0,      # elasticity of projected effort to catch rate (0 = effort set by scenario only)
    ghost_efficiency      = 0,      # catch rate of a lost (ghost) trap relative to an active trap
    ghost_efficiency_cv   = 0.5,
    ghost_half_life       = 1.5,    # years for half of lost traps to stop fishing
    ghost_gears           = NA,     # ;-separated trap gears that ghost-fish when lost
    ghost_background_loss = 0,      # annual fraction of traps lost outside storms (chronic ghost fishing)
    herbivore_groups      = NA,     # ;-separated grazers whose biomass controls coral recovery
    herbivory_elasticity  = 0,      # gamma in coral growth x (grazing / reference)^gamma (projections)
    herbivory_elasticity_cv = 0.5,
    psis                  = TRUE    # Pareto-smoothed importance weights (Vehtari et al. 2024)
  )
}

.as_setting <- function(x) {
  if (is.na(x) || x == "") return(NA)
  if (toupper(x) %in% c("TRUE", "FALSE")) return(as.logical(toupper(x)))
  n <- suppressWarnings(as.numeric(x))
  if (!is.na(n)) return(n)
  x
}

.read_csv <- function(path, required = TRUE, label = basename(path)) {
  if (!file.exists(path)) {
    if (required) {
      stop("Required input file not found: '", path,
           "'. Add '", label, "' to your project data directory.")
    }
    message("No '", label, "' file found at '", path, "'; skipping optional data.")
    return(NULL)
  }
  df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                        comment.char = "#", strip.white = TRUE, na.strings = c("NA", ""))
  names(df) <- trimws(names(df))
  df
}

#' @export
.require_cols <- function(df, cols, file_name, context = NULL) {
  miss <- setdiff(cols, names(df))
  if (length(miss)) {
    ctx <- if (is.null(context)) "" else paste0(" (", context, ")")
    stop("Missing required column(s) in '", file_name, "'", ctx, ": ",
         paste(miss, collapse = ", "),
         ". Add these columns to '", file_name, "'.")
  }
}

.require_setting <- function(st, key, reason = NULL) {
  if (is.null(st[[key]]) || (length(st[[key]]) == 1 && is.na(st[[key]]))) {
    why <- if (is.null(reason)) "" else paste0(" (", reason, ")")
    stop("Missing required setting '", key, "' in 'settings.csv'", why,
         ". Add a row with key='", key, "' and an explicit value to 'settings.csv'.")
  }
  st[[key]]
}

#' Read a TTM project directory
#'
#' @param dir directory containing the project CSV files, or a project directory
#'   whose `data_dir` sub-directory contains them.
#' @param data_dir sub-directory used when `dir` is a project directory: `"data"`
#'   (documented values only; blanks where no source exists) or `"data_assumed"`
#'   (complete set including expert-judgement values, reconstructed series and
#'   placeholder CVs). Default: the `TTM_DATA_DIR` environment variable, else `"data"`.
#' @param use_acquired merge API-acquired data from `data/acquired/`
#'   ([acquire_project_data()]) where the user left blanks. Default:
#'   `settings$use_acquired` (TRUE). User-entered values always take precedence.
#' @param validate validate and complete the project (FALSE returns raw tables).
#' @return a `ttm_project` list.
#' @export
read_ttm_project <- function(dir, use_acquired = NULL, validate = TRUE,
                             data_dir = Sys.getenv("TTM_DATA_DIR", "data")) {
  if (dir.exists(file.path(dir, data_dir)) && !file.exists(file.path(dir, "settings.csv")))
    dir <- file.path(dir, data_dir)
  f <- function(x, req = FALSE) .read_csv(file.path(dir, x), required = req, label = x)
  
  s_df <- f("settings.csv", TRUE)
  .require_cols(s_df, c("key", "value"), "settings.csv")
  st <- list()
  for (i in seq_len(nrow(s_df))) {
    k <- trimws(as.character(s_df$key[i]))
    if (is.na(k) || k == "") {
      stop("Blank setting 'key' in 'settings.csv' on row ", i,
           ". Provide a valid setting name in the 'key' column of 'settings.csv'.")
    }
    st[[k]] <- .as_setting(as.character(s_df$value[i]))
  }
  
  proj <- list(
    dir = normalizePath(dir, mustWork = FALSE),
    settings = st,
    habitats = f("habitats.csv", TRUE),
    groups = f("groups.csv", TRUE),
    diet = f("diet.csv", TRUE),
    habitat_preference = f("habitat_preference.csv", TRUE),
    gears = f("gears.csv"),
    landings = f("landings.csv"),
    effort = f("effort.csv"),
    env_covariates = f("env_covariates.csv"),
    env_response = f("env_response.csv"),
    disturbances = f("disturbances.csv"),
    indices = f("indices.csv"),
    benchmarks = f("benchmarks.csv"),
    scenarios = f("scenarios.csv"),
    life_history_draws = f("life_history_draws.csv")
  )
  class(proj) <- "ttm_project"
  if (is.null(use_acquired)) {
    .require_setting(st, "use_acquired", "controls whether data/acquired/ is merged")
    use_acquired <- isTRUE(as.logical(st$use_acquired))
  }
  adir <- file.path(dir, "acquired")
  if (use_acquired) {
    if (dir.exists(adir)) {
      proj <- .merge_acquired(proj, adir)
    } else {
      message("No 'acquired' directory found at '", adir, "'; skipping acquired data merge.")
    }
  }
  if (validate) validate_ttm_project(proj) else proj
}

#' Validate and complete a TTM project
#'
#' Fills optional columns with defaults, drops excluded groups, checks diet
#' rows sum to one, and aligns habitat-preference and diet tables with groups.
#' @param proj a `ttm_project` (list) as returned by [read_ttm_project()] or
#'   assembled manually.
#' @export
validate_ttm_project <- function(proj) {
  proj <- .apply_process_switches(proj)   # optional processes (R/processes.R)
  st <- proj$settings
  for (req_k in c("hist_start", "hist_end", "proj_end", "ref_years", "substeps",
                  "c_to_ww", "c_to_ww_cv", "n_draws", "seed", "pstar", "q_years",
                  "bbmsy_overfished")) {
    .require_setting(st, req_k)
  }
  
  # ---- habitats -------------------------------------------------------------
  h <- proj$habitats
  .require_cols(h, c("habitat", "type", "area_km2", "area_cv", "npp_value", "npp_unit",
                     "npp_cv", "food_web_fraction", "food_web_fraction_cv",
                     "tte", "tte_cv", "quality_model", "quality_ref",
                     "init_quality", "p1_quality_elasticity", "closed_fraction"),
                "habitats.csv")
  if (!nrow(h)) {
    stop("'habitats.csv' has no rows. Add at least one habitat row to 'habitats.csv'.")
  }
  if (!all(h$type %in% c("benthic", "pelagic"))) {
    stop("habitats$type must be 'benthic' or 'pelagic' in 'habitats.csv'. Update invalid 'type' values in 'habitats.csv'.")
  }
  if (sum(h$type == "pelagic") > 1) {
    stop("Only one pelagic habitat row is supported in 'habitats.csv'. Remove extra 'pelagic' rows from 'habitats.csv'.")
  }
  for (cc in c("area_km2", "area_cv", "npp_value", "npp_unit", "npp_cv",
               "food_web_fraction", "food_web_fraction_cv", "tte", "tte_cv",
               "quality_ref", "init_quality", "p1_quality_elasticity", "closed_fraction")) {
    bad <- is.na(h[[cc]]) | (if (is.character(h[[cc]])) trimws(h[[cc]]) == "" else FALSE)
    if (any(bad)) {
      stop("Missing '", cc, "' in 'habitats.csv' for habitat(s): ",
           paste(h$habitat[bad], collapse = ", "),
           ". Add '", cc, "' values in 'habitats.csv' or run acquire_project_data().")
    }
  }
  for (j in seq_len(nrow(h))) {
    qm <- h$quality_model[j]
    if (qm %in% c("coral", "covariate")) {
      if (!"quality_covariate" %in% names(h) || is.na(h$quality_covariate[j]) || trimws(h$quality_covariate[j]) == "") {
        stop("Missing 'quality_covariate' in 'habitats.csv' for habitat '", h$habitat[j],
             "' with quality_model='", qm, "'. Add 'quality_covariate' in 'habitats.csv'.")
      }
    } else if (qm != "none") {
      stop("Unknown 'quality_model' ('", qm, "') for habitat '", h$habitat[j],
           "' in 'habitats.csv'. Use 'none', 'coral', or 'covariate'.")
    }
    if (qm == "coral") {
      for (rk in c("coral_growth", "coral_growth_cv", "coral_max_cover",
                   "bleach_dhw_threshold", "bleach_mort_per_dhw", "bleach_mort_cv",
                   "dhw_variable")) {
        .require_setting(st, rk, paste0("required because habitat '", h$habitat[j], "' has quality_model='coral'"))
      }
    }
  }
  h$npp_t_C_km2_yr <- convert_productivity(h$npp_value, h$npp_unit)
  proj$habitats <- h
  benthic <- h$habitat[h$type == "benthic"]
  
  # ---- groups ---------------------------------------------------------------
  g <- proj$groups
  .require_cols(g, c("group", "include", "group_type", "harvest_allowed", "trap_relevant",
                     "m_nat", "m_nat_cv", "x_msy", "x_msy_cv", "bmsy_k",
                     "partition_method", "partition_value", "partition_cv",
                     "init_depletion", "init_depletion_cv", "refuge_dependence",
                     "immigration_t", "process_sd"),
                "groups.csv")
  if (!nrow(g)) {
    stop("'groups.csv' has no rows. Add at least one group row to 'groups.csv'.")
  }
  if (any(is.na(g$include))) {
    stop("Missing 'include' flag in 'groups.csv' for group(s): ",
         paste(g$group[is.na(g$include)], collapse = ", "),
         ". Set 'include' to TRUE or FALSE in 'groups.csv'.")
  }
  g <- g[as.logical(g$include) %in% TRUE, , drop = FALSE]
  if (!nrow(g)) {
    stop("No rows in 'groups.csv' have include=TRUE. Set include=TRUE for active groups in 'groups.csv'.")
  }
  for (cc in c("group_type", "harvest_allowed", "trap_relevant", "m_nat", "m_nat_cv",
               "x_msy", "x_msy_cv", "bmsy_k", "partition_method", "partition_value",
               "partition_cv", "init_depletion", "init_depletion_cv",
               "refuge_dependence", "immigration_t", "process_sd")) {
    bad <- is.na(g[[cc]]) | (if (is.character(g[[cc]])) trimws(g[[cc]]) == "" else FALSE)
    if (any(bad)) {
      stop("Missing '", cc, "' in 'groups.csv' for group(s): ",
           paste(g$group[bad], collapse = ", "),
           ". Add '", cc, "' values in 'groups.csv'.")
    }
  }
  if (any(!is.finite(g$m_nat) | g$m_nat <= 0)) {
    stop("All included groups must have positive finite 'm_nat' in 'groups.csv'. Fix non-positive/missing values for: ",
         paste(g$group[!is.finite(g$m_nat) | g$m_nat <= 0], collapse = ", "), ".")
  }
  if (any(!is.finite(g$x_msy) | g$x_msy <= 0)) {
    stop("All included groups must have positive finite 'x_msy' in 'groups.csv'. Fix non-positive/missing values for: ",
         paste(g$group[!is.finite(g$x_msy) | g$x_msy <= 0], collapse = ", "), ".")
  }
  ok_methods <- c("uniform_pb", "biomass", "catch_proportion", "landings_proportion",
                  "weight", "fixed_biomass")
  bad <- setdiff(unique(g$partition_method), ok_methods)
  if (length(bad)) {
    stop("Unknown 'partition_method' in 'groups.csv': ", paste(bad, collapse = ", "),
         ". Use one of: ", paste(ok_methods, collapse = ", "), ".")
  }
  fb <- g$partition_method == "fixed_biomass"
  if (any(fb)) {
    .require_cols(g, c("B0_fixed_t", "B0_fixed_cv"), "groups.csv", "partition_method='fixed_biomass'")
    if (any(is.na(g$B0_fixed_t[fb]) | is.na(g$B0_fixed_cv[fb]))) {
      stop("Groups with partition_method='fixed_biomass' in 'groups.csv' require 'B0_fixed_t' and 'B0_fixed_cv': ",
           paste(g$group[fb & (is.na(g$B0_fixed_t) | is.na(g$B0_fixed_cv))], collapse = ", "), ".")
    }
  }
  g$harvest_allowed <- as.logical(g$harvest_allowed)
  g$trap_relevant <- as.logical(g$trap_relevant)
  rownames(g) <- g$group
  proj$groups <- g
  
  # ---- diet -----------------------------------------------------------------
  d <- proj$diet
  pools <- ttm_pools()
  .require_cols(d, c("group", pools), "diet.csv")
  if (any(is.na(d[, pools, drop = FALSE]))) {
    stop("Missing diet pool value(s) in 'diet.csv'. Provide explicit proportions (0 if none) for all pools in 'diet.csv'.")
  }
  missing_g <- setdiff(g$group, d$group)
  if (length(missing_g)) {
    stop("'diet.csv' is missing active group(s): ", paste(missing_g, collapse = ", "),
         ". Add rows for these groups to 'diet.csv'.")
  }
  d <- d[match(g$group, d$group), , drop = FALSE]
  D <- as.matrix(d[, pools]); storage.mode(D) <- "double"; rownames(D) <- g$group
  rs <- rowSums(D)
  if (any(!is.finite(rs) | rs <= 0)) {
    stop("Diet rows must have positive sums in 'diet.csv' for group(s): ",
         paste(g$group[!is.finite(rs) | rs <= 0], collapse = ", "), ".")
  }
  if (any(abs(rs - 1) > 0.02)) {
    warning("Diet rows not summing to 1 in 'diet.csv' were normalized for: ",
            paste(g$group[abs(rs - 1) > 0.02], collapse = ", "))
  }
  proj$diet_matrix <- D / rs
  
  # ---- habitat preference ---------------------------------------------------
  hp <- proj$habitat_preference
  .require_cols(hp, c("group", benthic), "habitat_preference.csv")
  if (any(is.na(hp[, benthic, drop = FALSE]))) {
    stop("Missing habitat preference value(s) in 'habitat_preference.csv'. Provide explicit values (0 if none) for all benthic habitats in 'habitat_preference.csv'.")
  }
  missing_hp <- setdiff(g$group, hp$group)
  if (length(missing_hp)) {
    stop("'habitat_preference.csv' is missing active group(s): ", paste(missing_hp, collapse = ", "),
         ". Add rows for these groups to 'habitat_preference.csv'.")
  }
  hp <- hp[match(g$group, hp$group), , drop = FALSE]
  HP <- as.matrix(hp[, benthic, drop = FALSE]); storage.mode(HP) <- "double"; rownames(HP) <- g$group
  bdiet <- rowSums(proj$diet_matrix[, grep("^B_", pools), drop = FALSE])
  if (any(bdiet > 0 & rowSums(HP) <= 0)) {
    stop("Groups with benthic diet require positive preference on at least one benthic habitat in 'habitat_preference.csv': ",
         paste(g$group[bdiet > 0 & rowSums(HP) <= 0], collapse = ", "), ".")
  }
  proj$pref_matrix <- HP
  
  # ---- optional tables ------------------------------------------------------
  if (!is.null(proj$landings)) {
    .require_cols(proj$landings, c("year", "gear", "group", "landings_lb"), "landings.csv")
    if (any(is.na(proj$landings$landings_lb))) {
      stop("Missing 'landings_lb' values in 'landings.csv'. Supply explicit landings values (0 if none) in 'landings.csv'.")
    }
    proj$landings <- proj$landings[proj$landings$group %in% g$group, , drop = FALSE]
  }
  if (!is.null(proj$gears)) {
    .require_cols(proj$gears, "gear", "gears.csv")
    proj$gear_names <- proj$gears$gear
  } else if (!is.null(proj$landings)) {
    proj$gear_names <- sort(unique(proj$landings$gear))
  } else {
    proj$gear_names <- character(0)
  }
  
  if (!is.null(proj$env_response)) {
    er <- proj$env_response
    .require_cols(er, c("group", "variable", "type", "target", "sensitivity_cv"), "env_response.csv")
    er <- er[er$group %in% g$group | er$group == "all", , drop = FALSE]
    for (j in seq_len(nrow(er))) {
      tp <- er$type[j]
      if (tp %in% c("linear", "loglinear", "threshold") && is.na(er$sensitivity[j])) {
        stop("Missing 'sensitivity' in 'env_response.csv' for row ", j,
             " (group='", er$group[j], "', variable='", er$variable[j], "', type='", tp,
             "'). Add 'sensitivity' in 'env_response.csv'.")
      }
      if (tp == "threshold" && is.na(er$threshold[j])) {
        stop("Missing 'threshold' in 'env_response.csv' for row ", j,
             " (type='threshold'). Add 'threshold' in 'env_response.csv'.")
      }
      if (tp == "thermal_performance" && (is.na(er$t_opt[j]) || is.na(er$t_width[j]))) {
        stop("Missing 't_opt' or 't_width' in 'env_response.csv' for row ", j,
             " (type='thermal_performance'). Add both 't_opt' and 't_width' in 'env_response.csv'.")
      }
    }
    proj$env_response <- er
  }
  
  if (!is.null(proj$disturbances)) {
    .require_cols(proj$disturbances, c("event", "intensity", "habitat", "p1_loss",
                                       "quality_loss", "half_life_yr", "gear",
                                       "effort_loss", "effort_half_life_yr",
                                       "group", "production_loss"), "disturbances.csv")
  }
  
  if (!is.null(proj$indices)) {
    .require_cols(proj$indices, c("year", "index", "group", "value", "cv"), "indices.csv")
    if (any(is.na(proj$indices$cv))) {
      stop("Missing 'cv' values in 'indices.csv'. Add explicit observation 'cv' values in 'indices.csv'.")
    }
    # Observation-model columns. Blank hyperstability means a proportional index (beta = 1);
    # catchability creep applies to fishery-dependent indices only and comes from the
    # 'effort_creep' setting unless given per index; type defaults to a relative index.
    ix <- proj$indices
    if (!"fishery_dependent" %in% names(ix)) ix$fishery_dependent <- NA
    fd <- as.logical(ix$fishery_dependent)
    fd[is.na(fd)] <- grepl("CPUE", ix$index[is.na(fd)], ignore.case = TRUE)
    ix$fishery_dependent <- fd
    if (!"hyperstability" %in% names(ix)) ix$hyperstability <- NA
    ix$hyperstability[is.na(ix$hyperstability)] <- 1
    if (!"creep" %in% names(ix)) ix$creep <- NA
    if (any(fd & is.na(ix$creep))) {
      .require_setting(st, "effort_creep", "required for fishery-dependent indices without a 'creep' value")
      ix$creep[fd & is.na(ix$creep)] <- st$effort_creep
    }
    ix$creep[!fd] <- 0
    if (!"type" %in% names(ix)) ix$type <- NA
    ix$type[is.na(ix$type) | ix$type == ""] <- "relative"
    if (!"lambda" %in% names(ix)) ix$lambda <- NA
    ix$lambda[is.na(ix$lambda)] <- 1                      # equal likelihood weight
    proj$indices <- ix
  }

  proj$years <- seq(st$hist_start, st$proj_end)
  proj$hist_years <- seq(st$hist_start, st$hist_end)
  proj$optional_inputs$env_shown <- proj$env_response   # detects later user edits
  proj
}
