# ==============================================================================
# Optional processes
# ==============================================================================
# The baseline model contains only processes with strong theoretical support
# whose inputs can come from documented data. Processes whose strength cannot be
# measured locally, or whose form is not well supported, are optional and OFF
# unless switched on in settings.csv (key = TRUE). When a process is off its
# inputs are not required and are set to neutral values (no effect).
#
#   key                          process (inputs used when on)
#   process_allee                depensation below a critical biomass
#                                (groups: allee_threshold, allee_threshold_cv)
#   process_open_recruitment     recruitment imported from outside the domain
#                                (groups: open_recruitment(_cv), recruit_covariate)
#   process_nursery              capacity tied to nursery-habitat area and quality
#                                (groups: nursery_habitat, nursery_dependence)
#   process_habitat_refuge       capacity tied to habitat quality (coral cover)
#                                (groups: refuge_dependence)
#   process_coral_dynamics       coral-cover dynamics (growth, bleaching, disease)
#                                (habitats quality_model = "coral"; coral settings)
#   process_herbivory_feedback   coral growth scaled by herbivore grazing
#                                (settings: herbivore_groups, herbivory_elasticity(_cv);
#                                needs process_coral_dynamics)
#   process_ghost_fishing        mortality from lost traps
#                                (settings: ghost_efficiency(_cv), ghost_half_life,
#                                ghost_gears, ghost_background_loss)
#   process_disturbances         hurricane losses to production, habitat, effort
#                                (disturbances.csv; historical and scenario events)
#   process_immigration          fixed biomass immigration (groups: immigration_t)
#   process_error                extra white-noise process error on biomass
#                                (groups: process_sd); recruitment deviations
#                                already carry inter-annual variability
#   process_placeholder_env      environmental responses whose magnitude is a
#                                placeholder (env_response rows with data_status
#                                starting "PLACEHOLDER"), e.g. lionfish, Sargassum
# ==============================================================================

#' Optional process switches
#'
#' Names of the `settings.csv` keys that switch optional processes on. Every
#' switch is off (FALSE) unless set to TRUE.
#' @return named character vector (process -> settings key)
#' @export
optional_processes <- function() {
  c(allee = "process_allee", open_recruitment = "process_open_recruitment",
    nursery = "process_nursery", habitat_refuge = "process_habitat_refuge",
    coral_dynamics = "process_coral_dynamics", herbivory_feedback = "process_herbivory_feedback",
    ghost_fishing = "process_ghost_fishing", disturbances = "process_disturbances",
    immigration = "process_immigration", process_error = "process_error",
    placeholder_env = "process_placeholder_env")
}

.proc_on <- function(st, process) {
  key <- optional_processes()[[process]]
  v <- st[[key]]
  !is.null(v) && length(v) == 1 && !is.na(v) && isTRUE(as.logical(v))
}

#' Switch optional processes on or off
#'
#' @param proj a `ttm_project`
#' @param ... process = TRUE/FALSE pairs (names from [optional_processes()])
#' @return the re-validated project
#' @export
set_processes <- function(proj, ...) {
  a <- list(...)
  bad <- setdiff(names(a), names(optional_processes()))
  if (length(bad)) stop("Unknown optional process(es): ", paste(bad, collapse = ", "),
                        ". Use names from optional_processes().")
  for (nm in names(a)) proj$settings[[optional_processes()[[nm]]]] <- isTRUE(a[[nm]])
  validate_ttm_project(proj)
}

# Inputs of optional processes are kept in proj$optional_inputs, so a process
# can be switched on again later (set_processes()) and edits made after
# validation are not lost.
.apply_process_switches <- function(proj) {
  st <- proj$settings
  raw <- proj$optional_inputs
  if (is.null(raw)) raw <- list(groups = data.frame(group = proj$groups$group, stringsAsFactors = FALSE),
                                quality_model = stats::setNames(proj$habitats$quality_model, proj$habitats$habitat),
                                settings = list(), env_response = proj$env_response,
                                disturbances = proj$disturbances, env_shown = NULL)
  # neutral ("off") value; values that differ from it are user inputs and are kept in raw
  is_off <- function(x, off) if (is.na(off)) all(is.na(x)) else all(!is.na(x) & x == off)
  # ---- group columns -------------------------------------------------------
  g <- proj$groups
  new_g <- setdiff(g$group, raw$groups$group)
  if (length(new_g)) raw$groups <- merge(raw$groups, data.frame(group = new_g, stringsAsFactors = FALSE), all = TRUE)
  m <- match(g$group, raw$groups$group)
  col <- function(cc, process, off) {
    on <- .proc_on(st, process)
    has_cur <- cc %in% names(g); has_raw <- cc %in% names(raw$groups)
    if (!has_cur && !has_raw) return(invisible())
    cur <- if (has_cur) g[[cc]] else rep(off, nrow(g))
    if (has_cur && !is_off(cur, off)) {               # user-supplied values: remember them
      if (!has_raw) raw$groups[[cc]] <<- rep(NA, nrow(raw$groups))
      raw$groups[[cc]][m] <<- cur
      has_raw <- TRUE
    }
    g[[cc]] <<- if (on) { if (has_raw) raw$groups[[cc]][m] else cur } else rep(off, nrow(g))
  }
  col("allee_threshold", "allee", NA_real_); col("allee_threshold_cv", "allee", NA_real_)
  col("open_recruitment", "open_recruitment", NA_real_); col("open_recruitment_cv", "open_recruitment", NA_real_)
  col("nursery_dependence", "nursery", 0)
  col("refuge_dependence", "habitat_refuge", 0)
  col("immigration_t", "immigration", 0); col("immigration_cv", "immigration", 0)
  col("process_sd", "process_error", 0)
  proj$groups <- g
  # ---- coral dynamics ------------------------------------------------------
  h <- proj$habitats
  newq <- h$quality_model != "none" | is.na(raw$quality_model[h$habitat])
  raw$quality_model[h$habitat[newq]] <- h$quality_model[newq]
  qm <- unname(raw$quality_model[h$habitat])
  if (!.proc_on(st, "coral_dynamics")) qm[qm == "coral"] <- "none"
  h$quality_model <- qm
  proj$habitats <- h
  # ---- settings-based processes --------------------------------------------
  sset <- function(key, process) {
    v <- proj$settings[[key]]
    if (!is.null(v) && !is.na(v) && v != 0) raw$settings[[key]] <<- v
    proj$settings[[key]] <<- if (.proc_on(st, process)) {
      if (!is.null(raw$settings[[key]])) raw$settings[[key]] else v
    } else 0
  }
  if (.proc_on(st, "herbivory_feedback") && !.proc_on(st, "coral_dynamics"))
    stop("'process_herbivory_feedback' = TRUE in 'settings.csv' needs 'process_coral_dynamics' = TRUE.")
  sset("herbivory_elasticity", "herbivory_feedback")
  sset("ghost_efficiency", "ghost_fishing"); sset("ghost_background_loss", "ghost_fishing")
  # ---- tables ----------------------------------------------------------------
  if (!is.null(proj$disturbances)) raw$disturbances <- proj$disturbances
  proj$disturbances <- if (.proc_on(st, "disturbances")) raw$disturbances else NULL
  if (!is.null(proj$env_response) && !identical(proj$env_response, raw$env_shown)) raw$env_response <- proj$env_response
  er <- raw$env_response
  if (!is.null(er) && !.proc_on(st, "placeholder_env") && "data_status" %in% names(er)) {
    er <- er[!grepl("^\\s*PLACEHOLDER", er$data_status, ignore.case = TRUE), , drop = FALSE]
    if (!nrow(er)) er <- NULL
  }
  proj$env_response <- er
  raw$env_shown <- er
  proj$optional_inputs <- raw
  proj
}

#' Optional processes and whether each is on
#' @param proj a `ttm_project`
#' @return data frame (process, settings key, on)
#' @export
process_status <- function(proj) {
  op <- optional_processes()
  data.frame(process = names(op), key = unname(op),
             on = vapply(names(op), function(p) .proc_on(proj$settings, p), logical(1)),
             row.names = NULL)
}

# depensation multiplier on production: linear decline below the critical
# biomass theta (fraction of K); no effect at or above theta
.depensation <- function(z, theta) {
  theta <- rep_len(theta, length(z)); out <- rep(1, length(z))
  k <- !is.na(theta) & theta > 0
  out[k] <- pmin(1, pmax(z[k], 0) / theta[k])
  out
}

# the project with every optional input as entered (all processes on, switch
# settings unchanged): used to write input files without losing values
.with_entered_inputs <- function(proj) {
  if (is.null(proj$optional_inputs)) return(proj)
  st0 <- proj$settings
  for (k in optional_processes()) proj$settings[[k]] <- TRUE
  proj <- .apply_process_switches(proj)
  keep <- proj$settings[c("herbivory_elasticity", "ghost_efficiency", "ghost_background_loss")]
  proj$settings <- st0
  for (k in names(keep)) if (!is.null(keep[[k]])) proj$settings[[k]] <- keep[[k]]
  proj
}
