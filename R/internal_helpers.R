# Internal helpers and print method used across modules (restored: they were dropped in the
# code revision while still being called by run_ttm(), condition_rec_devs(),
# validation and robustness functions).

.bdiag <- function(L) {
  n <- vapply(L, nrow, 1L); M <- matrix(0, sum(n), sum(n)); o <- 0
  for (k in seq_along(L)) { ii <- o + seq_len(n[k]); M[ii, ii] <- L[[k]]; o <- o + n[k] }
  M
}

.wquantile <- function(x, w, p) {
  o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
  vapply(p, function(pp) x[which(cw >= pp)[1]], numeric(1))
}

.drv_for <- function(proj, drvs, s, par, per_draw) {
  if (per_draw) build_drivers(proj, s, par) else drvs[[s]]
}

.total_nll <- function(res, idx, bm, survey = TRUE) {
  s1 <- res$stage1; st <- res$proj$settings
  tot <- if (survey) .survey_nll(s1, st) else rep(0, nrow(s1$MMSY_ref))
  ni <- .index_nll_rows(s1$B, idx, st$index_min_cv)
  if (ncol(ni)) {
    lam <- if ("lambda" %in% names(idx)) tapply(idx$lambda, idx$index, function(z) z[1])[colnames(ni)] else rep(1, ncol(ni))
    lam[is.na(lam)] <- 1
    tot <- tot + as.vector(ni %*% lam)
  }
  nb <- .bench_nll_rows(s1$MMSY_ref, bm)
  if (ncol(nb)) tot <- tot + rowSums(nb)
  cf <- catch_feasibility_nll(res)
  if (!is.null(cf)) tot <- tot + rowSums(cf)
  if (!is.null(s1$log_is_correction)) tot <- tot - s1$log_is_correction
  tot
}


#' @export
print.ttm_project <- function(x, ...) {
  cat("<ttm_project>", x$settings$project_name, "\n")
  cat("  habitats:", nrow(x$habitats), "(", paste(x$habitats$habitat, collapse = ", "), ")\n")
  cat("  groups:  ", nrow(x$groups), " (FMP:", sum(x$groups$group_type == "fmp"), ")\n")
  cat("  gears:   ", paste(x$gear_names, collapse = ", "), "\n")
  cat("  years:   ", x$settings$hist_start, "-", x$settings$hist_end, "(history),",
      x$settings$hist_end + 1, "-", x$settings$proj_end, "(projection)\n")
  invisible(x)
}
