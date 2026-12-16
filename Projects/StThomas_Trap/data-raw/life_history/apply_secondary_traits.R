# Fill groups.csv m_nat_cv from the secondary trait database where it can be derived.
# Method: for each model group with >= 3 species-level natural-mortality estimates in
# secondary_traits_by_species.csv (reported M, Then et al. 2015 tmax-based M_tmax and
# growth-based M_growth), m_nat_cv = sqrt(exp(s^2) - 1), with s the SD of log(M) across
# species and estimators (lognormal CV). Groups with fewer estimates keep the convention
# value in data_assumed/ and stay blank in data/ (see build_data_split.R).
# Run from the repository root, before build_data_split.R.
proj <- "Projects/StThomas_Trap"
d <- utils::read.csv(file.path(proj, "data-raw/life_history/secondary_traits_by_species.csv"))
m <- d[d$parameter %in% c("M", "M_tmax", "M_growth") & d$model_group != "", ]
cvs <- sapply(split(log(m$value), m$model_group), function(v) if (length(v) >= 3) sqrt(exp(stats::sd(v)^2) - 1) else NA)
n <- table(m$model_group)
f <- file.path(proj, "data_assumed/groups.csv"); g <- utils::read.csv(f, check.names = FALSE)
for (gi in names(cvs)[is.finite(cvs)]) {
  i <- match(gi, g$group); if (is.na(i)) next
  g$m_nat_cv[i] <- round(cvs[[gi]], 3)
  g$reference[i] <- paste0(sub("; m_nat_cv derived:.*$", "", g$reference[i]),
    sprintf("; m_nat_cv derived: lognormal CV of %d species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv", n[[gi]]))
}
utils::write.csv(g, f, row.names = FALSE, na = "")
print(round(cvs[is.finite(cvs)], 3))
