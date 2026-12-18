# ==============================================================================
# Extract U.S. reference points from the RAM Legacy Stock Assessment Database
# ==============================================================================
#   Rscript docs/figures/extract_ram_us.R <path to "DBdata[asmt][v4.61].RData">
# Source: RAM Legacy Stock Assessment Database v4.61 (Zenodo record 7814638).
# Writes docs/figures/theory/ram_us_reference_points.csv. Every value is the value RAM
# transcribed from the assessment named in the *_assessment columns. Filters:
#   SSBmsy/SSB0: same units, not annotated as an SPR/B40% proxy, 0.05 < ratio < 0.95;
#   Fmsy/M: not annotated as a proxy; U.S. West Coast entries equal to 1 - SPR target
#   (0.5, 0.55, 0.6, 0.7, 0.75) are excluded because they are SPR rates, not F.
# ==============================================================================
args <- commandArgs(TRUE); rdata <- args[1]
e <- new.env(); invisible(load(rdata, envir = e))
s <- as.data.frame(e$stock, stringsAsFactors = FALSE)
v <- as.data.frame(e$bioparams_values_views, stringsAsFactors = FALSE)
u <- as.data.frame(e$bioparams_units_views, stringsAsFactors = FALSE)
asm <- as.data.frame(e$bioparams_assessments_views, stringsAsFactors = FALSE)
nt <- as.data.frame(e$bioparams_notes_views, stringsAsFactors = FALSE)
regs <- c("US Alaska", "US East Coast", "US Hawaii", "US Southeast and Gulf", "US West Coast")
s <- s[s$region %in% regs, ]; v <- v[v$stockid %in% s$stockid, ]
num <- function(x) suppressWarnings(as.numeric(x))
for (k in c("SSBmsy", "SSB0", "Fmsy", "M")) v[[k]] <- num(v[[k]])
m <- function(tab, col) tab[[col]][match(v$stockid, tab$stockid)]
v$region <- m(s, "region"); v$scientificname <- m(s, "scientificname"); v$commonname <- m(s, "commonname")
v$ssb_ratio <- v$SSBmsy / v$SSB0
v$SSBmsy_unit <- m(u, "SSBmsy"); v$SSB0_unit <- m(u, "SSB0")
v$SSBmsy_note <- m(nt, "SSBmsy"); v$Fmsy_note <- m(nt, "Fmsy")
v$SSBmsy_asmt <- m(asm, "SSBmsy"); v$SSB0_asmt <- m(asm, "SSB0"); v$Fmsy_asmt <- m(asm, "Fmsy"); v$M_asmt <- m(asm, "M")
proxy_pat <- "%|proxy|Fmax|75\\*M|Fofl|SPR|SB40|SPB40|SSB40"
v$SSB_basis_ok <- is.finite(v$ssb_ratio) & v$SSBmsy_unit == v$SSB0_unit &
  !grepl(proxy_pat, ifelse(is.na(v$SSBmsy_note), "", v$SSBmsy_note)) & v$ssb_ratio > 0.05 & v$ssb_ratio < 0.95
v$F_basis_ok <- is.finite(v$Fmsy / v$M) & !grepl(proxy_pat, ifelse(is.na(v$Fmsy_note), "", v$Fmsy_note)) &
  !(v$region == "US West Coast" & v$Fmsy %in% c(0.5, 0.55, 0.6, 0.7, 0.75))   # 1 - SPR target stored as Fmsy
o <- data.frame(stockid = v$stockid, stocklong = v$stocklong, scientificname = v$scientificname, commonname = v$commonname,
  region = v$region, SSBmsy = v$SSBmsy, SSB0 = v$SSB0, SSB_units = v$SSBmsy_unit,
  SSBmsy_over_SSB0 = ifelse(v$SSB_basis_ok, round(v$ssb_ratio, 4), NA),
  Fmsy = v$Fmsy, M = v$M, Fmsy_over_M = ifelse(v$F_basis_ok, round(v$Fmsy / v$M, 4), NA),
  SSBmsy_note = v$SSBmsy_note, Fmsy_note = v$Fmsy_note,
  SSBmsy_assessment = v$SSBmsy_asmt, SSB0_assessment = v$SSB0_asmt, Fmsy_assessment = v$Fmsy_asmt, M_assessment = v$M_asmt,
  stringsAsFactors = FALSE)
o <- o[is.finite(o$SSBmsy_over_SSB0) | is.finite(o$Fmsy_over_M), ]
o <- o[order(o$region, o$stockid), ]
write.csv(o, "docs/figures/theory/ram_us_reference_points.csv", row.names = FALSE, na = "")
cat(nrow(o), "stocks; SSB ratio n =", sum(is.finite(o$SSBmsy_over_SSB0)), "; F/M n =", sum(is.finite(o$Fmsy_over_M)), "\n")
print(tapply(o$SSBmsy_over_SSB0, o$region, function(z) sprintf("n=%d med=%.2f", sum(is.finite(z)), median(z, na.rm=TRUE))))
print(tapply(o$Fmsy_over_M, o$region, function(z) sprintf("n=%d med=%.2f", sum(is.finite(z)), median(z, na.rm=TRUE))))
cat("overall SSB med", median(o$SSBmsy_over_SSB0, na.rm=T), " F/M med", median(o$Fmsy_over_M, na.rm=T), "\n")
