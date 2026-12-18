# Re-estimate Sobol' indices and figure from the stored model outputs (output/sobol_raw.rds)
#   Rscript Projects/StThomas_Trap/reestimate_sobol.R
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
raw <- readRDS("Projects/StThomas_Trap/output/sobol_raw.rds")
s <- sobol_estimate(raw, n_boot = 300, seed = 2027)
td <- "Projects/StThomas_Trap/output/tables"; fd <- "Projects/StThomas_Trap/output/figures"
write.csv(s, file.path(td, "sobol_indices.csv"), row.names = FALSE)
outs <- c("total", intersect(c("spiny_lobster", "queen_triggerfish", "parrotfish_2", "groupers_shallow", "surgeonfishes"), unique(s$output)))
ggplot2::ggsave(file.path(fd, "fig19_sobol.png"), plot_sobol(s, outs), width = 13, height = 9, dpi = 200, bg = "#fcfcfb")
tot <- s[s$output == "total", ]; print(tot[order(-tot$ST), c("factor", "S1", "S1_lo", "S1_hi", "ST", "ST_lo", "ST_hi")], row.names = FALSE, digits = 2)
