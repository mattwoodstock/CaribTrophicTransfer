# ==============================================================================
# St. Thomas formal global sensitivity analysis (Sobol' indices by data source)
#   Rscript Projects/StThomas_Trap/run_sobol.R [N] [cores]
# ==============================================================================
args <- commandArgs(trailingOnly = TRUE)
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
N <- if (length(args) >= 1) as.integer(args[1]) else 400
cores <- if (length(args) >= 2) as.integer(args[2]) else 4
proj <- read_ttm_project("Projects/StThomas_Trap", data_dir = Sys.getenv("TTM_DATA_DIR", "data_assumed"))
t0 <- Sys.time()
s <- sobol_analysis(proj, N = N, cores = cores, n_boot = 300)
message(sprintf("Sobol' analysis: %d model evaluations in %.1f min", attr(s, "runs"),
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
td <- "Projects/StThomas_Trap/output/tables"; fd <- "Projects/StThomas_Trap/output/figures"
saveRDS(attr(s, "raw"), "Projects/StThomas_Trap/output/sobol_raw.rds")   # model outputs for re-estimation
attr(s, "raw") <- NULL
write.csv(s, file.path(td, "sobol_indices.csv"), row.names = FALSE)
write.csv(data.frame(output = names(attr(s, "output_cv")), sd_log = attr(s, "output_cv")), file.path(td, "sobol_output_sd.csv"), row.names = FALSE)
outs <- c("total", intersect(c("spiny_lobster", "queen_triggerfish", "parrotfish_2", "groupers_shallow", "surgeonfishes"), unique(s$output)))
ggplot2::ggsave(file.path(fd, "fig19_sobol.png"), plot_sobol(s, outs), width = 13, height = 9, dpi = 200, bg = "#fcfcfb")
tot <- s[s$output == "total", ]; print(tot[order(-tot$ST), c("factor", "S1", "S1_lo", "S1_hi", "ST", "ST_lo", "ST_hi")], row.names = FALSE, digits = 3)
