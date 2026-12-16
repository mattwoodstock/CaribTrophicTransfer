# Regenerate the standard figures, validation and leave-one-out figures from saved outputs
#   Rscript Projects/StThomas_Trap/regenerate_figures.R
if (requireNamespace("CaribTTM", quietly = TRUE)) library(CaribTTM) else devtools::load_all(".", quiet = TRUE)
od <- "Projects/StThomas_Trap/output"; fd <- file.path(od, "figures"); td <- file.path(od, "tables")
res <- readRDS(file.path(od, "ttm_results.rds"))
save_standard_plots(res, fd)
sv <- function(p, f, w, h) ggplot2::ggsave(file.path(fd, f), p, width = w, height = h, dpi = 200, bg = "#fcfcfb")
vo <- read.csv(file.path(td, "validation_predictions.csv"))
sv(plot_validation(list(observations = vo)), "fig12_validation.png", 11, 5)
sv(plot_loo_benchmarks(read.csv(file.path(td, "validation_loo_benchmarks.csv"))), "fig13_loo_benchmarks.png", 9, 3.5)
