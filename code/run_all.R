# Run the whole analysis from the repository root:  Rscript code/run_all.R
# The console log is saved to output/results_log.txt
dir.create("output", showWarnings = FALSE)
sink("output/results_log.txt", split = TRUE)
for (s in c("01_build_panel.R", "02_models.R", "03_hubs_and_sectors.R",
            "04_decomposition.R", "05_bootstrap.R")) {
  cat("\n########", s, "########\n")
  source(file.path("code", s), echo = FALSE)
}
cat("\n"); print(sessionInfo())
sink()
