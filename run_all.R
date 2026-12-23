# Runs the full analysis from the repository root.
# Usage: Rscript run_all.R
dir.create("figures", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)
sink("output/results_printout.txt")
source("R/analysis.R", echo = FALSE, print.eval = TRUE)
sink()
