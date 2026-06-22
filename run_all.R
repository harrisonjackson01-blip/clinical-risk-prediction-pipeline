#!/usr/bin/env Rscript
# run_all.R — orchestrate the clinical risk prediction pipeline end-to-end.

args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("^--file=", "", args[grep("^--file=", args)])
if (length(script_path) > 0) {
  setwd(dirname(normalizePath(script_path)))
}

cat("=== Clinical Risk Prediction Pipeline ===\n")
cat("Working directory:", getwd(), "\n\n")

source("setup.R")
source("R/utils.R")

cfg <- load_config()
ensure_output_dirs(cfg)

cat("Step 1/4: Load and clean data...\n")
source("R/01_load_clean.R")

cat("Step 2/4: Summary table...\n")
source("R/02_summary_table.R")

cat("Step 3/4: Univariate analysis...\n")
source("R/03_univariate.R")

cat("Step 4/4: Risk prediction model...\n")
source("R/04_model.R")

cat("\nRendering report...\n")
report_path <- "report/report.qmd"
if (requireNamespace("quarto", quietly = TRUE)) {
  quarto::quarto_render(report_path)
} else if (requireNamespace("rmarkdown", quietly = TRUE)) {
  rmarkdown::render(report_path, quiet = FALSE)
} else {
  stop("Install rmarkdown or quarto to render the report.")
}

cat("\n=== Pipeline complete ===\n")
cat("Tables:", cfg$output$tables_dir, "\n")
cat("Figures:", cfg$output$figures_dir, "\n")
cat("Report: report/report.html\n")
