# setup.R — install and load required packages for the clinical risk pipeline.
# Run once before analysis: source("setup.R")

required_packages <- c(
  "yaml",
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "gtsummary",
  "logistf",
  "pROC",
  "rms",
  "pmsampsize",
  "dcurves",
  "broom",
  "scales",
  "testthat",
  "kableExtra",
  "knitr",
  "rmarkdown"
)

optional_packages <- c("mice", "quarto")

install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    install.packages(missing, repos = "https://cloud.r-project.org")
  }
}

install_if_missing(required_packages)

# mice is optional; pipeline falls back to simple imputation if unavailable
if (!requireNamespace("mice", quietly = TRUE)) {
  message("Note: 'mice' not installed. Pipeline will use simple imputation only.")
}

load_packages <- function(pkgs) {
  invisible(lapply(pkgs, function(pkg) {
    suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  }))
}

load_packages(required_packages)

message("Setup complete. Required packages loaded.")
