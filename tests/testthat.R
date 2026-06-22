library(testthat)

# Resolve project root (directory containing config.yml)
find_project_root <- function() {
  candidates <- c(".", "tests", "..")
  for (cand in candidates) {
    if (file.exists(file.path(cand, "config.yml"))) {
      return(normalizePath(cand))
    }
  }
  normalizePath(".")
}

root <- find_project_root()
setwd(root)
source(file.path("R", "utils.R"))
test_dir(file.path("tests", "testthat"))
