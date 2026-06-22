# Tests for data cleaning and utility functions

if (!exists("load_config")) {
  if (file.exists("R/utils.R")) {
    source("R/utils.R")
  } else if (file.exists("../R/utils.R")) {
    source("../R/utils.R")
  }
}

test_that("load_config returns expected structure", {
  skip_if_not(file.exists("config.yml"), "config.yml not found")
  cfg <- load_config()
  expect_type(cfg, "list")
  expect_true("outcome" %in% names(cfg))
  expect_true("data" %in% names(cfg))
})

test_that("cleaned data excludes leakage and constant columns", {
  skip_if_not(file.exists("config.yml"), "config.yml not found")
  skip_if_not(file.exists("data/raw_dataset.xlsx"), "Dataset not available")

  source("setup.R", local = TRUE)
  source("R/utils.R", local = TRUE)
  source("R/01_load_clean.R", local = TRUE)

  cleaned <- readRDS("outputs/data/cleaned_data.rds")
  cfg <- load_config()

  expect_false("biobsy_histological_diagnosis" %in% names(cleaned))
  expect_false("Colectomy" %in% names(cleaned))
  expect_false("breast_neoplasia" %in% names(cleaned))
  expect_false("tamoxifen_use" %in% names(cleaned))
  expect_false("pelvic_irradiation" %in% names(cleaned))
  expect_false("GP" %in% names(cleaned))
  expect_false("Other associated symptoms" %in% names(cleaned))

  expect_true(cfg$outcome %in% names(cleaned))
  expect_true(all(cleaned[[cfg$outcome]] %in% c(0L, 1L)))
})

test_that("model matrix does not contain leakage column", {
  skip_if_not(file.exists("outputs/data/cleaned_data.rds"), "Run 01_load_clean first")

  cleaned <- readRDS("outputs/data/cleaned_data.rds")
  cfg <- load_config()
  predictors <- intersect(cfg$model_predictors, names(cleaned))

  expect_false("biobsy_histological_diagnosis" %in% predictors)
  expect_length(predictors, length(cfg$model_predictors))
})

test_that("simple_impute fills numeric missing values with median", {
  df <- data.frame(a = c(1, 2, NA, 4), b = c("x", "y", NA, "x"))
  result <- simple_impute(df)
  expect_false(any(is.na(result$data$a)))
  expect_equal(result$data$a[3], 2)
})

test_that("brier_score returns value between 0 and 1", {
  y <- c(0, 1, 0, 1)
  p <- c(0.1, 0.9, 0.2, 0.8)
  bs <- brier_score(y, p)
  expect_true(bs >= 0 && bs <= 1)
})
