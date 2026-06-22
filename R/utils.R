# R/utils.R — shared helpers for the clinical risk prediction pipeline.

#' Load pipeline configuration from config.yml.
#' @return Named list of configuration settings.
load_config <- function(config_path = "config.yml") {
  if (!file.exists(config_path)) {
  stop("Configuration file not found: ", config_path)
  }
  yaml::read_yaml(config_path)
}

#' Ensure output directories exist.
#' @param cfg Configuration list from load_config().
ensure_output_dirs <- function(cfg) {
  dirs <- unique(unlist(cfg$output))
  invisible(vapply(dirs, function(d) {
    if (!dir.exists(d)) dir.create(d, recursive = TRUE)
    d
  }, character(1)))
}

#' Apply human-readable labels to column names.
#' @param df Data frame with raw column names.
#' @param labels Named list mapping column names to labels.
#' @return Data frame with renamed columns where labels exist.
apply_variable_labels <- function(df, labels) {
  rename_map <- labels[names(labels) %in% names(df)]
  if (length(rename_map) == 0) return(df)
  names(df)[match(names(rename_map), names(df))] <- unname(unlist(rename_map))
  df
}

#' Get display label for a variable name.
get_var_label <- function(var_name, labels) {
  if (!is.null(labels[[var_name]])) labels[[var_name]] else var_name
}

#' Save a ggplot figure to PNG and PDF.
#' @param plot ggplot object.
#' @param filename Base filename without extension.
#' @param figures_dir Output directory for figures.
#' @param width Width in inches.
#' @param height Height in inches.
save_figure <- function(plot, filename, figures_dir, width = 8, height = 6) {
  png_path <- file.path(figures_dir, paste0(filename, ".png"))
  pdf_path <- file.path(figures_dir, paste0(filename, ".pdf"))
  ggplot2::ggsave(png_path, plot, width = width, height = height, dpi = 300)
  ggplot2::ggsave(pdf_path, plot, width = width, height = height)
  invisible(list(png = png_path, pdf = pdf_path))
}

#' Save a data frame as CSV.
save_table_csv <- function(df, filename, tables_dir) {
  path <- file.path(tables_dir, paste0(filename, ".csv"))
  utils::write.csv(df, path, row.names = FALSE)
  invisible(path)
}

#' Recode binary 0/1 columns as factor No/Yes for presentation.
recode_binary_factor <- function(x, yes_label = "Yes", no_label = "No") {
  factor(x, levels = c(0, 1), labels = c(no_label, yes_label))
}

#' Simple median/mode imputation for numeric and categorical columns.
#' @param df Data frame.
#' @param exclude Character vector of columns to skip.
#' @return List with imputed data frame and imputation log.
simple_impute <- function(df, exclude = character()) {
  log <- data.frame(variable = character(), method = character(), value = character(),
                    stringsAsFactors = FALSE)
  for (col in setdiff(names(df), exclude)) {
    if (all(is.na(df[[col]]))) next
    if (is.numeric(df[[col]])) {
      med <- stats::median(df[[col]], na.rm = TRUE)
      n_miss <- sum(is.na(df[[col]]))
      if (n_miss > 0) {
        df[[col]][is.na(df[[col]])] <- med
        log <- rbind(log, data.frame(variable = col, method = "median", value = as.character(med)))
      }
    } else {
      mode_val <- names(sort(table(df[[col]]), decreasing = TRUE))[1]
      n_miss <- sum(is.na(df[[col]]))
      if (n_miss > 0 && !is.na(mode_val)) {
        df[[col]][is.na(df[[col]])] <- mode_val
        log <- rbind(log, data.frame(variable = col, method = "mode", value = as.character(mode_val)))
      }
    }
  }
  list(data = df, log = log)
}

#' Quote a variable name for use in a formula (handles spaces/special chars).
safe_var <- function(var_name) {
  paste0("`", gsub("`", "\\`", var_name, fixed = TRUE), "`")
}

#' Build a formula string from outcome and predictor names.
build_formula <- function(outcome, predictors) {
  rhs <- paste(vapply(predictors, safe_var, character(1)), collapse = " + ")
  stats::as.formula(paste(safe_var(outcome), "~", rhs))
}

#' Build a univariate formula.
build_univariate_formula <- function(outcome, predictor) {
  stats::as.formula(paste(safe_var(outcome), "~", safe_var(predictor)))
}

#' @param formula Model formula.
#' @param data Analysis data frame.
#' @return Data frame with OR, CI, and p-value per term.
fit_firth_or_table <- function(formula, data) {
  fit <- logistf::logistf(formula, data = data)
  coefs <- fit$coefficients
  ci_low <- fit$ci.lower
  ci_high <- fit$ci.upper
  pvals <- fit$prob

  terms <- names(coefs)
  data.frame(
    term = terms,
    estimate = unname(coefs),
    or = exp(unname(coefs)),
    ci_low = exp(unname(ci_low)),
    ci_high = exp(unname(ci_high)),
    p_value = unname(pvals),
    stringsAsFactors = FALSE
  )
}

#' Predict linear predictor from logistf model.
predict_logistf_lp <- function(fit, newdata) {
  mm <- stats::model.matrix(stats::delete.response(stats::terms(fit)), newdata)
  coefs <- fit$coefficients
  common <- intersect(colnames(mm), names(coefs))
  as.numeric(mm[, common, drop = FALSE] %*% coefs[common])
}

#' Predict probability from logistf model.
predict_logistf_prob <- function(fit, newdata) {
  lp <- predict_logistf_lp(fit, newdata)
  stats::plogis(lp)
}

#' Brier score for binary outcome.
brier_score <- function(y, p) {
  mean((y - p)^2, na.rm = TRUE)
}

#' Scaled Brier score (1 - Brier / Brier_null).
scaled_brier_score <- function(y, p) {
  brier <- brier_score(y, p)
  p_null <- mean(y, na.rm = TRUE)
  brier_null <- mean((y - p_null)^2, na.rm = TRUE)
  1 - (brier / brier_null)
}

#' Calibration slope and intercept via logistic calibration model.
calibration_stats <- function(y, p) {
  eps <- 1e-6
  p_clipped <- pmin(pmax(p, eps), 1 - eps)
  logit_p <- log(p_clipped / (1 - p_clipped))
  cal_fit <- stats::glm(y ~ logit_p, family = stats::binomial())
  coefs <- stats::coef(cal_fit)
  list(
    intercept = unname(coefs[1]),
    slope = unname(coefs[2]),
    model = cal_fit
  )
}
