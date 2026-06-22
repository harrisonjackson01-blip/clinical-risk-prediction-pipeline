# R/04_model.R — Firth logistic risk model, bootstrap validation, and clinical metrics.

if (!exists("cleaned_data")) {
  cleaned_data <- readRDS(file.path(cfg$output$data_dir, "cleaned_data.rds"))
}
if (!exists("cfg")) cfg <- load_config()

outcome <- cfg$outcome
df <- cleaned_data
predictors <- intersect(cfg$model_predictors, names(df))

if (length(predictors) == 0) {
  stop("No model predictors found in cleaned data.")
}

model_vars <- c(outcome, predictors)
model_df <- df[, model_vars, drop = FALSE]

model_formula <- build_formula(outcome, predictors)

# --- Sample size adequacy (pmsampsize) ---
n_events <- sum(model_df[[outcome]])
n_total <- nrow(model_df)
prevalence <- n_events / n_total

# Use R² from a standard logistic fit as rough input for pmsampsize
rough_glm <- stats::glm(model_formula, data = model_df, family = stats::binomial())
null_dev <- rough_glm$null.deviance
res_dev <- rough_glm$deviance
r_squared_cs <- 1 - exp((res_dev - null_dev) / n_total)
r_squared_cs <- max(r_squared_cs, 0.01)

sample_size_check <- pmsampsize::pmsampsize(
  type = "b",
  csrsquared = r_squared_cs,
  parameters = length(predictors),
  prevalence = prevalence
)

sample_size_df <- data.frame(
  metric = c(
    "N", "Events", "Prevalence", "N predictors",
    "Cox-Snell R-squared", "Required sample size (pmsampsize)",
    "Required events (pmsampsize)", "EPP", "Adequate sample?"
  ),
  value = c(
    n_total, n_events, round(prevalence, 4), length(predictors),
    round(r_squared_cs, 4),
    round(sample_size_check$sample_size, 0),
    round(sample_size_check$events, 1),
    round(sample_size_check$EPP, 2),
    ifelse(n_total >= sample_size_check$sample_size, "Yes", "No")
  ),
  stringsAsFactors = FALSE
)
save_table_csv(sample_size_df, "sample_size_check", cfg$output$tables_dir)

# --- Fit Firth penalised logistic regression ---
firth_control <- logistf::logistf.control(maxit = 5000, maxstep = 1)
firth_fit <- logistf::logistf(model_formula, data = model_df, control = firth_control)
coef_table <- fit_firth_or_table(model_formula, model_df)
coef_table$predictor_label <- vapply(
  coef_table$term,
  function(t) {
    if (t == "(Intercept)") return("Intercept")
    get_var_label(t, cfg$variable_labels)
  },
  character(1)
)
save_table_csv(coef_table, "model_coefficients", cfg$output$tables_dir)
saveRDS(firth_fit, file.path(cfg$output$data_dir, "firth_model.rds"))

# Predicted probabilities on development data
pred_prob <- predict_logistf_prob(firth_fit, model_df)
y <- model_df[[outcome]]

# --- Discrimination: AUC ---
roc_obj <- pROC::roc(y, pred_prob, quiet = TRUE, direction = "<")
auc_value <- as.numeric(pROC::auc(roc_obj))
auc_ci <- pROC::ci.auc(roc_obj, method = "delong")

roc_df <- data.frame(
  fpr = 1 - roc_obj$specificities,
  tpr = roc_obj$sensitivities
)

roc_plot <- ggplot2::ggplot(roc_df, ggplot2::aes(x = fpr, y = tpr)) +
  ggplot2::geom_line(colour = "#2166AC", linewidth = 1) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  ggplot2::labs(
    title = "ROC curve — endometrial malignancy risk model",
    subtitle = sprintf("AUC = %.3f (95%% CI %.3f–%.3f)", auc_value, auc_ci[1], auc_ci[3]),
    x = "1 − Specificity",
    y = "Sensitivity"
  ) +
  ggplot2::coord_equal() +
  ggplot2::theme_minimal(base_size = 12)

save_figure(roc_plot, "roc_curve", cfg$output$figures_dir, width = 7, height = 7)

# --- Calibration ---
cal <- calibration_stats(y, pred_prob)
brier <- brier_score(y, pred_prob)
brier_scaled <- scaled_brier_score(y, pred_prob)

# Binned calibration plot
n_bins <- cfg$analysis$calibration_bins
bin_breaks <- stats::quantile(pred_prob, probs = seq(0, 1, length.out = n_bins + 1), na.rm = TRUE)
bin_breaks <- unique(bin_breaks)
if (length(bin_breaks) < 3) {
  bin_breaks <- seq(min(pred_prob), max(pred_prob), length.out = n_bins + 1)
}

model_df$pred_bin <- cut(pred_prob, breaks = bin_breaks, include.lowest = TRUE)
cal_bins <- model_df %>%
  dplyr::group_by(pred_bin) %>%
  dplyr::summarise(
    n = dplyr::n(),
    pred_mean = mean(pred_prob, na.rm = TRUE),
    obs_rate = mean(.data[[outcome]], na.rm = TRUE),
    .groups = "drop"
  )

cal_plot <- ggplot2::ggplot(cal_bins, ggplot2::aes(x = pred_mean, y = obs_rate)) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  ggplot2::geom_point(size = 3, colour = "#2166AC") +
  ggplot2::geom_line(colour = "#2166AC") +
  ggplot2::labs(
    title = "Calibration plot",
    subtitle = sprintf(
      "Intercept = %.2f, slope = %.2f | Brier = %.4f",
      cal$intercept, cal$slope, brier
    ),
    x = "Predicted probability",
    y = "Observed event rate"
  ) +
  ggplot2::xlim(0, 1) +
  ggplot2::ylim(0, 1) +
  ggplot2::theme_minimal(base_size = 12)

save_figure(cal_plot, "calibration_plot", cfg$output$figures_dir, width = 7, height = 7)
save_table_csv(cal_bins, "calibration_bins", cfg$output$tables_dir)

# --- Decision curve analysis ---
dca_df <- data.frame(
  outcome = y,
  prediction = pred_prob
)

dca_obj <- dcurves::dca(
  outcome ~ prediction,
  data = dca_df,
  label = list(prediction = "Risk model")
)

dca_plot <- plot(dca_obj, smooth = TRUE, span = 0.5) +
  ggplot2::labs(
    title = "Decision curve analysis",
    subtitle = "Net benefit across threshold probabilities"
  ) +
  ggplot2::theme_minimal(base_size = 12)

save_figure(dca_plot, "decision_curve", cfg$output$figures_dir, width = 8, height = 6)

# --- Nomogram (rms lrm for graphical presentation; coefficients from Firth reported separately) ---
dd <- rms::datadist(model_df)
assign("dd", dd, envir = .GlobalEnv)
options(datadist = "dd")

lrm_formula <- stats::as.formula(
  paste(outcome, "~", paste(predictors, collapse = " + "))
)

lrm_fit <- rms::lrm(
  lrm_formula,
  data = model_df,
  x = TRUE,
  y = TRUE,
  penalty = 0.5
)

nom_path <- file.path(cfg$output$figures_dir, "nomogram.pdf")
grDevices::pdf(nom_path, width = 10, height = 7)
nom <- rms::nomogram(
  lrm_fit,
  fun = stats::plogis,
  funlabel = "Predicted probability of malignancy",
  lp = FALSE
)
plot(nom, xfrac = 0.35)
grDevices::dev.off()

png_path <- file.path(cfg$output$figures_dir, "nomogram.png")
grDevices::png(png_path, width = 10, height = 7, units = "in", res = 300)
plot(nom, xfrac = 0.35)
grDevices::dev.off()

# --- Bootstrap internal validation ---
set.seed(cfg$analysis$random_seed)
B <- cfg$analysis$bootstrap_reps
n <- nrow(model_df)

boot_optimism_auc <- numeric(B)
boot_optimism_slope <- numeric(B)
boot_success <- 0L

for (b in seq_len(B)) {
  idx <- sample.int(n, n, replace = TRUE)
  boot_df <- model_df[idx, , drop = FALSE]
  if (length(unique(boot_df[[outcome]])) < 2) next

  boot_fit <- tryCatch(
    logistf::logistf(model_formula, data = boot_df, control = firth_control),
    error = function(e) NULL
  )
  if (is.null(boot_fit)) next

  boot_prob_boot <- predict_logistf_prob(boot_fit, boot_df)
  boot_prob_orig <- predict_logistf_prob(boot_fit, model_df)

  auc_boot <- as.numeric(pROC::roc(boot_df[[outcome]], boot_prob_boot, quiet = TRUE)$auc)
  auc_orig <- as.numeric(pROC::roc(model_df[[outcome]], boot_prob_orig, quiet = TRUE)$auc)

  cal_boot <- calibration_stats(boot_df[[outcome]], boot_prob_boot)
  cal_orig <- calibration_stats(model_df[[outcome]], boot_prob_orig)

  boot_optimism_auc[boot_success + 1L] <- auc_boot - auc_orig
  boot_optimism_slope[boot_success + 1L] <- cal_boot$slope - cal_orig$slope
  boot_success <- boot_success + 1L
}

mean_optimism_auc <- mean(boot_optimism_auc[seq_len(boot_success)], na.rm = TRUE)
mean_optimism_slope <- mean(boot_optimism_slope[seq_len(boot_success)], na.rm = TRUE)

corrected_auc <- auc_value - mean_optimism_auc
corrected_slope <- cal$slope - mean_optimism_slope

performance_df <- data.frame(
  metric = c(
    "AUC (apparent)", "AUC (optimism-corrected)",
    "Calibration intercept", "Calibration slope (apparent)",
    "Calibration slope (optimism-corrected)",
    "Brier score", "Scaled Brier score",
    "Bootstrap replications (successful)"
  ),
  value = c(
    round(auc_value, 4),
    round(corrected_auc, 4),
    round(cal$intercept, 4),
    round(cal$slope, 4),
    round(corrected_slope, 4),
    round(brier, 4),
    round(brier_scaled, 4),
    boot_success
  ),
  stringsAsFactors = FALSE
)
save_table_csv(performance_df, "model_performance", cfg$output$tables_dir)

# Risk score table (linear predictor points)
risk_points <- data.frame(
  predictor = predictors,
  coefficient = coef(firth_fit)[predictors],
  or = exp(coef(firth_fit)[predictors]),
  stringsAsFactors = FALSE
)
risk_points$predictor_label <- vapply(
  risk_points$predictor,
  function(p) get_var_label(p, cfg$variable_labels),
  character(1)
)
save_table_csv(risk_points, "risk_score_points", cfg$output$tables_dir)

cat("Model fitted with predictors:", paste(predictors, collapse = ", "), "\n")
cat(sprintf("AUC = %.3f (optimism-corrected: %.3f)\n", auc_value, corrected_auc))
cat(sprintf("Brier = %.4f | Bootstrap reps: %d successful\n", brier, boot_success))

assign("model_performance", performance_df, envir = .GlobalEnv)
assign("firth_fit", firth_fit, envir = .GlobalEnv)
