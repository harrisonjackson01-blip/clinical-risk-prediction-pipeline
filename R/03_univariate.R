# R/03_univariate.R — univariate Firth logistic regression and distribution plots.

if (!exists("cleaned_data")) {
  cleaned_data <- readRDS(file.path(cfg$output$data_dir, "cleaned_data.rds"))
}
if (!exists("cfg")) cfg <- load_config()

outcome <- cfg$outcome
df <- cleaned_data
predictors <- cfg$univariate_predictors
predictors <- intersect(predictors, names(df))

or_results <- list()

for (pred in predictors) {
  formula <- build_univariate_formula(outcome, pred)
  tryCatch({
    or_table <- fit_firth_or_table(formula, df)
    or_table$predictor <- pred
    or_table$predictor_label <- get_var_label(pred, cfg$variable_labels)
    # Keep only the predictor term (not intercept)
    or_table <- or_table[or_table$term != "(Intercept)", , drop = FALSE]
    or_results[[pred]] <- or_table
  }, error = function(e) {
    warning("Univariate model failed for ", pred, ": ", conditionMessage(e))
  })
}

univariate_or <- dplyr::bind_rows(or_results)

if (nrow(univariate_or) > 0) {
  save_table_csv(univariate_or, "univariate_or", cfg$output$tables_dir)
}

# Forest plot of ORs
if (nrow(univariate_or) > 0) {
  plot_df <- univariate_or %>%
    dplyr::mutate(
      predictor_label = factor(predictor_label, levels = rev(unique(predictor_label)))
    )

  forest_plot <- ggplot2::ggplot(plot_df, ggplot2::aes(x = or, y = predictor_label)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_errorbarh(
      ggplot2::aes(xmin = ci_low, xmax = ci_high),
      height = 0.2
    ) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(
      title = "Univariate associations with endometrial malignancy",
      subtitle = "Firth penalised logistic regression; odds ratios with 95% CI",
      x = "Odds ratio (log scale)",
      y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12)

  save_figure(forest_plot, "univariate_forest", cfg$output$figures_dir, width = 9, height = 7)
}

# Distribution plots for key continuous predictors
dist_preds <- intersect(cfg$distribution_predictors, names(df))
outcome_label <- cfg$outcome_label

for (pred in dist_preds) {
  pred_label <- get_var_label(pred, cfg$variable_labels)
  plot_df <- df %>%
    dplyr::mutate(
      outcome_f = factor(
        .data[[outcome]],
        levels = c(0, 1),
        labels = c("No malignancy", "Malignancy")
      )
    )

  # Boxplot
  box_plot <- ggplot2::ggplot(plot_df, ggplot2::aes(
    x = outcome_f, y = .data[[pred]], fill = outcome_f
  )) +
    ggplot2::geom_boxplot(outlier.shape = 21, alpha = 0.7) +
    ggplot2::labs(
      title = paste0(pred_label, " by outcome"),
      x = outcome_label,
      y = pred_label,
      fill = outcome_label
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "none")

  save_figure(box_plot, paste0("boxplot_", pred), cfg$output$figures_dir, width = 7, height = 5)

  # Histogram
  hist_plot <- ggplot2::ggplot(plot_df, ggplot2::aes(
    x = .data[[pred]], fill = outcome_f
  )) +
    ggplot2::geom_histogram(alpha = 0.6, position = "identity", bins = 20) +
    ggplot2::labs(
      title = paste0("Distribution of ", pred_label),
      x = pred_label,
      y = "Count",
      fill = outcome_label
    ) +
    ggplot2::theme_minimal(base_size = 12)

  save_figure(hist_plot, paste0("histogram_", pred), cfg$output$figures_dir, width = 7, height = 5)
}

cat("Univariate analysis complete:", nrow(univariate_or), "predictors tested.\n")

assign("univariate_or", univariate_or, envir = .GlobalEnv)
