# R/02_summary_table.R — baseline characteristics (Table 1) stratified by outcome.

if (!exists("cleaned_data")) {
  cleaned_data <- readRDS(file.path(cfg$output$data_dir, "cleaned_data.rds"))
}
if (!exists("cfg")) cfg <- load_config()

outcome <- cfg$outcome
df <- cleaned_data

# Build labelled copy for presentation
df_labelled <- apply_variable_labels(df, cfg$variable_labels)
outcome_label <- cfg$variable_labels[[outcome]]
if (is.null(outcome_label)) outcome_label <- outcome

# Rename outcome column to label for gtsummary
names(df_labelled)[names(df_labelled) == outcome] <- outcome_label
df_labelled[[outcome_label]] <- recode_binary_factor(df[[outcome]])

# Select variables for Table 1 (all except outcome, using labels)
table1_vars <- setdiff(names(df_labelled), outcome_label)

# Apply factor recoding for binary variables in Table 1
for (var_name in names(cfg$variable_types)) {
  if (!var_name %in% names(df)) next
  if (cfg$variable_types[[var_name]] != "binary") next
  label <- cfg$variable_labels[[var_name]]
  if (is.null(label) || !label %in% names(df_labelled)) next
  df_labelled[[label]] <- recode_binary_factor(df[[var_name]])
}

# gtsummary Table 1
tbl <- df_labelled %>%
  dplyr::select(dplyr::all_of(c(outcome_label, table1_vars))) %>%
  gtsummary::tbl_summary(
    by = outcome_label,
    type = list(
      gtsummary::all_continuous() ~ "continuous2",
      gtsummary::all_categorical() ~ "categorical"
    ),
    statistic = list(
      gtsummary::all_continuous() ~ c("{mean} ({sd})", "{median} [{p25}, {p75}]"),
      gtsummary::all_categorical() ~ "{n} ({p}%)"
    ),
    missing = "no",
    digits = gtsummary::all_continuous() ~ 1
  ) %>%
  gtsummary::add_overall() %>%
  gtsummary::add_p(test = list(
    gtsummary::all_continuous() ~ "kruskal.test",
    gtsummary::all_categorical() ~ "fisher.test"
  )) %>%
  gtsummary::modify_header(label ~ "**Characteristic**") %>%
  gtsummary::bold_labels()

# Export
tbl_df <- gtsummary::as_tibble(tbl)
save_table_csv(tbl_df, "table1_baseline", cfg$output$tables_dir)

# Save gt table object for report
saveRDS(tbl, file.path(cfg$output$tables_dir, "table1_baseline.rds"))

# Also export a simpler overall summary (n, events)
summary_overall <- data.frame(
  metric = c("N", "Events", "Non-events", "Event rate (%)"),
  value = c(
    nrow(df),
    sum(df[[outcome]]),
    sum(df[[outcome]] == 0),
    round(100 * mean(df[[outcome]]), 2)
  ),
  stringsAsFactors = FALSE
)
save_table_csv(summary_overall, "summary_overall", cfg$output$tables_dir)

cat("Table 1 saved to outputs/tables/table1_baseline.csv\n")

assign("table1", tbl, envir = .GlobalEnv)
