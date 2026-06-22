# R/01_load_clean.R — load Excel data, clean, impute, and save analysis-ready dataset.

cfg <- load_config()
ensure_output_dirs(cfg)

raw <- readxl::read_excel(cfg$data$path, sheet = cfg$data$sheet)
raw <- as.data.frame(raw)

# Record original dimensions
load_meta <- list(
  n_raw = nrow(raw),
  n_cols_raw = ncol(raw),
  dropped_columns = character(),
  imputation_method = cfg$analysis$imputation
)

# Drop pre-specified columns (leakage, zero variance, redundant, high missing)
drop_cols <- intersect(cfg$columns_to_drop, names(raw))
raw <- raw[, setdiff(names(raw), drop_cols), drop = FALSE]
load_meta$dropped_columns <- drop_cols

# Outcome must exist
outcome <- cfg$outcome
if (!outcome %in% names(raw)) {
  stop("Outcome column not found: ", outcome)
}

# Ensure outcome is numeric 0/1
raw[[outcome]] <- as.integer(raw[[outcome]])

# Separate outcome from predictors for imputation
y <- raw[[outcome]]
predictor_df <- raw[, setdiff(names(raw), outcome), drop = FALSE]

# Imputation
imputation_log <- data.frame(variable = character(), method = character(), value = character(),
                             stringsAsFactors = FALSE)

if (cfg$analysis$imputation == "mice" && requireNamespace("mice", quietly = TRUE)) {
  imp <- mice::mice(predictor_df, m = 1, maxit = 5, seed = cfg$analysis$random_seed, printFlag = FALSE)
  predictor_df <- mice::complete(imp, 1)
  imputation_log <- data.frame(
    variable = names(predictor_df),
    method = "mice",
    value = NA_character_,
    stringsAsFactors = FALSE
  )
  load_meta$imputation_method <- "mice"
} else {
  imp_result <- simple_impute(predictor_df)
  predictor_df <- imp_result$data
  imputation_log <- imp_result$log
  load_meta$imputation_method <- "simple"
}

cleaned <- cbind(predictor_df, setNames(data.frame(y), outcome))

# Apply variable type recoding for presentation columns (keep raw names for modelling)
for (var_name in names(cfg$variable_types)) {
  if (!var_name %in% names(cleaned)) next
  vtype <- cfg$variable_types[[var_name]]
  if (vtype == "binary" && var_name != outcome) {
    # Keep numeric for modelling; labelled version stored separately if needed
    cleaned[[var_name]] <- as.integer(cleaned[[var_name]])
  } else if (vtype == "continuous") {
    cleaned[[var_name]] <- as.numeric(cleaned[[var_name]])
  }
}

# Verify no leakage columns remain
if ("biobsy_histological_diagnosis" %in% names(cleaned)) {
  stop("Leakage column still present after cleaning: biobsy_histological_diagnosis")
}

# Save cleaned data (raw column names for modelling)
saveRDS(cleaned, file.path(cfg$output$data_dir, "cleaned_data.rds"))
saveRDS(load_meta, file.path(cfg$output$data_dir, "load_meta.rds"))
save_table_csv(imputation_log, "imputation_log", cfg$output$tables_dir)

# Also save labelled version for tables
cleaned_labelled <- apply_variable_labels(cleaned, cfg$variable_labels)
saveRDS(cleaned_labelled, file.path(cfg$output$data_dir, "cleaned_data_labelled.rds"))

cat(sprintf(
  "Loaded %d patients, %d variables after dropping %d columns.\n",
  nrow(cleaned), ncol(cleaned), length(drop_cols)
))
cat(sprintf("Outcome events: %d / %d (%.1f%%)\n",
            sum(cleaned[[outcome]]), nrow(cleaned),
            100 * mean(cleaned[[outcome]])))
cat("Imputation method:", load_meta$imputation_method, "\n")

# Expose to parent environment for downstream scripts
assign("cleaned_data", cleaned, envir = .GlobalEnv)
assign("cfg", cfg, envir = .GlobalEnv)
