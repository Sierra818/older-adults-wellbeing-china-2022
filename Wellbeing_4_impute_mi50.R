#!/usr/bin/env Rscript
# Resolve project paths without personal absolute paths.
.wellbeing_script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
.wellbeing_script_dir <- if (length(.wellbeing_script_arg)) {
  dirname(normalizePath(sub("^--file=", "", .wellbeing_script_arg[[1]])))
} else {
  getwd()
}
.wellbeing_code_dir <- normalizePath(
  Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_script_dir),
  winslash = "/", mustWork = FALSE
)
.wellbeing_data_dir <- normalizePath(
  Sys.getenv("WELLBEING_DATA_DIR", unset = file.path(.wellbeing_code_dir, "data")),
  winslash = "/", mustWork = FALSE
)
dir.create(file.path(.wellbeing_code_dir, "work"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(.wellbeing_code_dir, "results"), recursive = TRUE, showWarnings = FALSE)

# Impute the missing B-PSQI efficiency component in 50 completed datasets.

# =============================================================================
# Section 1: mi50_impute_4087.R
# =============================================================================
project_root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
.wellbeing_r_lib <- Sys.getenv("WELLBEING_R_LIB", unset = "")
if (nzchar(.wellbeing_r_lib)) .libPaths(c(.wellbeing_r_lib, .libPaths()))

suppressPackageStartupMessages({
  library(openxlsx)
  library(mice)
})

root <- project_root
out_dir <- file.path(root, "results")
work_dir <- file.path(root, "work", "mi50_completed")
dir.create(work_dir, showWarnings = FALSE, recursive = TRUE)

input <- paste0(
  paste0(file.path(.wellbeing_data_dir, "4087_analysis_dataset"), "/"),
  "Wellbeing_Sensitivity_MI_4087_Data.csv"
)
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 4087L)

target <- "bpsqi_s5_efficiency"
stopifnot(sum(is.na(dat[[target]])) == 173L)

continuous_predictors <- c(
  "age", "self_efficacy", "extraversion", "agreeableness",
  "conscientiousness", "neuroticism", "openness",
  "family_social_status", "loneliness_score", "quality_of_life",
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships", "well_being",
  "bpsqi_s1_quality", "bpsqi_s2_latency", "bpsqi_s3_duration",
  "bpsqi_s4_disturbance"
)
categorical_predictors <- c(
  "gender", "region", "residence_code", "marital_status",
  "number_of_children", "smoking_status", "alcohol_intake",
  "household_income", "disease_count"
)

imp_data <- dat[, c(target, continuous_predictors, categorical_predictors)]
for (v in categorical_predictors) {
  imp_data[[v]] <- factor(as.character(imp_data[[v]]))
}

method <- make.method(imp_data)
method[] <- ""
method[target] <- "pmm"

predictor_matrix <- make.predictorMatrix(imp_data)
predictor_matrix[, target] <- 0
predictor_matrix[target, ] <- 1
predictor_matrix[target, target] <- 0

set.seed(42)
imp <- mice(
  imp_data,
  m = 50,
  maxit = 20,
  method = method,
  predictorMatrix = predictor_matrix,
  seed = 42,
  printFlag = FALSE
)

imputed_matrix <- imp$imp[[target]]
stopifnot(nrow(imputed_matrix) == 173L, ncol(imputed_matrix) == 50L)
stopifnot(all(as.matrix(imputed_matrix) %in% 0:3))

imputed_long <- data.frame(
  record_row = rep(as.integer(rownames(imputed_matrix)), times = 50),
  imputation = rep(seq_len(50), each = nrow(imputed_matrix)),
  bpsqi_s5_efficiency = as.integer(as.matrix(imputed_matrix)),
  stringsAsFactors = FALSE
)
write.csv(
  imputed_long,
  file.path(out_dir, "MI50_Imputed_s5_Values_4087.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)

# Distribution diagnostics: observed s5 versus the pooled imputed draws.
observed_counts <- table(factor(dat[[target]][!is.na(dat[[target]])], levels = 0:3))
imputed_counts <- table(factor(as.integer(as.matrix(imputed_matrix)), levels = 0:3))
dist_df <- data.frame(
  s5_score = 0:3,
  Observed_n = as.integer(observed_counts),
  Observed_percent = 100 * as.numeric(observed_counts) / sum(observed_counts),
  Pooled_imputed_n = as.integer(imputed_counts),
  Pooled_imputed_percent = 100 * as.numeric(imputed_counts) / sum(imputed_counts),
  stringsAsFactors = FALSE
)

obs_mean <- mean(dat[[target]], na.rm = TRUE)
obs_sd <- sd(dat[[target]], na.rm = TRUE)
imp_mean <- mean(as.numeric(as.matrix(imputed_matrix)))
imp_sd <- sd(as.numeric(as.matrix(imputed_matrix)))
summary_imp <- data.frame(
  Metric = c(
    "Total records", "Observed s5 values", "Missing s5 values",
    "Imputations", "Iterations", "Seed", "Imputation method",
    "Observed s5 mean", "Observed s5 SD",
    "Pooled imputed s5 mean", "Pooled imputed s5 SD",
    "Minimum imputed s5", "Maximum imputed s5"
  ),
  Value = c(
    4087, 3914, 173, 50, 20, 42, "Predictive mean matching (PMM)",
    obs_mean, obs_sd, imp_mean, imp_sd,
    min(as.matrix(imputed_matrix)), max(as.matrix(imputed_matrix))
  ),
  stringsAsFactors = FALSE
)

chain <- imp$chainMean[target, , ]
chain_df <- data.frame(
  Metric = c(
    "Final chain mean, minimum",
    "Final chain mean, median",
    "Final chain mean, maximum",
    "Range across 50 final chain means"
  ),
  Value = c(
    min(chain[nrow(chain), ]),
    median(chain[nrow(chain), ]),
    max(chain[nrow(chain), ]),
    diff(range(chain[nrow(chain), ]))
  ),
  stringsAsFactors = FALSE
)

diag_path <- file.path(out_dir, "MI50_Imputation_Diagnostics_4087.xlsx")
wb <- createWorkbook(creator = "Wellbeing Study")
addWorksheet(wb, "Summary", gridLines = FALSE)
header_style <- createStyle(
  fontColour = "#FFFFFF", fgFill = "#1F4E79",
  textDecoration = "bold"
)
writeData(wb, "Summary", summary_imp, headerStyle = header_style)
addWorksheet(wb, "Score_Distribution", gridLines = FALSE)
writeData(wb, "Score_Distribution", dist_df, headerStyle = header_style)
addWorksheet(wb, "Chain_Convergence", gridLines = FALSE)
writeData(wb, "Chain_Convergence", chain_df, headerStyle = header_style)
setColWidths(wb, "Summary", cols = 1:2, widths = c(38, 36))
setColWidths(wb, "Score_Distribution", cols = 1:5, widths = c(12, 14, 20, 22, 28))
setColWidths(wb, "Chain_Convergence", cols = 1:2, widths = c(42, 20))
saveWorkbook(wb, diag_path, overwrite = TRUE)

# Export 50 completed datasets for the Python LASSO pipeline.
analysis_continuous <- c(
  "extraversion", "agreeableness", "conscientiousness", "neuroticism",
  "openness", "self_efficacy", "family_social_status",
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships", "loneliness_score", "sleep_quality",
  "quality_of_life"
)
analysis_categorical <- c(
  "age", "gender", "region", "residence_code", "marital_status",
  "number_of_children", "alcohol_intake", "smoking_status",
  "household_income", "disease_count"
)
export_cols <- c("well_being", analysis_continuous, analysis_categorical)

for (m in seq_len(50)) {
  completed <- complete(imp, m)
  completed_numeric <- completed
  for (v in categorical_predictors) {
    completed_numeric[[v]] <- as.integer(as.character(completed[[v]]))
  }
  completed_numeric$sleep_quality <- as.integer(
    completed_numeric$bpsqi_s1_quality +
      completed_numeric$bpsqi_s2_latency +
      completed_numeric$bpsqi_s3_duration +
      completed_numeric$bpsqi_s4_disturbance +
      completed_numeric[[target]]
  )
  completed_numeric$disease_count <- completed_numeric$disease_count
  write.csv(
    completed_numeric[, export_cols],
    file.path(work_dir, sprintf("Completed_m%02d.csv", m)),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

saveRDS(imp, file.path(root, "work", "MI50_mice_object_4087.rds"))

cat("MI complete: M = 50, iterations = 20, seed = 42.\n")
print(summary_imp, row.names = FALSE)
cat("\nObserved versus pooled imputed s5 distribution:\n")
print(dist_df, row.names = FALSE)
cat("\nChain convergence:\n")
print(chain_df, row.names = FALSE)
cat("\nCompleted datasets:", work_dir, "\n")
cat("Diagnostics:", diag_path, "\n")
