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

# Generate Table 1, distribution checks, univariate results, and Spearman heatmap.

# =============================================================================
# Section 1: descriptive_table1_3914.R
# =============================================================================
suppressPackageStartupMessages({
  library(openxlsx)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
input <- file.path(.wellbeing_data_dir, "4087_analysis_dataset", "Wellbeing_Primary_3914_Analysis_Dataset.xlsx")
out_dir <- file.path(root, "results")

dat <- read.xlsx(input, sheet = "Analysis_Data")
n <- nrow(dat)

categorical_specs <- list(
  age_group_ge70 = list(
    label = "Age group",
    levels = list(c(0, "60–69 years"), c(1, "≥70 years"))
  ),
  gender = list(
    label = "Sex",
    levels = list(c(0, "Male"), c(1, "Female"))
  ),
  region = list(
    label = "Region",
    levels = list(
      c(0, "Eastern China"),
      c(1, "Central China"),
      c(2, "Western China"),
      c(3, "Northeast China")
    )
  ),
  residence_code = list(
    label = "Residence",
    levels = list(c(0, "Rural"), c(1, "Urban"))
  ),
  marital_status = list(
    label = "Marital status",
    levels = list(
      c(0, "Unmarried/divorced/widowed"),
      c(1, "Married")
    )
  ),
  number_of_children = list(
    label = "Number of children",
    levels = list(c(0, "None"), c(1, "One"), c(2, "Two or more"))
  ),
  smoking_status = list(
    label = "Smoking status",
    levels = list(c(0, "No or former"), c(1, "Current"))
  ),
  alcohol_intake = list(
    label = "Alcohol intake",
    levels = list(c(0, "No or former"), c(1, "Current"))
  ),
  household_income = list(
    label = "Monthly household income per capita",
    levels = list(
      c(1, "≤3,000 RMB"),
      c(2, "3,001–5,000 RMB"),
      c(3, "≥5,001 RMB")
    )
  ),
  disease_count = list(
    label = "Number of chronic diseases",
    levels = list(c(0, "None"), c(1, "One"), c(2, "Two or more"))
  ),
  low_wellbeing = list(
    label = "Low well-being (WHO-5 <13)",
    levels = list(c(0, "No"), c(1, "Yes"))
  )
)

cat_rows <- list()
for (var in names(categorical_specs)) {
  spec <- categorical_specs[[var]]
  x <- dat[[var]]
  for (lev in spec$levels) {
    value <- as.numeric(lev[1])
    count <- sum(x == value, na.rm = TRUE)
    cat_rows[[length(cat_rows) + 1L]] <- data.frame(
      characteristic = spec$label,
      category = lev[2],
      code = value,
      n = count,
      percent = 100 * count / n,
      percent_text = sprintf("%d (%.1f%%)", count, 100 * count / n),
      stringsAsFactors = FALSE
    )
  }
}
cat_df <- do.call(rbind, cat_rows)

continuous_vars <- c(
  "age",
  "self_efficacy",
  "extraversion",
  "agreeableness",
  "conscientiousness",
  "neuroticism",
  "openness",
  "family_social_status",
  "bpsqi_s1_quality",
  "bpsqi_s2_latency",
  "bpsqi_s3_duration",
  "bpsqi_s4_disturbance",
  "bpsqi_s5_efficiency",
  "hours_in_bed",
  "sleep_efficiency_percent",
  "sleep_quality",
  "loneliness_score",
  "quality_of_life",
  "perceived_social_support",
  "family_health_score",
  "neighbourhood_relationships",
  "well_being"
)

labels <- c(
  age = "Age, years",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  extraversion = "Extraversion (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  conscientiousness = "Conscientiousness (BFI-10)",
  neuroticism = "Neuroticism (BFI-10)",
  openness = "Openness (BFI-10)",
  family_social_status = "Perceived family social status",
  bpsqi_s1_quality = "B-PSQI component 1: subjective sleep quality",
  bpsqi_s2_latency = "B-PSQI component 2: sleep latency",
  bpsqi_s3_duration = "B-PSQI component 3: sleep duration",
  bpsqi_s4_disturbance = "B-PSQI component 4: sleep disturbance",
  bpsqi_s5_efficiency = "B-PSQI component 5: sleep efficiency",
  hours_in_bed = "Calculated hours in bed",
  sleep_efficiency_percent = "Validated sleep efficiency, %",
  sleep_quality = "Sleep quality (B-PSQI total)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L utility)",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships",
  well_being = "Well-being (WHO-5)"
)

stats_rows <- lapply(continuous_vars, function(var) {
  x <- as.numeric(dat[[var]])
  q <- quantile(x, c(0.25, 0.5, 0.75), na.rm = TRUE)
  nn <- sum(!is.na(x))
  mm <- mean(x, na.rm = TRUE)
  ss <- sd(x, na.rm = TRUE)
  skew <- nn / ((nn - 1) * (nn - 2)) * sum(((na.omit(x) - mm) / ss)^3)
  excess_kurt <- nn * (nn + 1) / ((nn - 1) * (nn - 2) * (nn - 3)) *
    sum(((na.omit(x) - mm) / ss)^4) -
    3 * (nn - 1)^2 / ((nn - 2) * (nn - 3))
  raw_kurt <- excess_kurt + 3
  data.frame(
    variable = var,
    label = unname(labels[var]),
    n = sum(!is.na(x)),
    missing = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    median = unname(q[2]),
    q1 = unname(q[1]),
    q3 = unname(q[3]),
    iqr = unname(q[3] - q[1]),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE),
    skewness = skew,
    excess_kurtosis = excess_kurt,
    raw_kurtosis = raw_kurt,
    approximate_normal_skew_lt2_kurt_lt7 = abs(skew) < 2 && abs(raw_kurt) < 7,
    mean_sd_text = sprintf("%.2f (%.2f)", mm, ss),
    median_iqr_text = sprintf("%.2f (%.2f–%.2f)", q[2], q[1], q[3]),
    stringsAsFactors = FALSE
  )
})
num_df <- do.call(rbind, stats_rows)

# Manuscript-facing Table 1: categorical n (%) and continuous median (IQR).
table1 <- data.frame(
  Characteristic = character(),
  Category = character(),
  `Overall (N = 3,914)` = character(),
  check.names = FALSE
)
for (var in names(categorical_specs)) {
  sub <- cat_df[cat_df$characteristic == categorical_specs[[var]]$label, ]
  table1[nrow(table1) + 1L, ] <- list(sub$characteristic[1], "", "")
  for (i in seq_len(nrow(sub))) {
    table1[nrow(table1) + 1L, ] <- list("", sub$category[i], sub$percent_text[i])
  }
}
table1[nrow(table1) + 1L, ] <- list("Continuous variables", "", "")
main_cont <- c(
  "self_efficacy", "extraversion", "agreeableness", "conscientiousness",
  "neuroticism", "openness", "family_social_status", "sleep_quality",
  "loneliness_score", "quality_of_life", "perceived_social_support",
  "family_health_score", "neighbourhood_relationships", "well_being"
)
for (var in main_cont) {
  row <- num_df[num_df$variable == var, ]
  if (isTRUE(row$approximate_normal_skew_lt2_kurt_lt7)) {
    descriptor <- "Mean (SD)"
    value <- row$mean_sd_text
  } else {
    descriptor <- "Median (IQR)"
    value <- row$median_iqr_text
  }
  table1[nrow(table1) + 1L, ] <- list(
    row$label, descriptor, value
  )
}

wb <- createWorkbook()
addWorksheet(wb, "Table1_Manuscript", gridLines = FALSE)
writeData(wb, "Table1_Manuscript", table1)
setColWidths(wb, "Table1_Manuscript", cols = 1:3, widths = c(46, 34, 24))
addStyle(
  wb, "Table1_Manuscript",
  createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
  rows = 1, cols = 1:3
)

addWorksheet(wb, "Detailed_Statistics", gridLines = FALSE)
writeData(wb, "Detailed_Statistics", num_df, withFilter = TRUE)
setColWidths(wb, "Detailed_Statistics", cols = seq_len(ncol(num_df)), widths = 18)
addStyle(
  wb, "Detailed_Statistics",
  createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
  rows = 1, cols = seq_len(ncol(num_df)), gridExpand = TRUE
)

addWorksheet(wb, "Categorical_Counts", gridLines = FALSE)
writeData(wb, "Categorical_Counts", cat_df, withFilter = TRUE)
setColWidths(wb, "Categorical_Counts", cols = seq_len(ncol(cat_df)), widths = 28)
addStyle(
  wb, "Categorical_Counts",
  createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
  rows = 1, cols = seq_len(ncol(cat_df)), gridExpand = TRUE
)

addWorksheet(wb, "Run_Info", gridLines = FALSE)
info <- data.frame(
  item = c(
    "Input file", "Sample size", "Missing cells", "R version",
    "Categorical variables", "Continuous variables", "Generated"
  ),
  value = c(
    input, n, 0, R.version.string,
    "n (%)", "mean (SD); median (IQR)",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  )
)
writeData(wb, "Run_Info", info)
setColWidths(wb, "Run_Info", cols = 1:2, widths = c(28, 90))
saveWorkbook(
  wb,
  file.path(out_dir, "Table1_Descriptive_Statistics_3914.xlsx"),
  overwrite = TRUE
)

write.csv(table1, file.path(out_dir, "Table1_Manuscript_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(num_df, file.path(out_dir, "Descriptive_Statistics_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cat_df, file.path(out_dir, "Categorical_Counts_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("N:", n, "\n")
cat("Table 1 rows:", nrow(table1), "\n")
cat("Categorical rows:", nrow(cat_df), "\n")
cat("Continuous variables:", nrow(num_df), "\n")
cat("Output workbook:", file.path(out_dir, "Table1_Descriptive_Statistics_3914.xlsx"), "\n")

# =============================================================================
# Section 2: normality_3914.R
# =============================================================================
suppressPackageStartupMessages({
  library(openxlsx)
})

input <- file.path(.wellbeing_data_dir, "4087_analysis_dataset", "Wellbeing_Primary_3914_Analysis_Dataset.xlsx")
out_dir <- Sys.getenv("WELLBEING_RESULTS_DIR", unset = file.path(.wellbeing_code_dir, "results"))
dat <- read.xlsx(input, sheet = "Analysis_Data")

continuous_vars <- c(
  "age",
  "self_efficacy",
  "extraversion",
  "agreeableness",
  "conscientiousness",
  "neuroticism",
  "openness",
  "family_social_status",
  "bpsqi_s1_quality",
  "bpsqi_s2_latency",
  "bpsqi_s3_duration",
  "bpsqi_s4_disturbance",
  "bpsqi_s5_efficiency",
  "hours_in_bed",
  "sleep_efficiency_percent",
  "sleep_quality",
  "loneliness_score",
  "quality_of_life",
  "perceived_social_support",
  "family_health_score",
  "neighbourhood_relationships",
  "well_being"
)

labels <- c(
  age = "Age, years",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  extraversion = "Extraversion (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  conscientiousness = "Conscientiousness (BFI-10)",
  neuroticism = "Neuroticism (BFI-10)",
  openness = "Openness (BFI-10)",
  family_social_status = "Perceived family social status",
  bpsqi_s1_quality = "B-PSQI component 1: subjective sleep quality",
  bpsqi_s2_latency = "B-PSQI component 2: sleep latency",
  bpsqi_s3_duration = "B-PSQI component 3: sleep duration",
  bpsqi_s4_disturbance = "B-PSQI component 4: sleep disturbance",
  bpsqi_s5_efficiency = "B-PSQI component 5: sleep efficiency",
  hours_in_bed = "Calculated hours in bed",
  sleep_efficiency_percent = "Validated sleep efficiency, %",
  sleep_quality = "Sleep quality (B-PSQI total)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L utility)",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships",
  well_being = "Well-being (WHO-5)"
)

measure_note <- c(
  age = "Continuous",
  self_efficacy = "Continuous score",
  extraversion = "Continuous score",
  agreeableness = "Continuous score",
  conscientiousness = "Continuous score",
  neuroticism = "Continuous score",
  openness = "Continuous score",
  family_social_status = "Single ordinal item",
  bpsqi_s1_quality = "Ordinal component 0–3",
  bpsqi_s2_latency = "Ordinal component 0–3",
  bpsqi_s3_duration = "Ordinal component 0–3",
  bpsqi_s4_disturbance = "Ordinal component 0–3",
  bpsqi_s5_efficiency = "Ordinal component 0–3",
  hours_in_bed = "Derived continuous variable",
  sleep_efficiency_percent = "Derived continuous variable",
  sleep_quality = "Summed composite score",
  loneliness_score = "Summed composite score",
  quality_of_life = "Utility index",
  perceived_social_support = "Summed composite score",
  family_health_score = "Summed composite score",
  neighbourhood_relationships = "Single ordinal item",
  well_being = "Summed composite score"
)

rows <- lapply(continuous_vars, function(var) {
  x <- as.numeric(na.omit(dat[[var]]))
  n <- length(x)
  m <- mean(x)
  s <- sd(x)
  q <- quantile(x, c(0.25, 0.5, 0.75), names = FALSE)
  skew <- n / ((n - 1) * (n - 2)) * sum(((x - m) / s)^3)
  kurt <- n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) *
    sum(((x - m) / s)^4) -
    3 * (n - 1)^2 / ((n - 2) * (n - 3))
  raw_kurt <- kurt + 3
  sw <- shapiro.test(x)

  assessment <- if (abs(skew) < 2 && abs(raw_kurt) < 7) {
    "近似正态：|偏度|<2且|峰度|<7"
  } else {
    "偏离正态：|偏度|≥2或|峰度|≥7"
  }
  if (grepl("Ordinal", measure_note[var])) {
    assessment <- paste0(assessment, "；有序分类分量，不宜仅按连续正态变量处理")
  }

  data.frame(
    variable = var,
    label = unname(labels[var]),
    measurement_type = unname(measure_note[var]),
    n = n,
    mean = m,
    sd = s,
    median = q[2],
    q1 = q[1],
    q3 = q[3],
    iqr = q[3] - q[1],
    skewness = skew,
    excess_kurtosis = kurt,
    raw_kurtosis = raw_kurt,
    approximate_normal_skew_lt2_kurt_lt7 = abs(skew) < 2 && abs(raw_kurt) < 7,
    shapiro_W = unname(sw$statistic),
    shapiro_P = sw$p.value,
    shapiro_significant_at_0_05 = sw$p.value < 0.05,
    distribution_assessment = assessment,
    stringsAsFactors = FALSE
  )
})
res <- do.call(rbind, rows)

wb <- createWorkbook()
addWorksheet(wb, "Normality", gridLines = FALSE)
writeData(wb, "Normality", res, withFilter = TRUE)
setColWidths(wb, "Normality", cols = seq_len(ncol(res)), widths = 19)
setColWidths(wb, "Normality", cols = c(2, 16), widths = c(50, 64))
addStyle(
  wb, "Normality",
  createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
  rows = 1, cols = seq_len(ncol(res)), gridExpand = TRUE
)

addWorksheet(wb, "Criteria", gridLines = FALSE)
criteria <- data.frame(
  item = c(
    "Skewness",
    "Excess kurtosis",
    "Raw (proper) kurtosis",
    "Approximate normality rule",
    "Shapiro–Wilk",
    "Important note"
  ),
  explanation = c(
    "Sample-adjusted skewness (SPSS/Excel convention)",
    "Sample-adjusted excess kurtosis, reported for reference; normal distribution = 0",
    "Sample-adjusted raw (proper) kurtosis; normal distribution = 3",
    "|skewness| < 2 and |raw (proper) kurtosis| < 7 is used to suggest approximate normality",
    "Reported as auxiliary evidence; large n makes even small deviations statistically significant",
    "B-PSQI component scores are ordinal 0–3 and should primarily be treated as ordinal components"
  )
)
writeData(wb, "Criteria", criteria)
setColWidths(wb, "Criteria", cols = 1:2, widths = c(30, 100))

saveWorkbook(
  wb,
  file.path(out_dir, "Normality_Skewness_Kurtosis_3914.xlsx"),
  overwrite = TRUE
)
write.csv(
  res,
  file.path(out_dir, "Normality_Skewness_Kurtosis_3914.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("Rows:", nrow(res), "\n")
print(res[, c("variable", "skewness", "raw_kurtosis", "shapiro_P", "distribution_assessment")])

# =============================================================================
# Section 3: univariate_analysis_3914.R
# =============================================================================
suppressPackageStartupMessages({
  library(openxlsx)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
input <- file.path(.wellbeing_data_dir, "4087_analysis_dataset", "Wellbeing_Primary_3914_Analysis_Dataset.xlsx")
out_dir <- file.path(root, "results")
dat <- read.xlsx(input, sheet = "Analysis_Data")
n <- nrow(dat)

continuous_vars <- c(
  "age", "self_efficacy", "extraversion", "agreeableness",
  "conscientiousness", "neuroticism", "openness", "family_social_status",
  "sleep_quality", "loneliness_score", "quality_of_life",
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships"
)

continuous_labels <- c(
  age = "Age, years",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  extraversion = "Extraversion (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  conscientiousness = "Conscientiousness (BFI-10)",
  neuroticism = "Neuroticism (BFI-10)",
  openness = "Openness (BFI-10)",
  family_social_status = "Perceived family social status",
  sleep_quality = "Sleep quality (B-PSQI total)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L utility)",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships"
)

categorical_specs <- list(
  age_group_ge70 = list(
    label = "Age group",
    levels = list(c(0, "60–69 years"), c(1, "≥70 years"))
  ),
  gender = list(
    label = "Sex",
    levels = list(c(0, "Male"), c(1, "Female"))
  ),
  region = list(
    label = "Region",
    levels = list(
      c(0, "Eastern China"), c(1, "Central China"),
      c(2, "Western China"), c(3, "Northeast China")
    )
  ),
  residence_code = list(
    label = "Residence",
    levels = list(c(0, "Rural"), c(1, "Urban"))
  ),
  marital_status = list(
    label = "Marital status",
    levels = list(
      c(0, "Unmarried/divorced/widowed"), c(1, "Married")
    )
  ),
  number_of_children = list(
    label = "Number of children",
    levels = list(c(0, "None"), c(1, "One"), c(2, "Two or more"))
  ),
  smoking_status = list(
    label = "Smoking status",
    levels = list(c(0, "No or former"), c(1, "Current"))
  ),
  alcohol_intake = list(
    label = "Alcohol intake",
    levels = list(c(0, "No or former"), c(1, "Current"))
  ),
  household_income = list(
    label = "Monthly household income per capita",
    levels = list(
      c(1, "≤3,000 RMB"), c(2, "3,001–5,000 RMB"),
      c(3, "≥5,001 RMB")
    )
  ),
  disease_count = list(
    label = "Number of chronic diseases",
    levels = list(c(0, "None"), c(1, "One"), c(2, "Two or more"))
  )
)

# Continuous variables: Spearman correlation with continuous WHO-5.
cont_rows <- lapply(continuous_vars, function(var) {
  x <- as.numeric(dat[[var]])
  y <- as.numeric(dat$well_being)
  ct <- suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
  data.frame(
    variable = var,
    label = unname(continuous_labels[var]),
    spearman_rho = unname(ct$estimate),
    spearman_p = ct$p.value,
    stringsAsFactors = FALSE
  )
})
cont_df <- do.call(rbind, cont_rows)
cont_df$spearman_q_BH <- p.adjust(cont_df$spearman_p, method = "BH")

# Categorical variables: group summaries and ANOVA/Kruskal-Wallis for WHO-5.
cat_test_rows <- list()
cat_group_rows <- list()

for (var in names(categorical_specs)) {
  spec <- categorical_specs[[var]]
  x <- factor(dat[[var]], levels = vapply(spec$levels, function(z) as.numeric(z[1]), numeric(1)))
  y <- as.numeric(dat$well_being)
  low <- as.factor(dat$low_wellbeing)
  aov_fit <- summary(aov(y ~ x))[[1]]
  kw <- kruskal.test(y ~ x)
  cat_test_rows[[length(cat_test_rows) + 1L]] <- data.frame(
    variable = var,
    label = spec$label,
    levels = length(spec$levels),
    anova_F = aov_fit$`F value`[1],
    anova_df1 = aov_fit$Df[1],
    anova_df2 = aov_fit$Df[2],
    anova_p = aov_fit$`Pr(>F)`[1],
    kruskal_chi_squared = unname(kw$statistic),
    kruskal_df = unname(kw$parameter),
    kruskal_p = kw$p.value,
    stringsAsFactors = FALSE
  )

  for (lev in spec$levels) {
    value <- as.numeric(lev[1])
    in_level <- dat[[var]] == value
    wb <- dat$well_being[in_level]
    lw <- dat$low_wellbeing[in_level]
    q <- quantile(wb, c(0.25, 0.5, 0.75))
    cat_group_rows[[length(cat_group_rows) + 1L]] <- data.frame(
      variable = var,
      label = spec$label,
      code = value,
      category = lev[2],
      n = sum(in_level),
      well_being_mean = mean(wb),
      well_being_sd = sd(wb),
      well_being_median = unname(q[2]),
      well_being_q1 = unname(q[1]),
      well_being_q3 = unname(q[3]),
      low_wellbeing_n = sum(lw == 1),
      low_wellbeing_percent = 100 * mean(lw == 1),
      stringsAsFactors = FALSE
    )
  }

}

cat_test_df <- do.call(rbind, cat_test_rows)
cat_test_df$anova_q_BH <- p.adjust(cat_test_df$anova_p, method = "BH")
cat_test_df$kruskal_q_BH <- p.adjust(cat_test_df$kruskal_p, method = "BH")
cat_group_df <- do.call(rbind, cat_group_rows)

wb <- createWorkbook()
addWorksheet(wb, "Continuous_Predictors", gridLines = FALSE)
writeData(wb, "Continuous_Predictors", cont_df, withFilter = TRUE)
setColWidths(wb, "Continuous_Predictors", cols = seq_len(ncol(cont_df)), widths = 18)
setColWidths(wb, "Continuous_Predictors", cols = 2, widths = 54)
addStyle(wb, "Continuous_Predictors",
         createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
         rows = 1, cols = seq_len(ncol(cont_df)), gridExpand = TRUE)

addWorksheet(wb, "Categorical_Tests", gridLines = FALSE)
writeData(wb, "Categorical_Tests", cat_test_df, withFilter = TRUE)
setColWidths(wb, "Categorical_Tests", cols = seq_len(ncol(cat_test_df)), widths = 18)
setColWidths(wb, "Categorical_Tests", cols = 2, widths = 48)
addStyle(wb, "Categorical_Tests",
         createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
         rows = 1, cols = seq_len(ncol(cat_test_df)), gridExpand = TRUE)

addWorksheet(wb, "Categorical_By_Group", gridLines = FALSE)
writeData(wb, "Categorical_By_Group", cat_group_df, withFilter = TRUE)
setColWidths(wb, "Categorical_By_Group", cols = seq_len(ncol(cat_group_df)), widths = 18)
setColWidths(wb, "Categorical_By_Group", cols = c(2, 5), widths = c(48, 28))
addStyle(wb, "Categorical_By_Group",
         createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
         rows = 1, cols = seq_len(ncol(cat_group_df)), gridExpand = TRUE)

addWorksheet(wb, "Methods", gridLines = FALSE)
methods <- data.frame(
  analysis = c(
    "Continuous predictors and WHO-5",
    "Categorical predictors and WHO-5",
    "Multiple testing"
  ),
  method = c(
    "Spearman rank correlation",
    "One-way ANOVA; Kruskal-Wallis reported as robustness check",
    "Benjamini-Hochberg false discovery rate within each analysis family"
  )
)
writeData(wb, "Methods", methods)
setColWidths(wb, "Methods", cols = 1:2, widths = c(44, 100))

out_xlsx <- file.path(out_dir, "Univariate_Analysis_3914.xlsx")
saveWorkbook(wb, out_xlsx, overwrite = TRUE)
write.csv(cont_df, file.path(out_dir, "Univariate_Continuous_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cat_test_df, file.path(out_dir, "Univariate_Categorical_Tests_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cat_group_df, file.path(out_dir, "Univariate_Categorical_By_Group_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
unlink(file.path(out_dir, "Univariate_Categorical_OR_3914.csv"))

cat("N:", n, "\n")
cat("Continuous predictors:", nrow(cont_df), "\n")
cat("Categorical tests:", nrow(cat_test_df), "\n")
cat("Output:", out_xlsx, "\n")

# =============================================================================
# Section 4: spearman_heatmap_3914.R
# =============================================================================
suppressPackageStartupMessages({
  library(openxlsx)
  library(ggplot2)
  library(svglite)
  library(ragg)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
input <- file.path(.wellbeing_data_dir, "4087_analysis_dataset", "Wellbeing_Primary_3914_Analysis_Dataset.xlsx")
out_dir <- file.path(root, "results")
dat <- read.xlsx(input, sheet = "Analysis_Data")

vars <- c(
  "well_being", "extraversion", "agreeableness", "conscientiousness",
  "neuroticism", "openness", "loneliness_score", "perceived_social_support",
  "self_efficacy", "sleep_quality", "quality_of_life", "family_health_score",
  "neighbourhood_relationships", "family_social_status"
)

labels <- c(
  well_being = "WHO-5",
  extraversion = "Extraversion",
  agreeableness = "Agreeableness",
  conscientiousness = "Conscientiousness",
  neuroticism = "Neuroticism",
  openness = "Openness",
  loneliness_score = "T-ILS",
  perceived_social_support = "PSSS",
  self_efficacy = "NGSES-SF",
  sleep_quality = "B-PSQI",
  quality_of_life = "EQ-5D-5L",
  family_health_score = "FHS-SF",
  neighbourhood_relationships = "SANR",
  family_social_status = "SASSF"
)

k <- length(vars)
rho <- matrix(NA_real_, k, k, dimnames = list(labels[vars], labels[vars]))
pval <- matrix(NA_real_, k, k, dimnames = list(labels[vars], labels[vars]))
pairs <- list()

for (i in seq_len(k)) {
  for (j in seq_len(k)) {
    if (i == j) {
      rho[i, j] <- 1
      pval[i, j] <- 0
    } else {
      ct <- suppressWarnings(cor.test(
        as.numeric(dat[[vars[i]]]),
        as.numeric(dat[[vars[j]]]),
        method = "spearman",
        exact = FALSE
      ))
      rho[i, j] <- unname(ct$estimate)
      pval[i, j] <- ct$p.value
    }
  }
}

for (i in seq_len(k - 1)) {
  for (j in (i + 1):k) {
    pairs[[length(pairs) + 1L]] <- data.frame(
      variable_1 = vars[i],
      abbreviation_1 = unname(labels[vars[i]]),
      variable_2 = vars[j],
      abbreviation_2 = unname(labels[vars[j]]),
      spearman_rho = rho[i, j],
      p_value = pval[i, j],
      significance = if (pval[i, j] < 0.001) "***" else if (pval[i, j] < 0.01) "**" else if (pval[i, j] < 0.05) "*" else "",
      direction = ifelse(rho[i, j] > 0, "Positive", ifelse(rho[i, j] < 0, "Negative", "Zero")),
      stringsAsFactors = FALSE
    )
  }
}
pair_df <- do.call(rbind, pairs)

plot_rows <- list()
for (i in seq_len(k)) {
  for (j in seq_len(k)) {
    p <- pval[i, j]
    stars <- if (i == j) "" else if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else ""
    plot_rows[[length(plot_rows) + 1L]] <- data.frame(
      x = labels[vars[j]],
      y = labels[vars[i]],
      rho = rho[i, j],
      annotation = ifelse(i == j, sprintf("%.2f", rho[i, j]), ifelse(stars == "", sprintf("%.2f", rho[i, j]), paste0(sprintf("%.2f", rho[i, j]), "\n", stars))),
      diagonal = i == j,
      stringsAsFactors = FALSE
    )
  }
}
plot_df <- do.call(rbind, plot_rows)
plot_df$x <- factor(plot_df$x, levels = unname(labels[vars]))
plot_df$y <- factor(plot_df$y, levels = rev(unname(labels[vars])))

breaks <- seq(-1, 1, by = 0.25)
p <- ggplot(plot_df, aes(x = x, y = y, fill = rho)) +
  geom_tile(width = 0.98, height = 0.98, colour = "#9A9A9A", linewidth = 0.22) +
  geom_text(aes(label = annotation, colour = diagonal), size = 2.75, lineheight = 0.78, family = "sans") +
  scale_colour_manual(values = c(`FALSE` = "#111111", `TRUE` = "#FFFFFF"), guide = "none") +
  scale_fill_gradient2(
    name = "Spearman’s ρ",
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1, 1),
    breaks = breaks,
    labels = sprintf("%.2f", breaks),
    guide = guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = grid::unit(9, "cm"),
      barheight = grid::unit(0.42, "cm"),
      ticks.colour = "white"
    )
  ) +
  scale_x_discrete(position = "bottom", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  coord_fixed() +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_family = "sans", base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    panel.grid = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 9.5),
    plot.margin = margin(5, 10, 5, 10)
  )

png_path <- file.path(out_dir, "Figure_Spearman_Heatmap_3914.png")
svg_path <- file.path(out_dir, "Figure_Spearman_Heatmap_3914.svg")
tiff_path <- file.path(out_dir, "Figure_Spearman_Heatmap_3914.tiff")
pdf_path <- file.path(out_dir, "Figure_Spearman_Heatmap_3914.pdf")

# Double-column width (~180 mm), suitable for the HSSC figure limits.
ggsave(png_path, p, width = 7.1, height = 7.2, units = "in", dpi = 600,
       device = ragg::agg_png, bg = "white")
ggsave(svg_path, p, width = 7.1, height = 7.2, units = "in",
       device = svglite::svglite, bg = "white")
ggsave(tiff_path, p, width = 7.1, height = 7.2, units = "in", dpi = 600,
       device = ragg::agg_tiff, bg = "white", compression = "lzw")
system2("sips", c("-s", "format", "pdf", png_path, "--out", pdf_path),
        stdout = FALSE, stderr = FALSE)

wb <- createWorkbook()
addWorksheet(wb, "Spearman_Rho")
rho_out <- data.frame(Variable = rownames(rho), round(rho, 6), check.names = FALSE)
writeData(wb, "Spearman_Rho", rho_out)
addWorksheet(wb, "P_Values")
p_out <- data.frame(Variable = rownames(pval), signif(pval, 6), check.names = FALSE)
writeData(wb, "P_Values", p_out)
addWorksheet(wb, "Pairwise_Results")
writeData(wb, "Pairwise_Results", pair_df, withFilter = TRUE)
setColWidths(wb, "Spearman_Rho", cols = seq_len(ncol(rho_out)), widths = 20)
setColWidths(wb, "P_Values", cols = seq_len(ncol(p_out)), widths = 20)
setColWidths(wb, "Pairwise_Results", cols = seq_len(ncol(pair_df)), widths = 22)
saveWorkbook(wb, file.path(out_dir, "Spearman_Correlations_3914.xlsx"), overwrite = TRUE)
write.csv(pair_df, file.path(out_dir, "Spearman_Pairwise_Results_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("n:", nrow(dat), "variables:", k, "pairwise tests:", nrow(pair_df), "\n")
cat("Output PNG:", png_path, "\n")
cat("Output SVG:", svg_path, "\n")
cat("Output TIFF:", tiff_path, "\n")
cat("Output PDF:", pdf_path, "\n")
cat("Output workbook:", file.path(out_dir, "Spearman_Correlations_3914.xlsx"), "\n")
