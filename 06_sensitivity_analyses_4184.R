# Consolidated from: 15_sensitivity_eq5d.R, 16_background_ols_sensitivity.R, 17_background_logistic_sensitivity.R

# ----- 15_sensitivity_eq5d.R -----
local({
#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(openxlsx))

root <- normalizePath(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
out_dir <- file.path(root, "outputs")
input <- file.path(root, "data", "analysis_dataset", "Wellbeing_Primary_4184_Analysis_Data.csv")
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 4184L)
stopifnot(all(dat$low_wellbeing == as.integer(dat$well_being < 13)))

outcome <- "well_being"
blocks <- list(
  "Predisposing" = c("neuroticism", "self_efficacy", "family_social_status"),
  "Enabling" = c(
    "perceived_social_support",
    "neighbourhood_relationships"
  ),
  "Need" = c("sleep_quality", "loneliness_score")
)

labels <- c(
  neuroticism = "Neuroticism (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

cumulative <- list(
  "Model 1: Predisposing" = blocks[["Predisposing"]],
  "Model 2: + Enabling" = c(blocks[["Predisposing"]], blocks[["Enabling"]]),
  "Model 3: + Need (without EQ-5D-5L)" = c(
    blocks[["Predisposing"]], blocks[["Enabling"]], blocks[["Need"]]
  )
)
added <- list(
  "Model 1: Predisposing" = blocks[["Predisposing"]],
  "Model 2: + Enabling" = blocks[["Enabling"]],
  "Model 3: + Need (without EQ-5D-5L)" = blocks[["Need"]]
)

models <- lapply(
  cumulative,
  function(vars) lm(reformulate(vars, response = outcome), data = dat)
)

ols_hc3_cov <- function(model) {
  X <- model.matrix(model)
  e <- residuals(model)
  h <- hatvalues(model)
  bread <- solve(crossprod(X))
  bread %*% crossprod(X * (e / (1 - h))) %*% bread
}

ols_coef <- function(model, cov) {
  beta <- coef(model)
  se <- sqrt(diag(cov))
  df <- df.residual(model)
  stat <- beta / se
  p <- 2 * pt(abs(stat), df, lower.tail = FALSE)
  crit <- qt(0.975, df = df)
  sds <- vapply(names(beta), function(term) {
    if (term == "(Intercept)") NA_real_ else sd(dat[[term]])
  }, numeric(1))
  y_sd <- sd(dat[[outcome]])
  data.frame(
    term = names(beta),
    B = unname(beta),
    HC3_SE = unname(se),
    t = unname(stat),
    df = df,
    p = unname(p),
    CI_lower = unname(beta - crit * se),
    CI_upper = unname(beta + crit * se),
    standardized_beta = unname(beta * sds / y_sd),
    standardized_CI_lower = unname((beta - crit * se) * sds / y_sd),
    standardized_CI_upper = unname((beta + crit * se) * sds / y_sd),
    stringsAsFactors = FALSE
  )
}

vif <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]
  values <- diag(solve(cor(X)))
  data.frame(term = names(values), VIF = unname(values), stringsAsFactors = FALSE)
}

robust_wald <- function(model, terms) {
  beta <- coef(model)[terms]
  V <- ols_hc3_cov(model)[terms, terms, drop = FALSE]
  statistic <- as.numeric(t(beta) %*% solve(V) %*% beta) / length(terms)
  df2 <- df.residual(model)
  c(
    F = statistic,
    df1 = length(terms),
    df2 = df2,
    p = pf(statistic, length(terms), df2, lower.tail = FALSE)
  )
}

bp_test <- function(model) {
  e2 <- residuals(model)^2
  X <- model.matrix(model)[, -1, drop = FALSE]
  aux <- lm.fit(cbind(1, X), e2)
  r2 <- 1 - sum(aux$residuals^2) / sum((e2 - mean(e2))^2)
  chi2 <- length(e2) * r2
  c(chi2 = chi2, df = ncol(X), p = pchisq(chi2, ncol(X), lower.tail = FALSE))
}

summary_rows <- list()
coef_rows <- list()
prev_r2 <- 0
prev_adj <- 0
prev_rss <- NULL
prev_params <- 0

for (name in names(models)) {
  model <- models[[name]]
  sm <- summary(model)
  r2 <- sm$r.squared
  adj <- sm$adj.r.squared
  rss <- sum(residuals(model)^2)
  added_terms <- added[[name]]
  params <- sum(!grepl("^\\(Intercept\\)$", names(coef(model))))
  if (prev_params == 0) {
    f_change <- sm$fstatistic[["value"]]
    p_change <- pf(
      f_change, sm$fstatistic[["numdf"]], sm$fstatistic[["dendf"]],
      lower.tail = FALSE
    )
  } else {
    df1 <- params - prev_params
    df2 <- df.residual(model)
    f_change <- ((prev_rss - rss) / df1) / (rss / df2)
    p_change <- pf(f_change, df1, df2, lower.tail = FALSE)
  }
  wald <- robust_wald(model, added_terms)
  bp <- bp_test(model)
  summary_rows[[name]] <- data.frame(
    Analysis = "Sensitivity: excluded EQ-5D-5L; fixed other 7 predictors",
    Model = name,
    Predictors_entered = paste(labels[added_terms], collapse = "; "),
    N = nobs(model),
    Predictors_in_model = params,
    R2 = r2,
    Adjusted_R2 = adj,
    Delta_R2 = r2 - prev_r2,
    Delta_Adjusted_R2 = adj - prev_adj,
    OLS_F_change = f_change,
    OLS_p_change = p_change,
    HC3_Wald_F = unname(wald["F"]),
    HC3_p_change = unname(wald["p"]),
    Breusch_Pagan_chi2 = unname(bp["chi2"]),
    Breusch_Pagan_df = unname(bp["df"]),
    Breusch_Pagan_p = unname(bp["p"]),
    stringsAsFactors = FALSE
  )
  tab <- ols_coef(model, ols_hc3_cov(model))
  tab$model <- name
  coef_rows[[name]] <- tab
  prev_r2 <- r2
  prev_adj <- adj
  prev_rss <- rss
  prev_params <- params
}

summary_sens <- do.call(rbind, summary_rows)
rownames(summary_sens) <- NULL
coef_all <- do.call(rbind, coef_rows)
rownames(coef_all) <- NULL
final_model <- models[[length(models)]]
final_coef <- coef_all[coef_all$model == names(models)[length(models)] &
                         coef_all$term != "(Intercept)", ]
final_coef <- merge(final_coef, vif(final_model), by = "term", sort = FALSE)
final_coef <- final_coef[match(unlist(blocks), final_coef$term), ]
final_coef$Label <- unname(labels[final_coef$term])
final_coef <- final_coef[, c(
  "term", "Label", "B", "HC3_SE", "t", "df", "p", "CI_lower", "CI_upper",
  "standardized_beta", "standardized_CI_lower", "standardized_CI_upper", "VIF"
)]

# Logistic sensitivity with the same eight predictors.
logit_vars <- unlist(blocks, use.names = FALSE)
y_logit <- dat$low_wellbeing
logit_fit <- glm(
  reformulate(logit_vars, response = "low_wellbeing"),
  data = dat, family = binomial(link = "logit")
)
stopifnot(logit_fit$converged)

logit_hc3_cov <- function(model) {
  X <- model.matrix(model)
  mu <- fitted(model, type = "response")
  W <- mu * (1 - mu)
  bread <- solve(crossprod(X * sqrt(W)))
  h <- W * rowSums((X %*% bread) * X)
  stopifnot(all(h < 1))
  residual <- model$y - mu
  bread %*% crossprod(X * (residual / (1 - h))) %*% bread
}

logit_table <- function(model, cov) {
  beta <- coef(model)
  se <- sqrt(diag(cov))
  z <- beta / se
  p <- 2 * pnorm(abs(z), lower.tail = FALSE)
  crit <- qnorm(0.975)
  sds <- vapply(names(beta), function(term) {
    if (term == "(Intercept)") NA_real_ else sd(dat[[term]])
  }, numeric(1))
  out <- data.frame(
    term = names(beta),
    B = unname(beta),
    SE = unname(se),
    z = unname(z),
    p = unname(p),
    OR = unname(exp(beta)),
    OR_CI_lower = unname(exp(beta - crit * se)),
    OR_CI_upper = unname(exp(beta + crit * se)),
    predictor_SD = unname(sds),
    OR_per_SD = unname(exp(beta * sds)),
    OR_per_SD_CI_lower = unname(exp(beta * sds - crit * se * sds)),
    OR_per_SD_CI_upper = unname(exp(beta * sds + crit * se * sds)),
    stringsAsFactors = FALSE
  )
  out <- out[out$term != "(Intercept)", ]
  out$Label <- unname(labels[out$term])
  out
}

logit_sens <- logit_table(logit_fit, logit_hc3_cov(logit_fit))
logit_sens <- logit_sens[match(logit_vars, logit_sens$term), ]

# Compare with the primary analysis outputs.
ols_primary <- read.csv(
  file.path(out_dir, "Hierarchical_OLS_Model_Summary_4184.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
ols_primary$Analysis <- "Primary: includes EQ-5D-5L"
common_ols_cols <- c(
  "Analysis", "Model", "Predictors_entered", "N", "Predictors_in_model",
  "R2", "Adjusted_R2", "Delta_R2", "Delta_Adjusted_R2",
  "OLS_F_change", "OLS_p_change", "HC3_Wald_F", "HC3_p_change",
  "Breusch_Pagan_chi2", "Breusch_Pagan_df", "Breusch_Pagan_p"
)
ols_compare <- rbind(
  ols_primary[, common_ols_cols],
  summary_sens[, common_ols_cols]
)

ols_final_primary <- read.csv(
  file.path(out_dir, "Hierarchical_OLS_Final_HC3_4184.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
ols_final_primary <- ols_final_primary[
  ols_final_primary$term != "quality_of_life",
]
ols_comp <- merge(
  ols_final_primary[, c(
    "term", "Label", "B", "HC3_SE", "p", "standardized_beta", "VIF"
  )],
  final_coef[, c(
    "term", "B", "HC3_SE", "p", "standardized_beta", "VIF"
  )],
  by = "term", suffixes = c("_Primary", "_Sensitivity"), sort = FALSE
)
ols_comp <- ols_comp[match(logit_vars, ols_comp$term), ]
ols_comp$Delta_B_Sensitivity_minus_Primary <-
  ols_comp$B_Sensitivity - ols_comp$B_Primary
ols_comp$Delta_standardized_beta <-
  ols_comp$standardized_beta_Sensitivity -
  ols_comp$standardized_beta_Primary

logit_primary <- read.csv(
  file.path(out_dir, "Logistic_OR_HC3_4184.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
logit_primary <- logit_primary[logit_primary$term != "quality_of_life", ]
logit_comp <- merge(
  logit_primary[, c(
    "term", "Label", "OR_per_SD", "OR_per_SD_CI_lower",
    "OR_per_SD_CI_upper", "p"
  )],
  logit_sens[, c(
    "term", "OR_per_SD", "OR_per_SD_CI_lower", "OR_per_SD_CI_upper", "p"
  )],
  by = "term", suffixes = c("_Primary", "_Sensitivity"), sort = FALSE
)
logit_comp <- logit_comp[match(logit_vars, logit_comp$term), ]
logit_comp$OR_ratio_Sensitivity_over_Primary <-
  logit_comp$OR_per_SD_Sensitivity / logit_comp$OR_per_SD_Primary

# Model fit comparison.
mu <- fitted(logit_fit, type = "response")
ll <- as.numeric(logLik(logit_fit))
null_mu <- mean(y_logit)
ll0 <- sum(y_logit * log(null_mu) + (1 - y_logit) * log(1 - null_mu))
y1 <- sum(y_logit == 1)
y0 <- sum(y_logit == 0)
auc <- (
  sum(rank(mu, ties.method = "average")[y_logit == 1]) -
    y1 * (y1 + 1) / 2
) / (y1 * y0)
cox <- 1 - exp((2 / length(y_logit)) * (ll0 - ll))
nagelkerke <- cox / (1 - exp((2 / length(y_logit)) * ll0))
logit_fit_sens <- data.frame(
  Metric = c(
    "N", "Events", "AIC", "BIC", "McFadden pseudo-R2",
    "Nagelkerke pseudo-R2", "Brier score", "Apparent in-sample AUC",
    "Accuracy at 0.5"
  ),
  Value = c(
    nrow(dat), y1, AIC(logit_fit), BIC(logit_fit), 1 - ll / ll0,
    nagelkerke, mean((y_logit - mu)^2), auc, mean((mu >= 0.5) == y_logit)
  )
)

write.csv(
  ols_compare,
  file.path(out_dir, "Sensitivity_EQ5D_Excluded_OLS_Summary_4184.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv(
  logit_comp,
  file.path(out_dir, "Sensitivity_EQ5D_Excluded_Logistic_Comparison_4184.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)

header_style <- createStyle(
  fontColour = "#FFFFFF", fgFill = "#1F4E79", textDecoration = "bold",
  valign = "center", border = "Bottom", borderStyle = "thin",
  borderColour = "#D9E2F3"
)
decimal_style <- createStyle(numFmt = "0.0000")
p_style <- createStyle(numFmt = "0.0000E+00")
add_sheet <- function(wb, name, data, widths, decimal_cols = NULL, p_cols = NULL) {
  addWorksheet(wb, name, gridLines = FALSE)
  writeData(wb, name, data, headerStyle = header_style, withFilter = TRUE)
  freezePane(wb, name, firstActiveRow = 2, firstActiveCol = 1)
  setColWidths(wb, name, cols = seq_along(widths), widths = widths)
  if (!is.null(decimal_cols)) {
    addStyle(wb, name, decimal_style, rows = 2:(nrow(data) + 1),
             cols = decimal_cols, stack = TRUE, gridExpand = TRUE)
  }
  if (!is.null(p_cols)) {
    addStyle(wb, name, p_style, rows = 2:(nrow(data) + 1),
             cols = p_cols, stack = TRUE, gridExpand = TRUE)
  }
}

wb <- createWorkbook(creator = "Codex")
add_sheet(
  wb, "OLS_Model_Summary", ols_compare,
  widths = c(46, 32, 74, 8, 18, 12, 14, 15, 18, 12, 15, 13, 15, 18, 18, 17),
  decimal_cols = c(6:14, 16), p_cols = c(11, 13, 16)
)
add_sheet(
  wb, "OLS_Final_HC3", final_coef,
  widths = c(30, 48, 12, 12, 11, 8, 12, 12, 12, 15, 18, 18, 10),
  decimal_cols = c(3:6, 8:13), p_cols = 7
)
add_sheet(
  wb, "OLS_Primary_vs_Sensitivity", ols_comp,
  widths = c(30, 46, 12, 12, 12, 15, 10, 12, 12, 12, 15, 10, 16, 18),
  decimal_cols = c(3:6, 8:13), p_cols = c(7, 12)
)
add_sheet(
  wb, "Logistic_HC3", logit_sens,
  widths = c(30, 46, 12, 12, 11, 12, 12, 12, 12, 12, 12, 12, 15, 15),
  decimal_cols = c(3:8, 9:12), p_cols = 5
)
add_sheet(
  wb, "Logistic_Comparison", logit_comp,
  widths = c(30, 46, 12, 16, 16, 12, 12, 16, 16, 12, 18),
  decimal_cols = c(3:5, 7:10, 11), p_cols = c(6, 9)
)
add_sheet(
  wb, "Logistic_Model_Fit", logit_fit_sens,
  widths = c(34, 22), decimal_cols = 2
)
notes <- data.frame(
  Item = c(
    "Purpose", "Sample", "Change from primary analysis",
    "Fixed variables", "OLS", "Logistic", "Outcome threshold"
  ),
  Definition = c(
    "Brief sensitivity analysis addressing conceptual overlap between EQ-5D-5L and WHO-5.",
    "Same primary complete-case sample, N = 4,184.",
    "EQ-5D-5L removed; the seven LASSO-selected predictors were held fixed in this regression sensitivity model.",
    paste(labels[logit_vars], collapse = "; "),
    "Three nested OLS models in the same Andersen order, with HC3 covariance and nested R-squared changes.",
    "Unpenalised logistic model with all eight predictors and HC3 sandwich covariance.",
    "WHO-5 raw score <13; 1,403 events."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(36, 115))

workbook_path <- file.path(out_dir, "Sensitivity_EQ5D_Excluded_4184.xlsx")
saveWorkbook(wb, workbook_path, overwrite = TRUE)

cat("Brief EQ-5D-5L exclusion sensitivity complete.\n")
cat("\nOLS primary vs sensitivity:\n")
print(
  ols_compare[, c(
    "Analysis", "Model", "R2", "Adjusted_R2", "Delta_R2", "HC3_p_change"
  )],
  digits = 5, row.names = FALSE
)
cat("\nLargest absolute standardized-beta changes after removing EQ-5D-5L:\n")
print(
  ols_comp[order(-abs(ols_comp$Delta_standardized_beta)),
           c("Label", "standardized_beta_Primary",
             "standardized_beta_Sensitivity", "Delta_standardized_beta")],
  digits = 5, row.names = FALSE
)
cat("\nLogistic sensitivity HC3 results:\n")
print(
  logit_sens[, c(
    "Label", "OR_per_SD", "OR_per_SD_CI_lower", "OR_per_SD_CI_upper", "p"
  )],
  digits = 5, row.names = FALSE
)
cat("\nWorkbook:", workbook_path, "\n")

})

# ----- 16_background_ols_sensitivity.R -----
local({
#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(openxlsx))

root <- normalizePath(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
out_dir <- file.path(root, "outputs")
input <- file.path(root, "data", "analysis_dataset", "Wellbeing_Primary_4184_Analysis_Data.csv")
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 4184L)

y <- dat$well_being

# Demographic/lifestyle background (8 prespecified variables, 11 coefficients).
bg <- data.frame(
  age_ge70 = as.integer(dat$age >= 70),
  female = as.integer(dat$gender == 1),
  region = factor(
    dat$region,
    levels = c(0, 1, 2, 3),
    labels = c("Eastern", "Central", "Western", "Northeast")
  ),
  urban = as.integer(dat$residence_code == 1),
  married = as.integer(dat$marital_status == 1),
  children = factor(
    dat$number_of_children,
    levels = c(0, 1, 2),
    labels = c("None", "One", "TwoPlus")
  ),
  smoking = as.integer(dat$smoking_status == 1),
  alcohol = as.integer(dat$alcohol_intake == 1)
)

X_bg <- model.matrix(
  ~ age_ge70 + female + region + urban + married + children +
    smoking + alcohol,
  data = bg
)

psych_vars <- c("neuroticism", "self_efficacy", "family_social_status")
enabling_vars <- c(
  "perceived_social_support",
  "neighbourhood_relationships"
)
need_vars <- c("sleep_quality", "loneliness_score", "quality_of_life")

X_psych <- cbind(1, as.matrix(dat[psych_vars]))[, -1, drop = FALSE]
X_enabling <- cbind(1, as.matrix(dat[enabling_vars]))[, -1, drop = FALSE]
X_need <- cbind(1, as.matrix(dat[need_vars]))[, -1, drop = FALSE]
colnames(X_psych) <- psych_vars
colnames(X_enabling) <- enabling_vars
colnames(X_need) <- need_vars

models <- list(
  "Model S0: Demographic/lifestyle background" = X_bg,
  "Model S1: + Predisposing" = cbind(X_bg, X_psych),
  "Model S2: + Enabling" = cbind(X_bg, X_psych, X_enabling),
  "Model S3: + Need" = cbind(X_bg, X_psych, X_enabling, X_need)
)

added_terms <- list(
  "Model S0: Demographic/lifestyle background" = colnames(X_bg)[-1],
  "Model S1: + Predisposing" = psych_vars,
  "Model S2: + Enabling" = enabling_vars,
  "Model S3: + Need" = need_vars
)

labels <- c(
  age_ge70 = "Age ≥70 years (ref: 60–69 years)",
  female = "Female (ref: male)",
  regionCentral = "Central China (ref: eastern)",
  regionWestern = "Western China (ref: eastern)",
  regionNortheast = "Northeast China (ref: eastern)",
  urban = "Urban residence (ref: rural)",
  married = "Married (ref: unmarried/divorced/widowed)",
  childrenOne = "One child (ref: none)",
  childrenTwoPlus = "Two or more children (ref: none)",
  smoking = "Current smoking (ref: never/former)",
  alcohol = "Current alcohol intake (ref: never/former)",
  neuroticism = "Neuroticism (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

fit_ols <- function(X, y) {
  fit <- lm.fit(X, y)
  stopifnot(fit$rank == ncol(X))
  beta <- fit$coefficients
  e <- fit$residuals
  n <- nrow(X)
  p <- ncol(X)
  bread <- solve(crossprod(X))
  h <- rowSums((X %*% bread) * X)
  meat <- crossprod(X * (e / (1 - h)))
  vc_hc3 <- bread %*% meat %*% bread
  se <- sqrt(diag(vc_hc3))
  df <- n - p
  t_stat <- beta / se
  pval <- 2 * pt(abs(t_stat), df, lower.tail = FALSE)
  crit <- qt(0.975, df = df)
  rss <- sum(e^2)
  tss <- sum((y - mean(y))^2)
  r2 <- 1 - rss / tss
  adj <- 1 - (1 - r2) * (n - 1) / df
  list(
    X = X, y = y, beta = beta, e = e, h = h,
    vcov_hc3 = vc_hc3, bread = bread, se = se, df = df,
    t = t_stat, p = pval, crit = crit,
    r2 = r2, adj = adj, rss = rss, n = n, rank = p
  )
}

robust_wald <- function(fit, terms) {
  idx <- match(terms, names(fit$beta))
  beta <- fit$beta[idx]
  V <- fit$vcov_hc3[idx, idx, drop = FALSE]
  stat <- as.numeric(t(beta) %*% solve(V) %*% beta) / length(idx)
  c(
    F = stat,
    df1 = length(idx),
    df2 = fit$df,
    p = pf(stat, length(idx), fit$df, lower.tail = FALSE)
  )
}

bp_test <- function(fit) {
  e2 <- fit$e^2
  aux <- lm.fit(fit$X, e2)
  r2 <- 1 - sum(aux$residuals^2) / sum((e2 - mean(e2))^2)
  chi2 <- fit$n * r2
  df <- ncol(fit$X) - 1L
  c(chi2 = chi2, df = df, p = pchisq(chi2, df, lower.tail = FALSE))
}

vif_table <- function(fit) {
  R <- cor(fit$X[, -1, drop = FALSE])
  values <- diag(solve(R))
  data.frame(
    term = names(values),
    VIF = unname(values),
    stringsAsFactors = FALSE
  )
}

summary_rows <- list()
coef_rows <- list()
vif_rows <- list()
diag_rows <- list()

prev_r2 <- 0
prev_adj <- 0
prev_rss <- NULL
prev_params <- 0

for (model_name in names(models)) {
  fit <- fit_ols(models[[model_name]], y)
  added <- added_terms[[model_name]]
  params <- fit$rank - 1L

  if (prev_params == 0) {
    f_change <- ((sum((y - mean(y))^2) - fit$rss) / params) /
      (fit$rss / fit$df)
    p_change <- pf(f_change, params, fit$df, lower.tail = FALSE)
  } else {
    df1 <- params - prev_params
    f_change <- ((prev_rss - fit$rss) / df1) / (fit$rss / fit$df)
    p_change <- pf(f_change, df1, fit$df, lower.tail = FALSE)
  }

  wald <- robust_wald(fit, added)
  bp <- bp_test(fit)

  summary_rows[[model_name]] <- data.frame(
    Model = model_name,
    N = fit$n,
    Coefficients_in_model = params,
    R2 = fit$r2,
    Adjusted_R2 = fit$adj,
    Delta_R2 = fit$r2 - prev_r2,
    Delta_Adjusted_R2 = fit$adj - prev_adj,
    OLS_F_change = f_change,
    OLS_p_change = p_change,
    HC3_Wald_F = unname(wald["F"]),
    HC3_df1 = unname(wald["df1"]),
    HC3_df2 = unname(wald["df2"]),
    HC3_p_change = unname(wald["p"]),
    Breusch_Pagan_chi2 = unname(bp["chi2"]),
    Breusch_Pagan_df = unname(bp["df"]),
    Breusch_Pagan_p = unname(bp["p"]),
    stringsAsFactors = FALSE
  )

  tab <- data.frame(
    model = model_name,
    term = names(fit$beta),
    Label = unname(labels[names(fit$beta)]),
    B = unname(fit$beta),
    HC3_SE = unname(fit$se),
    t = unname(fit$t),
    df = fit$df,
    p = unname(fit$p),
    CI_lower = unname(fit$beta - fit$crit * fit$se),
    CI_upper = unname(fit$beta + fit$crit * fit$se),
    stringsAsFactors = FALSE
  )
  # Intercepts keep the generic term name.
  tab$Label[tab$term == "(Intercept)"] <- "(Intercept)"
  coef_rows[[model_name]] <- tab

  vt <- vif_table(fit)
  vt$model <- model_name
  vif_rows[[model_name]] <- vt

  e <- fit$e
  sd_e <- sd(e)
  skew <- mean((e - mean(e))^3) / sd_e^3
  excess_kurt <- mean((e - mean(e))^4) / sd_e^4 - 3
  diag_rows[[model_name]] <- data.frame(
    Model = model_name,
    Residual_SD = sd_e,
    Residual_skewness = skew,
    Residual_excess_kurtosis = excess_kurt,
    Breusch_Pagan_chi2 = unname(bp["chi2"]),
    Breusch_Pagan_df = unname(bp["df"]),
    Breusch_Pagan_p = unname(bp["p"]),
    stringsAsFactors = FALSE
  )

  prev_r2 <- fit$r2
  prev_adj <- fit$adj
  prev_rss <- fit$rss
  prev_params <- params
}

summary_df <- do.call(rbind, summary_rows)
rownames(summary_df) <- NULL
coef_all <- do.call(rbind, coef_rows)
rownames(coef_all) <- NULL
vif_all <- do.call(rbind, vif_rows)
rownames(vif_all) <- NULL
diag_df <- do.call(rbind, diag_rows)
rownames(diag_df) <- NULL

final_name <- names(models)[length(models)]
final_fit <- fit_ols(models[[final_name]], y)
final_coef <- coef_all[coef_all$model == final_name &
                         coef_all$term != "(Intercept)", ]
final_vif <- vif_all[vif_all$model == final_name, c("term", "VIF")]
final_coef <- merge(final_coef, final_vif, by = "term", sort = FALSE)
final_terms <- names(final_fit$beta)[-1]
final_coef <- final_coef[match(final_terms, final_coef$term), ]
final_coef$predictor_SD <- vapply(final_coef$term, function(term) {
  if (term %in% colnames(dat)) sd(dat[[term]]) else {
    # Dummy/design columns from the background specification.
    sd(final_fit$X[, term])
  }
}, numeric(1))
final_coef$standardized_beta <- final_coef$B *
  final_coef$predictor_SD / sd(y)

write.csv(
  summary_df,
  file.path(out_dir, "Sensitivity_Background_OLS_Model_Summary_4184.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv(
  final_coef,
  file.path(out_dir, "Sensitivity_Background_OLS_Final_HC3_4184.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)

header_style <- createStyle(
  fontColour = "#FFFFFF", fgFill = "#1F4E79", textDecoration = "bold",
  valign = "center", border = "Bottom", borderStyle = "thin",
  borderColour = "#D9E2F3"
)
decimal_style <- createStyle(numFmt = "0.0000")
p_style <- createStyle(numFmt = "0.0000E+00")
add_sheet <- function(wb, name, data, widths, decimal_cols = NULL, p_cols = NULL) {
  addWorksheet(wb, name, gridLines = FALSE)
  writeData(wb, name, data, headerStyle = header_style, withFilter = TRUE)
  freezePane(wb, name, firstActiveRow = 2, firstActiveCol = 1)
  setColWidths(wb, name, cols = seq_along(widths), widths = widths)
  if (!is.null(decimal_cols)) {
    addStyle(wb, name, decimal_style, rows = 2:(nrow(data) + 1),
             cols = decimal_cols, stack = TRUE, gridExpand = TRUE)
  }
  if (!is.null(p_cols)) {
    addStyle(wb, name, p_style, rows = 2:(nrow(data) + 1),
             cols = p_cols, stack = TRUE, gridExpand = TRUE)
  }
}

wb <- createWorkbook(creator = "Codex")
add_sheet(
  wb, "Model_Summary", summary_df,
  widths = c(42, 8, 22, 11, 13, 12, 16, 13, 15, 13, 8, 8, 15, 18, 18, 18),
  decimal_cols = c(4:10, 12, 14:15), p_cols = c(9, 13, 16)
)
final_out <- final_coef[, c(
  "term", "Label", "B", "HC3_SE", "t", "df", "p", "CI_lower", "CI_upper",
  "predictor_SD", "standardized_beta", "VIF"
)]
add_sheet(
  wb, "Final_HC3_Coefficients", final_out,
  widths = c(30, 50, 12, 12, 11, 8, 13, 12, 12, 12, 16, 10),
  decimal_cols = c(3:6, 8:12), p_cols = 7
)
all_out <- coef_all[, c(
  "model", "term", "Label", "B", "HC3_SE", "t", "df", "p",
  "CI_lower", "CI_upper"
)]
add_sheet(
  wb, "All_Models_HC3", all_out,
  widths = c(42, 30, 50, 12, 12, 11, 8, 13, 12, 12),
  decimal_cols = c(4:6, 9:10), p_cols = 8
)
vif_out <- vif_all[, c("model", "term", "VIF")]
add_sheet(
  wb, "VIF_by_Model", vif_out,
  widths = c(42, 30, 10), decimal_cols = 3
)
add_sheet(
  wb, "Diagnostics", diag_df,
  widths = c(42, 14, 17, 22, 18, 18, 18),
  decimal_cols = c(2:5), p_cols = 7
)
notes <- data.frame(
  Item = c(
    "Purpose", "Sample", "Outcome",
    "Background block",
    "Andersen modules",
    "Model sequence",
    "Covariance",
    "R-squared increments",
    "VIF"
  ),
  Definition = c(
    "Second sensitivity analysis: assess Andersen-domain explanatory power beyond demographic and lifestyle background.",
    "Primary complete-case sample, N = 4,184.",
    "Continuous WHO-5 raw total score (0–25).",
    paste(labels[colnames(X_bg)[-1]], collapse = "; "),
    "Predisposing: neuroticism, self-efficacy, perceived family social status. Enabling: perceived social support and neighbourhood relationships. Need: sleep quality, loneliness, EQ-5D-5L.",
    "Model S0 = demographic/lifestyle background only; S1 = + Predisposing; S2 = + Enabling; S3 = + Need. The three Andersen modules are added sequentially after the background baseline.",
    "HC3 heteroskedasticity-consistent covariance for all coefficient tests and block Wald tests.",
    "Cumulative R-squared and adjusted R-squared; Delta values compare each model with the immediately preceding nested model. S0 reports the overall background model test.",
    "Per-coefficient VIF computed from the inverse correlation matrix of all non-intercept model columns."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(34, 120))

workbook_path <- file.path(
  out_dir, "Sensitivity_Demographic_Background_OLS_4184.xlsx"
)
saveWorkbook(wb, workbook_path, overwrite = TRUE)

cat("Demographic/lifestyle background sensitivity complete.\n")
cat("\nModel summary:\n")
print(
  summary_df[, c(
    "Model", "Coefficients_in_model", "R2", "Adjusted_R2",
    "Delta_R2", "OLS_p_change", "HC3_p_change", "Breusch_Pagan_p"
  )],
  digits = 5, row.names = FALSE
)
cat("\nFinal model selected-predictor coefficients (HC3):\n")
print(
  final_coef[final_coef$term %in% c(
    psych_vars, enabling_vars, need_vars
  ), c("Label", "B", "HC3_SE", "p", "standardized_beta", "VIF")],
  digits = 5, row.names = FALSE
)
cat("\nMaximum VIF by model:\n")
for (model_name in names(vif_rows)) {
  cat(model_name, ":", max(vif_rows[[model_name]]$VIF), "\n")
}
cat("\nWorkbook:", workbook_path, "\n")

})

# ----- 17_background_logistic_sensitivity.R -----
local({
#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(openxlsx))

root <- normalizePath(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
out_dir <- file.path(root, "outputs")
input <- file.path(root, "data", "analysis_dataset", "Wellbeing_Primary_4184_Analysis_Dataset.xlsx")

dat <- read.xlsx(input)
stopifnot(nrow(dat) == 4184L)

outcome <- "low_wellbeing"
stopifnot(all(dat[[outcome]] == as.integer(dat$well_being < 13)))
y <- dat[[outcome]]

# Same 11 background indicators and reference levels as Supplementary Table 7.
bg <- data.frame(
  age_ge70 = as.integer(dat$age >= 70),
  female = as.integer(dat$gender == 1),
  region = factor(
    dat$region,
    levels = c(0, 1, 2, 3),
    labels = c("Eastern", "Central", "Western", "Northeast")
  ),
  urban = as.integer(dat$residence_code == 1),
  married = as.integer(dat$marital_status == 1),
  children = factor(
    dat$number_of_children,
    levels = c(0, 1, 2),
    labels = c("None", "One", "TwoPlus")
  ),
  smoking = as.integer(dat$smoking_status == 1),
  alcohol = as.integer(dat$alcohol_intake == 1)
)

X_bg <- model.matrix(
  ~ age_ge70 + female + region + urban + married + children +
    smoking + alcohol,
  data = bg
)

predisposing <- c("neuroticism", "self_efficacy", "family_social_status")
enabling <- c(
  "perceived_social_support",
  "neighbourhood_relationships"
)
need <- c("sleep_quality", "loneliness_score", "quality_of_life")

X_predisposing <- as.matrix(dat[predisposing])
X_enabling <- as.matrix(dat[enabling])
X_need <- as.matrix(dat[need])

models <- list(
  "Model L1: Background" = X_bg,
  "Model L2: + Predisposing" = cbind(X_bg, X_predisposing),
  "Model L3: + Enabling" = cbind(X_bg, X_predisposing, X_enabling),
  "Model L4: + Need" = cbind(X_bg, X_predisposing, X_enabling, X_need)
)

labels <- c(
  "(Intercept)" = "(Intercept)",
  age_ge70 = "Age ≥70 years (ref: 60–69 years)",
  female = "Female (ref: male)",
  regionCentral = "Central China (ref: eastern)",
  regionWestern = "Western China (ref: eastern)",
  regionNortheast = "Northeast China (ref: eastern)",
  urban = "Urban residence (ref: rural)",
  married = "Married (ref: unmarried/divorced/widowed)",
  childrenOne = "One child (ref: none)",
  childrenTwoPlus = "Two or more children (ref: none)",
  smoking = "Current smoking (ref: never/former)",
  alcohol = "Current alcohol intake (ref: never/former)",
  neuroticism = "Neuroticism (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

logistic_hc3_cov <- function(fit) {
  X <- model.matrix(fit)
  mu <- fitted(fit, type = "response")
  W <- mu * (1 - mu)
  bread <- solve(crossprod(X * sqrt(W)))
  leverage <- W * rowSums((X %*% bread) * X)
  if (any(leverage >= 1)) stop("Leverage reached 1; HC3 denominator invalid")
  adjusted_score <- X * ((fit$y - mu) / (1 - leverage))
  bread %*% crossprod(adjusted_score) %*% bread
}

coef_rows <- list()
summary_rows <- list()

for (model_name in names(models)) {
  X <- models[[model_name]]
  fit <- suppressWarnings(
    glm.fit(
      x = X,
      y = y,
      family = binomial(link = "logit"),
      intercept = FALSE
    )
  )
  stopifnot(fit$converged)

  # glm.fit does not retain a model frame or y; add it for the HC3 helper.
  fit$y <- y
  class(fit) <- c("glm", "lm")
  fit$terms <- NULL
  fit$model <- NULL
  X_full <- X
  logistic_hc3 <- function() {
    mu <- fitted(fit, type = "response")
    W <- mu * (1 - mu)
    bread <- solve(crossprod(X_full * sqrt(W)))
    leverage <- W * rowSums((X_full %*% bread) * X_full)
    if (any(leverage >= 1)) stop("Leverage reached 1; HC3 denominator invalid")
    adjusted_score <- X_full * ((y - mu) / (1 - leverage))
    bread %*% crossprod(adjusted_score) %*% bread
  }
  V <- logistic_hc3()
  beta <- fit$coefficients
  se <- sqrt(diag(V))
  z <- beta / se
  p <- 2 * pnorm(abs(z), lower.tail = FALSE)
  crit <- qnorm(0.975)

  coef_rows[[model_name]] <- data.frame(
    model = model_name,
    term = names(beta),
    Label = unname(labels[names(beta)]),
    B = unname(beta),
    HC3_SE = unname(se),
    z = unname(z),
    p = unname(p),
    OR = unname(exp(beta)),
    OR_CI_lower = unname(exp(beta - crit * se)),
    OR_CI_upper = unname(exp(beta + crit * se)),
    stringsAsFactors = FALSE
  )

  mu <- fitted(fit, type = "response")
  ll_model <- as.numeric(logLik(fit))
  null_mu <- mean(y)
  ll_null <- sum(y * log(null_mu) + (1 - y) * log(1 - null_mu))
  cox_snell <- 1 - exp((2 / length(y)) * (ll_null - ll_model))
  nagelkerke <- cox_snell / (1 - exp((2 / length(y)) * ll_null))

  summary_rows[[model_name]] <- data.frame(
    Model = model_name,
    N = length(y),
    Events = sum(y),
    Parameters = ncol(X) - 1L,
    McFadden_pseudo_R2 = 1 - ll_model / ll_null,
    Nagelkerke_pseudo_R2 = nagelkerke,
    AIC = AIC(fit),
    BIC = BIC(fit),
    Converged = fit$converged,
    stringsAsFactors = FALSE
  )
}

coef_df <- do.call(rbind, coef_rows)
rownames(coef_df) <- NULL
summary_df <- do.call(rbind, summary_rows)
rownames(summary_df) <- NULL

write.csv(
  coef_df,
  file.path(out_dir, "Background_Logistic_Sensitivity_HC3_4184.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  summary_df,
  file.path(out_dir, "Background_Logistic_Sensitivity_Model_Fit_4184.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

wb <- createWorkbook(creator = "Codex")
addWorksheet(wb, "OR_HC3")
writeData(wb, "OR_HC3", coef_df)
addWorksheet(wb, "Model_Fit")
writeData(wb, "Model_Fit", summary_df)
saveWorkbook(
  wb,
  file.path(out_dir, "Background_Logistic_Sensitivity_HC3_4184.xlsx"),
  overwrite = TRUE
)

cat("Wrote background logistic sensitivity results to", out_dir, "\n")

})
