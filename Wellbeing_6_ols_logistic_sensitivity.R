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

# Run hierarchical OLS, logistic, sensitivity analyses, and MI50 pooling.

# =============================================================================
# Section 1: hierarchical_ols_3914.R
# =============================================================================
suppressPackageStartupMessages({
  library(openxlsx)
  library(ragg)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
input <- paste0(
  paste0(file.path(.wellbeing_data_dir, "4087_analysis_dataset"), "/"),
  "Wellbeing_Primary_3914_Analysis_Data.csv"
)

dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 3914L)

outcome <- "well_being"
y <- as.numeric(dat[[outcome]])
y_sd <- sd(y)

blocks <- list(
  "Predisposing" = c(
    "neuroticism", "self_efficacy", "family_social_status"
  ),
  "Enabling" = c(
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships"
  ),
  "Need" = c(
    "sleep_quality", "loneliness_score", "quality_of_life"
  )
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

stopifnot(all(unlist(blocks) %in% names(dat)))
stopifnot(!anyNA(dat[c(outcome, unlist(blocks))]))

cumulative_vars <- list(
  "Model 1: Predisposing" = blocks[["Predisposing"]],
  "Model 2: + Enabling" = c(blocks[["Predisposing"]], blocks[["Enabling"]]),
  "Model 3: + Need" = c(
    blocks[["Predisposing"]], blocks[["Enabling"]], blocks[["Need"]]
  )
)

added_vars <- list(
  "Model 1: Predisposing" = blocks[["Predisposing"]],
  "Model 2: + Enabling" = blocks[["Enabling"]],
  "Model 3: + Need" = blocks[["Need"]]
)

models <- lapply(cumulative_vars, function(vars) {
  lm(reformulate(vars, response = outcome), data = dat)
})

hc3_cov <- function(model) {
  X <- model.matrix(model)
  e <- residuals(model)
  h <- hatvalues(model)
  bread <- solve(crossprod(X))
  u <- e / (1 - h)
  meat <- crossprod(X * u)
  bread %*% meat %*% bread
}

ordinary_cov <- function(model) {
  X <- model.matrix(model)
  n <- nrow(X)
  p <- ncol(X)
  rss <- sum(residuals(model)^2)
  solve(crossprod(X)) * rss / (n - p)
}

coef_table <- function(model, covariance, std_beta = FALSE) {
  beta <- coef(model)
  se <- sqrt(diag(covariance))
  df <- df.residual(model)
  stat <- beta / se
  p <- 2 * pt(abs(stat), df = df, lower.tail = FALSE)
  crit <- qt(0.975, df = df)
  out <- data.frame(
    term = names(beta),
    B = unname(beta),
    SE = unname(se),
    t = unname(stat),
    df = df,
    p = unname(p),
    CI_lower = unname(beta - crit * se),
    CI_upper = unname(beta + crit * se),
    stringsAsFactors = FALSE
  )
  if (std_beta) {
    x_sd <- vapply(names(beta), function(term) {
      if (term == "(Intercept)") return(NA_real_)
      sd(dat[[term]])
    }, numeric(1))
    scale_factor <- unname(x_sd / y_sd)
    out$standardized_beta <- out$B * scale_factor
    out$standardized_CI_lower <- out$CI_lower * scale_factor
    out$standardized_CI_upper <- out$CI_upper * scale_factor
  }
  out
}

vif_table <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]
  if (ncol(X) == 1L) {
    return(data.frame(term = colnames(X), VIF = 1, stringsAsFactors = FALSE))
  }
  R <- cor(X)
  vif <- diag(solve(R))
  data.frame(
    term = names(vif),
    VIF = unname(vif),
    stringsAsFactors = FALSE
  )
}

breusch_pagan <- function(model) {
  e2 <- residuals(model)^2
  X <- model.matrix(model)[, -1, drop = FALSE]
  fit <- lm.fit(cbind(1, X), e2)
  r2 <- 1 - sum(fit$residuals^2) / sum((e2 - mean(e2))^2)
  statistic <- length(e2) * r2
  df <- ncol(X)
  data.frame(
    statistic = statistic,
    df = df,
    p = pchisq(statistic, df = df, lower.tail = FALSE)
  )
}

reset_test <- function(model) {
  y_hat <- fitted(model)
  X_aug <- cbind(model.matrix(model), y_hat^2, y_hat^3)
  fit_aug <- lm.fit(X_aug, model.response(model.frame(model)))
  rss0 <- sum(residuals(model)^2)
  rss1 <- sum(fit_aug$residuals^2)
  df1 <- 2L
  df2 <- length(fitted(model)) - ncol(X_aug)
  stat <- ((rss0 - rss1) / df1) / (rss1 / df2)
  data.frame(
    statistic = stat,
    df1 = df1,
    df2 = df2,
    p = pf(stat, df1, df2, lower.tail = FALSE)
  )
}

robust_block_wald <- function(model, terms) {
  beta <- coef(model)[terms]
  V <- hc3_cov(model)[terms, terms, drop = FALSE]
  q <- length(terms)
  stat <- as.numeric(t(beta) %*% solve(V) %*% beta) / q
  df2 <- df.residual(model)
  data.frame(
    F = stat,
    df1 = q,
    df2 = df2,
    p = pf(stat, q, df2, lower.tail = FALSE)
  )
}

summary_rows <- list()
ordinary_rows <- list()
hc3_rows <- list()
vif_rows <- list()
diag_rows <- list()

prev_r2 <- 0
prev_adj <- 0
prev_rss <- NULL
prev_df_model <- 0

for (model_name in names(models)) {
  model <- models[[model_name]]
  sm <- summary(model)
  r2 <- sm$r.squared
  adj <- sm$adj.r.squared
  rss <- sum(residuals(model)^2)
  df1 <- model$rank - 1L - prev_df_model
  df2 <- df.residual(model)
  if (prev_df_model == 0) {
    f_change <- sm$fstatistic[["value"]]
    p_change <- pf(
      sm$fstatistic[["value"]],
      sm$fstatistic[["numdf"]],
      sm$fstatistic[["dendf"]],
      lower.tail = FALSE
    )
  } else {
    f_change <- ((prev_rss - rss) / df1) / (rss / df2)
    p_change <- pf(f_change, df1, df2, lower.tail = FALSE)
  }

  added <- added_vars[[model_name]]
  robust_change <- robust_block_wald(model, added)
  bp <- breusch_pagan(model)

  summary_rows[[model_name]] <- data.frame(
    Model = model_name,
    Predictors_entered = paste(labels[added], collapse = "; "),
    N = nobs(model),
    Predictors_in_model = sum(!grepl("^\\(Intercept\\)$", names(coef(model)))),
    R2 = r2,
    Adjusted_R2 = adj,
    Delta_R2 = r2 - prev_r2,
    Delta_Adjusted_R2 = adj - prev_adj,
    OLS_F_change = f_change,
    df1 = df1,
    df2 = df2,
    OLS_p_change = p_change,
    HC3_Wald_F = robust_change$F,
    HC3_p_change = robust_change$p,
    Breusch_Pagan_chi2 = bp$statistic,
    Breusch_Pagan_df = bp$df,
    Breusch_Pagan_p = bp$p,
    stringsAsFactors = FALSE
  )

  ord <- coef_table(model, ordinary_cov(model))
  hc3 <- coef_table(model, hc3_cov(model), std_beta = TRUE)
  ord$model <- model_name
  hc3$model <- model_name
  ordinary_rows[[model_name]] <- ord
  hc3_rows[[model_name]] <- hc3

  vt <- vif_table(model)
  vt$model <- model_name
  vif_rows[[model_name]] <- vt

  e <- residuals(model)
  e_mean <- mean(e)
  e_sd <- sd(e)
  skew <- mean((e - e_mean)^3) / e_sd^3
  excess_kurt <- mean((e - e_mean)^4) / e_sd^4 - 3
  cooks <- cooks.distance(model)
  stud <- rstandard(model)
  rt <- reset_test(model)
  diag_rows[[model_name]] <- data.frame(
    Model = model_name,
    Residual_mean = e_mean,
    Residual_SD = e_sd,
    Residual_skewness = skew,
    Residual_excess_kurtosis = excess_kurt,
    Breusch_Pagan_chi2 = bp$statistic,
    Breusch_Pagan_df = bp$df,
    Breusch_Pagan_p = bp$p,
    RESET_F = rt$statistic,
    RESET_df1 = rt$df1,
    RESET_df2 = rt$df2,
    RESET_p = rt$p,
    Max_Cooks_D = max(cooks),
    N_Cooks_gt_4_over_n = sum(cooks > 4 / nobs(model)),
    N_abs_studentized_residual_gt_3 = sum(abs(stud) > 3),
    stringsAsFactors = FALSE
  )

  prev_r2 <- r2
  prev_adj <- adj
  prev_rss <- rss
  prev_df_model <- model$rank - 1L
}

summary_df <- do.call(rbind, summary_rows)
rownames(summary_df) <- NULL
ordinary_df <- do.call(rbind, ordinary_rows)
rownames(ordinary_df) <- NULL
hc3_df <- do.call(rbind, hc3_rows)
rownames(hc3_df) <- NULL
vif_df <- do.call(rbind, vif_rows)
rownames(vif_df) <- NULL
diag_df <- do.call(rbind, diag_rows)
rownames(diag_df) <- NULL

final_model <- models[[length(models)]]
final_terms <- blocks[["Predisposing"]]
final_terms <- c(
  final_terms, blocks[["Enabling"]], blocks[["Need"]]
)
final_hc3 <- hc3_df[hc3_df$model == names(models)[length(models)] &
                      hc3_df$term != "(Intercept)", ]
final_vif <- vif_df[vif_df$model == names(models)[length(models)], ]
final_out <- merge(
  final_hc3, final_vif, by = "term", all.x = TRUE, sort = FALSE
)
final_out <- final_out[match(final_terms, final_out$term), ]
final_out$Label <- unname(labels[final_out$term])
final_out <- final_out[, c(
  "term", "Label", "B", "SE", "t", "df", "p",
  "CI_lower", "CI_upper", "standardized_beta",
  "standardized_CI_lower", "standardized_CI_upper", "VIF"
)]
names(final_out)[names(final_out) == "SE"] <- "HC3_SE"

final_compare <- ordinary_df[ordinary_df$model == names(models)[length(models)] &
                               ordinary_df$term != "(Intercept)", ]
names(final_compare)[names(final_compare) == "SE"] <- "OLS_SE"
names(final_compare)[names(final_compare) == "t"] <- "OLS_t"
names(final_compare)[names(final_compare) == "p"] <- "OLS_p"
final_compare <- final_compare[, c("term", "B", "OLS_SE", "OLS_t", "OLS_p")]
final_compare$HC3_SE <- final_out$HC3_SE[match(final_compare$term, final_out$term)]
final_compare$HC3_t <- final_out$t[match(final_compare$term, final_out$term)]
final_compare$HC3_p <- final_out$p[match(final_compare$term, final_out$term)]
final_compare$Label <- unname(labels[final_compare$term])
final_compare$SE_ratio_HC3_to_OLS <- final_compare$HC3_SE / final_compare$OLS_SE

write.csv(summary_df, file.path(out_dir, "Hierarchical_OLS_Model_Summary_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(final_out, file.path(out_dir, "Hierarchical_OLS_Final_HC3_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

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

wb <- createWorkbook(creator = "Wellbeing Study")
add_sheet(
  wb, "Model_Summary", summary_df,
  widths = c(22, 70, 8, 18, 11, 13, 12, 16, 13, 7, 8, 15, 13, 15, 19, 18, 18),
  decimal_cols = c(5:15, 17), p_cols = c(12, 14, 17)
)
add_sheet(
  wb, "Final_HC3", final_out,
  widths = c(30, 48, 13, 13, 12, 8, 13, 13, 13, 15, 18, 18, 12),
  decimal_cols = c(3:9, 10:13), p_cols = 7
)
add_sheet(
  wb, "OLS_vs_HC3_Final", final_compare,
  widths = c(30, 48, 13, 13, 12, 13, 13, 13, 13, 13, 18),
  decimal_cols = c(3, 4, 6, 7, 9, 10, 11), p_cols = c(5, 8)
)

all_hc3_out <- hc3_df[, c(
  "model", "term", "B", "SE", "t", "df", "p", "CI_lower", "CI_upper",
  "standardized_beta", "standardized_CI_lower", "standardized_CI_upper"
)]
names(all_hc3_out)[3:4] <- c("B", "HC3_SE")
add_sheet(
  wb, "All_Models_HC3", all_hc3_out,
  widths = c(24, 30, 13, 13, 12, 8, 13, 13, 13, 15, 18, 18),
  decimal_cols = c(3:5, 8:12), p_cols = 7
)
add_sheet(
  wb, "VIF_by_Model", vif_df,
  widths = c(30, 12, 24), decimal_cols = 2
)
add_sheet(
  wb, "Diagnostics", diag_df,
  widths = c(24, 13, 13, 16, 20, 19, 18, 18, 12, 10, 10, 13, 13, 22, 30),
  decimal_cols = c(2:5, 6, 9, 13), p_cols = c(8, 12)
)

notes <- data.frame(
  Item = c(
    "Outcome", "Sample", "Model 1", "Model 2", "Model 3",
    "Coefficient scale", "Ordinary covariance",
    "HC3 covariance", "Nested R-squared change",
    "HC3 block test", "VIF", "Breusch-Pagan", "RESET"
  ),
  Definition = c(
    "Continuous WHO-5 well-being total score (0-25).",
    "Complete-case primary analysis sample, N = 3,914; no missing values in these variables.",
    "Neuroticism, self-efficacy, and perceived family social status.",
    "Model 1 plus perceived social support, family health, and neighbourhood relationships.",
    "Model 2 plus sleep quality, loneliness, and health-related quality of life (EQ-5D-5L).",
    "B is unstandardised; standardised beta = B * SD(predictor) / SD(WHO-5). Higher B-PSQI and T-ILS mean worse sleep/loneliness.",
    "Conventional homoskedastic OLS covariance: sigma^2 (X'X)^-1.",
    "HC3 heteroskedasticity-consistent covariance with leverage correction e_i^2/(1-h_i)^2.",
    "Difference in R-squared and adjusted R-squared between consecutive nested OLS models; F test uses residual sum-of-squares change.",
    "Robust Wald F test of the newly added block using the HC3 covariance matrix.",
    "Variance inflation factor computed from the predictor correlation matrix within each model.",
    "Koenker studentised Breusch-Pagan test based on n * R-squared from regressing squared residuals on predictors.",
    "Ramsey RESET test adding squared and cubed fitted values to the model."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(32, 110))

workbook_path <- file.path(out_dir, "Hierarchical_OLS_3914.xlsx")
saveWorkbook(wb, workbook_path, overwrite = TRUE)

# Publication-style residual diagnostics: four panels with lower-case tags
# aligned vertically with their titles.
draw_diagnostics <- function() {
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)

  par(
    mfrow = c(2, 2),
    mar = c(4.0, 4.25, 3.15, 1.0),
    mgp = c(2.35, 0.60, 0),
    tcl = -0.23,
    las = 1,
    family = "sans",
    cex.axis = 0.82,
    cex.lab = 0.90
  )

  panel_title <- function(tag, title) {
    mtext(title, side = 3, line = 1.50, cex = 0.88, font = 2)
    mtext(tag, side = 3, line = 1.35, adj = -0.20, cex = 0.96, font = 2)
  }

  f <- fitted(final_model)
  r <- residuals(final_model)
  sr <- rstandard(final_model)
  cd <- cooks.distance(final_model)
  point_col <- adjustcolor("#222222", alpha.f = 0.28)
  line_col <- "#B2182B"

  # (a) Residuals versus fitted values.
  plot(
    f, r, type = "n",
    xlab = "Fitted values", ylab = "Residuals"
  )
  abline(h = 0, lty = 2, lwd = 0.75, col = "#777777")
  points(f, r, pch = 19, col = point_col, cex = 0.40)
  lines(lowess(f, r), col = line_col, lwd = 1.15)
  panel_title("(a)", "Residuals vs Fitted")

  # (b) Normal Q-Q plot of standardised residuals.
  qq <- qqnorm(sr, plot.it = FALSE)
  plot(
    qq$x, qq$y, type = "n",
    xlab = "Theoretical quantiles", ylab = "Standardized residuals"
  )
  points(qq$x, qq$y, pch = 19, col = point_col, cex = 0.40)
  qqline(sr, col = line_col, lwd = 1.15)
  panel_title("(b)", "Normal Q-Q")

  # (c) Scale-location plot.
  scale_y <- sqrt(abs(sr))
  plot(
    f, scale_y, type = "n",
    xlab = "Fitted values", ylab = "Square root of |standardized residual|"
  )
  points(f, scale_y, pch = 19, col = point_col, cex = 0.40)
  lines(lowess(f, scale_y), col = line_col, lwd = 1.15)
  panel_title("(c)", "Scale-Location")

  # (d) Cook's distance with the three largest values labelled.
  idx <- seq_along(cd)
  plot(
    idx, cd, type = "n",
    xlab = "Observation number", ylab = "Cook's distance"
  )
  segments(idx, 0, idx, cd, col = adjustcolor("#333333", alpha.f = 0.58),
           lwd = 0.62)
  abline(h = 4 / length(cd), lty = 3, lwd = 0.72, col = "#888888")
  top <- order(cd, decreasing = TRUE)[1:3]
  text(idx[top], cd[top], labels = idx[top], pos = 3, cex = 0.66)
  panel_title("(d)", "Cook's distance")
}

diag_stem <- file.path(out_dir, "Hierarchical_OLS_Diagnostics_3914")
diag_path <- paste0(diag_stem, ".png")

ragg::agg_png(diag_path, width = 7.1, height = 6.2, units = "in", res = 600,
              background = "white")
draw_diagnostics()
dev.off()

ragg::agg_tiff(paste0(diag_stem, ".tiff"), width = 7.1, height = 6.2,
               units = "in", res = 600, background = "white",
               compression = "lzw")
draw_diagnostics()
dev.off()

svglite::svglite(paste0(diag_stem, ".svg"), width = 7.1, height = 6.2,
                 bg = "white")
draw_diagnostics()
dev.off()

grDevices::pdf(paste0(diag_stem, ".pdf"), width = 7.1, height = 6.2,
               useDingbats = FALSE, bg = "white")
draw_diagnostics()
dev.off()

cat("N =", nrow(dat), "\n")
print(summary_df[, c(
  "Model", "Predictors_in_model", "R2", "Adjusted_R2",
  "Delta_R2", "OLS_p_change", "HC3_p_change",
  "Breusch_Pagan_p"
)], digits = 5, row.names = FALSE)
cat("\nFinal HC3 coefficients:\n")
print(final_out[, c("Label", "B", "HC3_SE", "p", "standardized_beta", "VIF")],
      digits = 5, row.names = FALSE)
cat("\nDiagnostics:\n")
print(diag_df, digits = 5, row.names = FALSE)
cat("\nWorkbook:", workbook_path, "\n")
cat("Diagnostic figure:", diag_path, "\n")

# =============================================================================
# Section 2: logistic_low_wellbeing_3914.R
# =============================================================================
suppressPackageStartupMessages(library(openxlsx))

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
input <- paste0(
  paste0(file.path(.wellbeing_data_dir, "4087_analysis_dataset"), "/"),
  "Wellbeing_Primary_3914_Analysis_Data.csv"
)

dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 3914L)

outcome <- "low_wellbeing"
predictors <- c(
  "neuroticism", "self_efficacy", "family_social_status",
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships", "sleep_quality",
  "loneliness_score", "quality_of_life"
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

stopifnot(all(c(outcome, predictors) %in% names(dat)))
stopifnot(!anyNA(dat[c(outcome, predictors)]))
stopifnot(all(dat[[outcome]] == as.integer(dat$well_being < 13)))

y <- dat[[outcome]]

fit <- glm(
  reformulate(predictors, response = outcome),
  data = dat,
  family = binomial(link = "logit")
)
stopifnot(fit$converged)

# Conventional model-based covariance: inverse Fisher information.
glm_components <- function(model) {
  X <- model.matrix(model)
  mu <- fitted(model, type = "response")
  W <- mu * (1 - mu)
  bread <- solve(crossprod(X * sqrt(W)))
  list(X = X, mu = mu, W = W, bread = bread)
}

# HC3 sandwich covariance for a canonical-link logistic model:
# bread * sum_i [x_i x_i' (y_i-mu_i)^2 / (1-h_ii)^2] * bread.
logistic_hc3_cov <- function(model) {
  comp <- glm_components(model)
  X <- comp$X
  W <- comp$W
  bread <- comp$bread
  leverage <- W * rowSums((X %*% bread) * X)
  if (any(leverage >= 1)) stop("Leverage reached 1; HC3 denominator invalid")
  residual <- model$y - comp$mu
  adjusted_score <- X * (residual / (1 - leverage))
  bread %*% crossprod(adjusted_score) %*% bread
}

make_or_table <- function(model, covariance) {
  beta <- coef(model)
  se <- sqrt(diag(covariance))
  z <- beta / se
  p <- 2 * pnorm(abs(z), lower.tail = FALSE)
  crit <- qnorm(0.975)
  ci_low <- beta - crit * se
  ci_high <- beta + crit * se

  sds <- vapply(names(beta), function(term) {
    if (term == "(Intercept)") NA_real_ else sd(dat[[term]])
  }, numeric(1))

  data.frame(
    term = names(beta),
    B = unname(beta),
    SE = unname(se),
    z = unname(z),
    p = unname(p),
    OR = unname(exp(beta)),
    OR_CI_lower = unname(exp(ci_low)),
    OR_CI_upper = unname(exp(ci_high)),
    predictor_SD = unname(sds),
    B_per_SD = unname(beta * sds),
    SE_per_SD = unname(se * sds),
    OR_per_SD = unname(exp(beta * sds)),
    OR_per_SD_CI_lower = unname(exp(beta * sds - crit * se * sds)),
    OR_per_SD_CI_upper = unname(exp(beta * sds + crit * se * sds)),
    stringsAsFactors = FALSE
  )
}

conventional <- make_or_table(fit, vcov(fit))
robust <- make_or_table(fit, logistic_hc3_cov(fit))

conventional$Label <- unname(labels[conventional$term])
robust$Label <- unname(labels[robust$term])

keep <- function(x) {
  x <- x[x$term != "(Intercept)", ]
  rownames(x) <- NULL
  x
}
conventional_out <- keep(conventional)
robust_out <- keep(robust)

side_by_side <- data.frame(
  term = robust_out$term,
  Label = robust_out$Label,
  B = robust_out$B,
  SD = robust_out$predictor_SD,
  OR = robust_out$OR,
  Model_based_OR_CI_lower = conventional_out$OR_CI_lower,
  Model_based_OR_CI_upper = conventional_out$OR_CI_upper,
  Model_based_p = conventional_out$p,
  HC3_OR_CI_lower = robust_out$OR_CI_lower,
  HC3_OR_CI_upper = robust_out$OR_CI_upper,
  HC3_p = robust_out$p,
  OR_per_1SD = robust_out$OR_per_SD,
  HC3_OR_per_1SD_CI_lower = robust_out$OR_per_SD_CI_lower,
  HC3_OR_per_1SD_CI_upper = robust_out$OR_per_SD_CI_upper,
  stringsAsFactors = FALSE
)

# Descriptive and apparent in-sample performance only.
mu <- fitted(fit, type = "response")
y1 <- sum(y == 1)
y0 <- sum(y == 0)
auc <- (
  sum(rank(mu, ties.method = "average")[y == 1]) -
    y1 * (y1 + 1) / 2
) / (y1 * y0)

ll_model <- as.numeric(logLik(fit))
null_mu <- mean(y)
ll_null <- sum(y * log(null_mu) + (1 - y) * log(1 - null_mu))
cox_snell <- 1 - exp((2 / length(y)) * (ll_null - ll_model))
nagelkerke <- cox_snell / (1 - exp((2 / length(y)) * ll_null))

comp <- glm_components(fit)
leverage <- comp$W * rowSums((comp$X %*% comp$bread) * comp$X)

model_fit <- data.frame(
  Metric = c(
    "N", "Low well-being events (WHO-5 <13)", "Remaining participants",
    "Prevalence (%)", "Log-likelihood", "AIC", "BIC",
    "McFadden pseudo-R2", "Nagelkerke pseudo-R2",
    "Brier score", "Apparent AUC (in-sample)",
    "Accuracy at 0.5 threshold (in-sample)",
    "Minimum 1-hii (HC3 leverage denominator)",
    "Model converged"
  ),
  Value = c(
    nrow(dat), y1, y0, 100 * mean(y), ll_model, AIC(fit), BIC(fit),
    1 - ll_model / ll_null, nagelkerke, mean((y - mu)^2), auc,
    mean((mu >= 0.5) == y), min(1 - leverage), as.character(fit$converged)
  ),
  stringsAsFactors = FALSE
)

write.csv(
  robust_out,
  file.path(out_dir, "Logistic_OR_HC3_3914.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  side_by_side,
  file.path(out_dir, "Logistic_OR_ModelBased_vs_HC3_3914.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  model_fit,
  file.path(out_dir, "Logistic_Model_Fit_3914.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

wb <- createWorkbook(creator = "Wellbeing Study")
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

col_order <- c(
  "term", "Label", "B", "SE", "z", "p", "OR", "OR_CI_lower", "OR_CI_upper",
  "predictor_SD", "B_per_SD", "SE_per_SD", "OR_per_SD",
  "OR_per_SD_CI_lower", "OR_per_SD_CI_upper"
)
add_sheet(
  wb, "OR_HC3", robust_out[, col_order],
  widths = c(30, 48, 12, 12, 11, 13, 12, 12, 12, 13, 12, 12, 12, 16, 16),
  decimal_cols = c(3:9, 10:15), p_cols = 6
)
add_sheet(
  wb, "OR_Model_Based", conventional_out[, col_order],
  widths = c(30, 48, 12, 12, 11, 13, 12, 12, 12, 13, 12, 12, 12, 16, 16),
  decimal_cols = c(3:9, 10:15), p_cols = 6
)
add_sheet(
  wb, "OR_Side_by_Side", side_by_side,
  widths = c(30, 48, 12, 11, 12, 16, 16, 14, 16, 16, 13, 13, 18, 18),
  decimal_cols = c(3:5, 12), p_cols = c(8, 11)
)
add_sheet(
  wb, "Model_Fit", model_fit,
  widths = c(48, 28), decimal_cols = 2
)

notes <- data.frame(
  Item = c(
    "Outcome", "Low well-being definition", "Sample",
    "Predictors", "Model", "Model-based covariance", "HC3 covariance",
    "OR scale", "Standardised OR", "Performance metrics"
  ),
  Definition = c(
    "WHO-5 raw total score (0–25) dichotomised at <13.",
    "low_wellbeing = 1 when well_being < 13 (raw score ≤12), 0 otherwise; verified for all 3,914 records.",
    "Primary complete-case analysis sample, N = 3,914; no missing values in outcome or predictors.",
    paste(labels[predictors], collapse = "; "),
    "Unpenalised logistic regression with logit link and intercept; same nine predictors retained by LASSO 1-SE rule in the continuous hierarchical model.",
    "Inverse Fisher information (standard maximum-likelihood covariance).",
    "HC3 heteroskedasticity-consistent sandwich covariance using squared response residuals and leverage adjustment (1-h_ii)^2.",
    "Exponentiated unstandardised logistic coefficient; per one-unit increase on the predictor's original scale.",
    "Exponentiated coefficient multiplied by the predictor's sample SD; expresses association per one-SD higher predictor.",
    "Brier score, apparent AUC and accuracy are in-sample descriptive values, not external-validation estimates of predictive performance."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(34, 115))

workbook_path <- file.path(out_dir, "Logistic_Low_Wellbeing_3914.xlsx")
saveWorkbook(wb, workbook_path, overwrite = TRUE)

cat("N =", nrow(dat), "events =", y1, "non-events =", y0,
    "prevalence =", sprintf("%.2f%%", 100 * mean(y)), "\n")
print(model_fit, digits = 5, row.names = FALSE)
cat("\nHC3 logistic results:\n")
print(
  side_by_side[, c(
    "Label", "OR", "HC3_OR_CI_lower", "HC3_OR_CI_upper", "HC3_p",
    "OR_per_1SD", "HC3_OR_per_1SD_CI_lower", "HC3_OR_per_1SD_CI_upper"
  )],
  digits = 5,
  row.names = FALSE
)
cat("\nWorkbook:", workbook_path, "\n")

# =============================================================================
# Section 3: sensitivity_excluding_eq5d_simple_3914.R
# =============================================================================
suppressPackageStartupMessages(library(openxlsx))

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
input <- paste0(
  paste0(file.path(.wellbeing_data_dir, "4087_analysis_dataset"), "/"),
  "Wellbeing_Primary_3914_Analysis_Data.csv"
)
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 3914L)
stopifnot(all(dat$low_wellbeing == as.integer(dat$well_being < 13)))

outcome <- "well_being"
blocks <- list(
  "Predisposing" = c("neuroticism", "self_efficacy", "family_social_status"),
  "Enabling" = c(
    "perceived_social_support", "family_health_score",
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
    Analysis = "Sensitivity: excluded EQ-5D-5L; fixed other 8 predictors",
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
  file.path(out_dir, "Hierarchical_OLS_Model_Summary_3914.csv"),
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
  file.path(out_dir, "Hierarchical_OLS_Final_HC3_3914.csv"),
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
  file.path(out_dir, "Logistic_OR_HC3_3914.csv"),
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
  file.path(out_dir, "Sensitivity_EQ5D_Excluded_OLS_Summary_3914.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv(
  logit_comp,
  file.path(out_dir, "Sensitivity_EQ5D_Excluded_Logistic_Comparison_3914.csv"),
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

wb <- createWorkbook(creator = "Wellbeing Study")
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
    "Same primary complete-case sample, N = 3,914.",
    "EQ-5D-5L removed; LASSO was not rerun and the other eight LASSO-selected predictors were held fixed.",
    paste(labels[logit_vars], collapse = "; "),
    "Three nested OLS models in the same Andersen order, with HC3 covariance and nested R-squared changes.",
    "Unpenalised logistic model with all eight predictors and HC3 sandwich covariance.",
    "WHO-5 raw score <13; 1,403 events."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(36, 115))

workbook_path <- file.path(out_dir, "Sensitivity_EQ5D_Excluded_3914.xlsx")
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

# =============================================================================
# Section 4: background_ols_sensitivity_3914.R
# =============================================================================
suppressPackageStartupMessages(library(openxlsx))

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
input <- paste0(
  paste0(file.path(.wellbeing_data_dir, "4087_analysis_dataset"), "/"),
  "Wellbeing_Primary_3914_Analysis_Data.csv"
)
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 3914L)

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
  "perceived_social_support", "family_health_score",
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
  file.path(out_dir, "Sensitivity_Background_OLS_Model_Summary_3914.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv(
  final_coef,
  file.path(out_dir, "Sensitivity_Background_OLS_Final_HC3_3914.csv"),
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

wb <- createWorkbook(creator = "Wellbeing Study")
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
    "Primary complete-case sample, N = 3,914.",
    "Continuous WHO-5 raw total score (0–25).",
    paste(labels[colnames(X_bg)[-1]], collapse = "; "),
    "Predisposing: neuroticism, self-efficacy, perceived family social status. Enabling: perceived social support, family health, neighbourhood relationships. Need: sleep quality, loneliness, EQ-5D-5L.",
    "Model S0 = demographic/lifestyle background only; S1 = + Predisposing; S2 = + Enabling; S3 = + Need. The three Andersen modules are added sequentially after the background baseline.",
    "HC3 heteroskedasticity-consistent covariance for all coefficient tests and block Wald tests.",
    "Cumulative R-squared and adjusted R-squared; Delta values compare each model with the immediately preceding nested model. S0 reports the overall background model test.",
    "Per-coefficient VIF computed from the inverse correlation matrix of all non-intercept model columns."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(34, 120))

workbook_path <- file.path(
  out_dir, "Sensitivity_Demographic_Background_OLS_3914.xlsx"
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

# =============================================================================
# Section 5: sleep_exclusion_comparison_4087.R
# =============================================================================
suppressPackageStartupMessages(library(openxlsx))

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
input <- paste0(
  paste0(file.path(.wellbeing_data_dir, "4087_analysis_dataset"), "/"),
  "Wellbeing_Sensitivity_MI_4087_Data.csv"
)
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 4087L)

dat$group <- factor(
  ifelse(is.na(dat$sleep_quality), "Excluded", "Included"),
  levels = c("Included", "Excluded")
)
stopifnot(
  sum(dat$group == "Included") == 3914L,
  sum(dat$group == "Excluded") == 173L
)

continuous_specs <- list(
  age = "Age in 2022 (years)",
  well_being = "WHO-5 well-being total score"
)

categorical_specs <- list(
  age_ge70 = list(
    label = "Age group",
    values = as.integer(dat$age >= 70),
    levels = c("60–69 years", "≥70 years"),
    codes = c(0, 1)
  ),
  gender = list(
    label = "Sex",
    values = dat$gender,
    levels = c("Male", "Female"),
    codes = c(0, 1)
  ),
  region = list(
    label = "Region",
    values = dat$region,
    levels = c("Eastern China", "Central China", "Western China", "Northeast China"),
    codes = c(0, 1, 2, 3)
  ),
  residence_code = list(
    label = "Residence",
    values = dat$residence_code,
    levels = c("Rural", "Urban"),
    codes = c(0, 1)
  ),
  marital_status = list(
    label = "Marital status",
    values = dat$marital_status,
    levels = c("Unmarried/divorced/widowed", "Married"),
    codes = c(0, 1)
  ),
  number_of_children = list(
    label = "Number of children",
    values = dat$number_of_children,
    levels = c("No children", "One", "Two or more"),
    codes = c(0, 1, 2)
  ),
  smoking_status = list(
    label = "Smoking status",
    values = dat$smoking_status,
    levels = c("No or former", "Current"),
    codes = c(0, 1)
  ),
  alcohol_intake = list(
    label = "Alcohol intake",
    values = dat$alcohol_intake,
    levels = c("No or former", "Current"),
    codes = c(0, 1)
  ),
  household_income = list(
    label = "Monthly household income per capita",
    values = dat$household_income,
    levels = c("≤3,000 RMB", "3,001–5,000 RMB", "≥5,001 RMB"),
    codes = c(1, 2, 3)
  ),
  disease_count = list(
    label = "Number of chronic diseases",
    values = dat$disease_count,
    levels = c("No chronic diseases", "One", "Two or more"),
    codes = c(0, 1, 2)
  )
)

# Continuous univariate comparisons: Welch t-test and rank-based check.
continuous_rows <- list()
for (var in names(continuous_specs)) {
  x_in <- dat[[var]][dat$group == "Included"]
  x_ex <- dat[[var]][dat$group == "Excluded"]
  tt <- t.test(x_in, x_ex, var.equal = FALSE)
  wt <- suppressWarnings(wilcox.test(x_in, x_ex, exact = FALSE))
  pooled_sd <- sqrt((var(x_in) + var(x_ex)) / 2)
  continuous_rows[[var]] <- data.frame(
    Variable = var,
    Label = continuous_specs[[var]],
    Included_N = length(x_in),
    Included_Mean = mean(x_in),
    Included_SD = sd(x_in),
    Included_Median = median(x_in),
    Included_Q1 = unname(quantile(x_in, 0.25)),
    Included_Q3 = unname(quantile(x_in, 0.75)),
    Excluded_N = length(x_ex),
    Excluded_Mean = mean(x_ex),
    Excluded_SD = sd(x_ex),
    Excluded_Median = median(x_ex),
    Excluded_Q1 = unname(quantile(x_ex, 0.25)),
    Excluded_Q3 = unname(quantile(x_ex, 0.75)),
    Mean_difference_Excluded_minus_Included = mean(x_ex) - mean(x_in),
    SMD = (mean(x_ex) - mean(x_in)) / pooled_sd,
    Welch_t = unname(tt$statistic),
    Welch_df = unname(tt$parameter),
    Welch_p = tt$p.value,
    Mann_Whitney_W = unname(wt$statistic),
    Mann_Whitney_p = wt$p.value,
    stringsAsFactors = FALSE
  )
}
continuous_df <- do.call(rbind, continuous_rows)
rownames(continuous_df) <- NULL

# Categorical comparisons: Pearson chi-square; Fisher only when expected counts
# are sparse. Cramér's V and per-level SMDs quantify practical imbalance.
categorical_rows <- list()
frequency_rows <- list()

for (var in names(categorical_specs)) {
  spec <- categorical_specs[[var]]
  g <- dat$group
  value <- spec$values
  tab <- table(g, factor(value, levels = spec$codes))
  expected <- suppressWarnings(chisq.test(tab, correct = FALSE)$expected)
  sparse <- any(expected < 5)

  if (!sparse) {
    test <- suppressWarnings(chisq.test(tab, correct = FALSE))
    test_name <- "Pearson chi-square"
    stat <- unname(test$statistic)
    pval <- test$p.value
    cramer_v <- sqrt(stat / (sum(tab) * (min(nrow(tab), ncol(tab)) - 1)))
  } else if (ncol(tab) == 2L) {
    test <- fisher.test(tab)
    test_name <- "Fisher exact"
    stat <- NA_real_
    pval <- test$p.value
    cramer_v <- NA_real_
  } else {
    test <- fisher.test(tab, simulate.p.value = TRUE, B = 100000)
    test_name <- "Fisher exact (Monte Carlo, B=100000)"
    stat <- NA_real_
    pval <- test$p.value
    cramer_v <- NA_real_
  }

  categorical_rows[[var]] <- data.frame(
    Variable = var,
    Label = spec$label,
    Levels = length(spec$codes),
    Test = test_name,
    Statistic = stat,
    df = if (!sparse) ncol(tab) - 1L else NA_integer_,
    p = pval,
    Cramers_V = cramer_v,
    Sparse_expected_cells = sparse,
    stringsAsFactors = FALSE
  )

  n_by_group <- rowSums(tab)
  for (j in seq_along(spec$codes)) {
    n_in <- tab["Included", j]
    n_ex <- tab["Excluded", j]
    p_in <- n_in / n_by_group[["Included"]]
    p_ex <- n_ex / n_by_group[["Excluded"]]
    pooled_prop_sd <- sqrt((p_in * (1 - p_in) + p_ex * (1 - p_ex)) / 2)
    smd <- if (pooled_prop_sd > 0) (p_ex - p_in) / pooled_prop_sd else NA_real_
    frequency_rows[[paste(var, j, sep = "_")]] <- data.frame(
      Variable = var,
      Label = spec$label,
      Level_code = spec$codes[j],
      Level = spec$levels[j],
      Included_n = n_in,
      Included_percent = 100 * p_in,
      Excluded_n = n_ex,
      Excluded_percent = 100 * p_ex,
      SMD = smd,
      stringsAsFactors = FALSE
    )
  }
}

categorical_df <- do.call(rbind, categorical_rows)
rownames(categorical_df) <- NULL
frequency_df <- do.call(rbind, frequency_rows)
rownames(frequency_df) <- NULL

# Compact manuscript-facing balance table.
fmt_p <- function(p) {
  ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
}

manuscript_rows <- list()
add_row <- function(characteristic = "", category = "", included = "",
                    excluded = "", test_statistic = "", p_value = "",
                    effect_size = "", row_type = "level") {
  manuscript_rows[[length(manuscript_rows) + 1L]] <<- data.frame(
    Characteristic = characteristic,
    Category = category,
    `Primary analysis group (n = 3,914)` = included,
    `Sleep-data exclusion group (n = 173)` = excluded,
    `Test statistic` = test_statistic,
    `P value` = p_value,
    `Effect size` = effect_size,
    row_type = row_type,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}
add_continuous <- function(var, display_label) {
  r <- continuous_df[continuous_df$Variable == var, ]
  add_row(
    characteristic = display_label,
    category = "Mean (SD)",
    included = sprintf("%.2f (%.2f)", r$Included_Mean, r$Included_SD),
    excluded = sprintf("%.2f (%.2f)", r$Excluded_Mean, r$Excluded_SD),
    test_statistic = sprintf("Welch t = %.3f", r$Welch_t),
    p_value = fmt_p(r$Welch_p),
    effect_size = sprintf("SMD = %.3f", r$SMD)
  )
}
add_categorical <- function(var, display_label = NULL) {
  cr <- categorical_df[categorical_df$Variable == var, ]
  fs <- frequency_df[frequency_df$Variable == var, ]
  if (is.null(display_label)) display_label <- cr$Label
  statistic_text <- if (is.na(cr$Statistic)) {
    cr$Test
  } else {
    sprintf("χ²(%d) = %.3f", cr$df, cr$Statistic)
  }
  add_row(
    characteristic = display_label,
    test_statistic = statistic_text,
    p_value = fmt_p(cr$p),
    effect_size = sprintf("V = %.3f", cr$Cramers_V),
    row_type = "group"
  )
  for (j in seq_len(nrow(fs))) {
    add_row(
      category = fs$Level[j],
      included = sprintf("%d (%.1f%%)", fs$Included_n[j], fs$Included_percent[j]),
      excluded = sprintf("%d (%.1f%%)", fs$Excluded_n[j], fs$Excluded_percent[j])
    )
  }
}

add_row(characteristic = "Demographic and lifestyle characteristics",
        row_type = "section")
add_continuous("age", "Age, years")
add_categorical("age_ge70", "Age group")
add_categorical("gender", "Sex")
add_categorical("region", "Region")
add_categorical("residence_code", "Residence")
add_categorical("marital_status", "Marital status")
add_categorical("number_of_children", "Number of children")
add_categorical("smoking_status", "Smoking status")
add_categorical("alcohol_intake", "Alcohol intake")
add_row(characteristic = "Additional baseline and outcome characteristics",
        row_type = "section")
add_categorical("household_income", "Monthly household income per capita")
add_categorical("disease_count", "Number of chronic diseases")
add_continuous("well_being", "WHO-5 well-being total score")

manuscript_df <- do.call(rbind, manuscript_rows)
row_types <- manuscript_df$row_type
manuscript_df$row_type <- NULL
rownames(manuscript_df) <- NULL

summary_df <- data.frame(
  Item = c(
    "Total screened cohort", "Included in primary complete-case analysis",
    "Excluded because sleep efficiency/quality could not be reliably computed",
    "Excluded percentage", "Included percentage",
    "Included group used in comparison", "Excluded group used in comparison",
    "Purpose", "Interpretation rule"
  ),
  Value = c(
    4087, 3914, 173, "4.23%", "95.77%",
    "sleep_quality is not missing (n = 3,914)",
    "sleep_quality is missing because hours in bed or sleep efficiency was invalid (n = 173)",
    "Assess whether participants excluded for unreliable sleep-efficiency/quality data differ from the included primary sample.",
    "Balance diagnostics for selection bias; prioritize effect sizes (SMD/Cramér's V) over P-values because the excluded group is small."
  ),
  stringsAsFactors = FALSE
)

write.csv(
  continuous_df,
  file.path(out_dir, "Sleep_Excluded_vs_Included_Continuous_4087.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv(
  categorical_df,
  file.path(out_dir, "Sleep_Excluded_vs_Included_Categorical_Tests_4087.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv(
  frequency_df,
  file.path(out_dir, "Sleep_Excluded_vs_Included_Frequencies_4087.csv"),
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

wb <- createWorkbook(creator = "Wellbeing Study")
addWorksheet(wb, "Manuscript_Table", gridLines = FALSE)
writeData(
  wb, "Manuscript_Table", manuscript_df,
  headerStyle = header_style, keepNA = FALSE
)
setColWidths(wb, "Manuscript_Table", cols = 1:7,
             widths = c(42, 32, 27, 29, 22, 12, 16))
group_rows <- which(row_types %in% c("group"))
section_rows <- which(row_types == "section")
level_rows <- which(row_types == "level")
if (length(level_rows)) {
  addStyle(wb, "Manuscript_Table",
           createStyle(indent = 1),
           rows = level_rows + 1L, cols = 2, stack = TRUE, gridExpand = TRUE)
}
if (length(group_rows)) {
  addStyle(wb, "Manuscript_Table",
           createStyle(textDecoration = "bold"),
           rows = group_rows + 1L, cols = 1:7, stack = TRUE, gridExpand = TRUE)
}
if (length(section_rows)) {
  addStyle(wb, "Manuscript_Table",
           createStyle(textDecoration = "bold", fgFill = "#EAF0F6"),
           rows = section_rows + 1L, cols = 1:7, stack = TRUE, gridExpand = TRUE)
}
add_sheet(
  wb, "Summary", summary_df, widths = c(62, 110)
)
add_sheet(
  wb, "Continuous_Tests", continuous_df,
  widths = c(18, 34, 10, 14, 12, 14, 12, 12, 10, 14, 12, 14, 12, 12,
             22, 10, 12, 12, 12, 15, 15, 15),
  decimal_cols = c(4:5, 7:8, 10:11, 13:14, 15:18, 20), p_cols = c(19, 21)
)
add_sheet(
  wb, "Categorical_Tests", categorical_df,
  widths = c(26, 38, 8, 34, 12, 8, 14, 12, 22),
  decimal_cols = c(5, 8), p_cols = 7
)
add_sheet(
  wb, "Frequency_Table", frequency_df,
  widths = c(26, 38, 12, 32, 12, 16, 12, 16, 10),
  decimal_cols = c(6, 8, 9)
)
notes <- data.frame(
  Item = c(
    "Cohort", "Exclusion reason", "Continuous tests",
    "Categorical tests", "Effect sizes",
    "Interpretation"
  ),
  Definition = c(
    "PBICR-2022 participants aged ≥60 years after the prespecified screening steps (N = 4,087).",
    "173 records had missing sleep_quality because hours in bed (<3 or >16 hours) or sleep efficiency (>100%) could not be reliably computed.",
    "Welch unequal-variance t-test plus Wilcoxon rank-sum sensitivity check; mean difference is Excluded minus Included.",
    "Pearson chi-square with no continuity correction; Fisher exact test when any expected cell count was below 5.",
    "Standardized mean difference for continuous and binary/categorical levels; Cramér's V for overall categorical association.",
    "These are exploratory baseline-balance diagnostics, not tests proving missing completely at random or no selection bias."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(28, 115))

workbook_path <- file.path(
  out_dir, "Sensitivity_Sleep_Excluded_vs_Included_Univariate_4087.xlsx"
)
saveWorkbook(wb, workbook_path, overwrite = TRUE)

cat("Sleep-related exclusion comparison complete.\n")
cat("Included:", sum(dat$group == "Included"),
    "Excluded:", sum(dat$group == "Excluded"), "\n\n")
cat("Continuous tests:\n")
print(
  continuous_df[, c(
    "Label", "Included_Mean", "Included_SD", "Excluded_Mean", "Excluded_SD",
    "SMD", "Welch_p", "Mann_Whitney_p"
  )],
  digits = 5, row.names = FALSE
)
cat("\nCategorical tests:\n")
print(
  categorical_df[, c("Label", "Test", "p", "Cramers_V")],
  digits = 5, row.names = FALSE
)
cat("\nWorkbook:", workbook_path, "\n")

# =============================================================================
# Section 6: mi50_pool_ols_logistic_4087.R
# =============================================================================
suppressPackageStartupMessages(library(openxlsx))

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
mi_dir <- file.path(out_dir, "mi50")
completed_dir <- file.path(root, "work", "mi50_completed")
M <- 50L

labels <- c(
  extraversion = "Extraversion (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  conscientiousness = "Conscientiousness (BFI-10)",
  neuroticism = "Neuroticism (BFI-10)",
  openness = "Openness (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

prop <- read.csv(
  file.path(mi_dir, "MI50_LASSO_Selection_Proportions_4087.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
selected_terms <- prop$variable[prop$selected_proportion >= 0.80]
stopifnot(length(selected_terms) == 12L)
stopifnot(all(selected_terms %in% names(labels)))

psych_candidates <- c(
  "extraversion", "agreeableness", "conscientiousness", "neuroticism",
  "openness", "self_efficacy", "family_social_status"
)
enabling_candidates <- c(
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships"
)
need_candidates <- c(
  "sleep_quality", "loneliness_score", "quality_of_life"
)

blocks <- list(
  Predisposing = intersect(psych_candidates, selected_terms),
  Enabling = intersect(enabling_candidates, selected_terms),
  Need = intersect(need_candidates, selected_terms)
)
stopifnot(
  length(blocks$Predisposing) == 6L,
  length(blocks$Enabling) == 3L,
  length(blocks$Need) == 3L,
  setequal(unlist(blocks), selected_terms)
)

cumulative <- list(
  "Model 1: Predisposing" = blocks$Predisposing,
  "Model 2: + Enabling" = c(blocks$Predisposing, blocks$Enabling),
  "Model 3: + Need" = c(blocks$Predisposing, blocks$Enabling, blocks$Need)
)
added <- list(
  "Model 1: Predisposing" = blocks$Predisposing,
  "Model 2: + Enabling" = blocks$Enabling,
  "Model 3: + Need" = blocks$Need
)

fit_ols_hc3 <- function(X, y) {
  fit <- lm.fit(X, y)
  stopifnot(fit$rank == ncol(X))
  beta <- fit$coefficients
  e <- fit$residuals
  n <- nrow(X)
  p <- ncol(X)
  bread <- solve(crossprod(X))
  h <- rowSums((X %*% bread) * X)
  vc <- bread %*% crossprod(X * (e / (1 - h))) %*% bread
  rss <- sum(e^2)
  tss <- sum((y - mean(y))^2)
  r2 <- 1 - rss / tss
  adj <- 1 - (1 - r2) * (n - 1) / (n - p)
  list(
    beta = beta, vcov = vc, r2 = r2, adj = adj, rss = rss,
    df = n - p, rank = p, n = n
  )
}

robust_wald <- function(fit, terms) {
  idx <- match(terms, names(fit$beta))
  b <- fit$beta[idx]
  V <- fit$vcov[idx, idx, drop = FALSE]
  stat <- as.numeric(t(b) %*% solve(V) %*% b) / length(idx)
  c(
    F = stat, df1 = length(idx), df2 = fit$df,
    p = pf(stat, length(idx), fit$df, lower.tail = FALSE)
  )
}

glm_hc3_cov <- function(model) {
  X <- model.matrix(model)
  mu <- fitted(model, type = "response")
  W <- mu * (1 - mu)
  bread <- solve(crossprod(X * sqrt(W)))
  h <- W * rowSums((X %*% bread) * X)
  stopifnot(all(h < 1))
  residual <- model$y - mu
  bread %*% crossprod(X * (residual / (1 - h))) %*% bread
}

# Rubin pooling with Barnard-Rubin degrees of freedom.
pool_rubin <- function(est, var, df_complete) {
  m <- length(est)
  qbar <- mean(est)
  ubar <- mean(var)
  between <- var(est)
  total <- ubar + (1 + 1 / m) * between
  fmi <- ((1 + 1 / m) * between) / total
  lambda <- fmi
  df_old <- if (lambda <= 1e-14) Inf else (m - 1) / lambda^2
  df_com <- df_complete * (df_complete + 1) / (df_complete + 3) * (1 - lambda)
  df <- if (is.infinite(df_old)) df_com else (df_old * df_com) / (df_old + df_com)
  se <- sqrt(total)
  stat <- qbar / se
  p <- 2 * pt(abs(stat), df = df, lower.tail = FALSE)
  crit <- qt(0.975, df = df)
  c(
    estimate = qbar, within_variance = ubar, between_variance = between,
    total_variance = total, SE = se, df = df, statistic = stat, p = p,
    CI_lower = qbar - crit * se, CI_upper = qbar + crit * se, FMI = fmi
  )
}

model_names <- names(cumulative)
ols_est <- setNames(lapply(model_names, function(nm) {
  matrix(NA_real_, M, length(cumulative[[nm]]) + 1L,
         dimnames = list(NULL, c("(Intercept)", cumulative[[nm]])))
}), model_names)
ols_var <- ols_est
ols_est_std <- ols_est
ols_var_std <- ols_est

fit_summary_rows <- list()
vif_rows <- list()
logit_est <- matrix(NA_real_, M, length(selected_terms) + 1L,
                    dimnames = list(NULL, c("(Intercept)", selected_terms)))
logit_var <- logit_est
logit_est_std <- matrix(NA_real_, M, length(selected_terms),
                        dimnames = list(NULL, selected_terms))
logit_var_std <- logit_est_std
logit_fit_rows <- list()

for (m in seq_len(M)) {
  dat <- read.csv(
    file.path(completed_dir, sprintf("Completed_m%02d.csv", m)),
    check.names = FALSE, fileEncoding = "UTF-8-BOM"
  )
  stopifnot(nrow(dat) == 4087L)
  y <- dat$well_being
  y_sd <- sd(y)

  prev_r2 <- 0
  prev_adj <- 0
  prev_rss <- sum((y - mean(y))^2)
  prev_params <- 0

  for (k in seq_along(model_names)) {
    nm <- model_names[k]
    vars <- cumulative[[nm]]
    X <- cbind(1, as.matrix(dat[vars]))
    colnames(X) <- c("(Intercept)", vars)
    fit <- fit_ols_hc3(X, y)
    ols_est[[nm]][m, ] <- fit$beta
    ols_var[[nm]][m, ] <- diag(fit$vcov)

    scale_vec <- c(0, vapply(vars, function(v) sd(dat[[v]]) / y_sd, numeric(1)))
    std_beta <- fit$beta * scale_vec
    std_var <- diag(fit$vcov) * scale_vec^2
    std_beta[1] <- NA_real_
    std_var[1] <- NA_real_
    ols_est_std[[nm]][m, ] <- std_beta
    ols_var_std[[nm]][m, ] <- std_var

    params <- length(vars)
    if (prev_params == 0) {
      f_change <- ((prev_rss - fit$rss) / params) / (fit$rss / fit$df)
      p_change <- pf(f_change, params, fit$df, lower.tail = FALSE)
    } else {
      df1 <- params - prev_params
      f_change <- ((prev_rss - fit$rss) / df1) / (fit$rss / fit$df)
      p_change <- pf(f_change, df1, fit$df, lower.tail = FALSE)
    }
    wald <- robust_wald(fit, added[[nm]])

    fit_summary_rows[[length(fit_summary_rows) + 1L]] <- data.frame(
      imputation = m, model = nm, N = fit$n,
      R2 = fit$r2, Adjusted_R2 = fit$adj,
      Delta_R2 = fit$r2 - prev_r2,
      Delta_Adjusted_R2 = fit$adj - prev_adj,
      OLS_F_change = f_change, OLS_p_change = p_change,
      HC3_Wald_F = unname(wald["F"]),
      HC3_p_change = unname(wald["p"]),
      stringsAsFactors = FALSE
    )
    prev_r2 <- fit$r2
    prev_adj <- fit$adj
    prev_rss <- fit$rss
    prev_params <- params
  }

  Xf <- cbind(1, as.matrix(dat[selected_terms]))
  vifs <- diag(solve(cor(Xf[, -1, drop = FALSE])))
  vif_rows[[m]] <- data.frame(
    imputation = m, variable = names(vifs), VIF = unname(vifs),
    stringsAsFactors = FALSE
  )

  dat$low_wellbeing <- as.integer(dat$well_being < 13)
  logit_formula <- reformulate(selected_terms, response = "low_wellbeing")
  logit_fit <- glm(logit_formula, data = dat, family = binomial(link = "logit"))
  stopifnot(logit_fit$converged)
  beta <- coef(logit_fit)
  V <- glm_hc3_cov(logit_fit)
  logit_est[m, names(beta)] <- beta
  logit_var[m, names(beta)] <- diag(V)

  sds <- vapply(selected_terms, function(v) sd(dat[[v]]), numeric(1))
  beta_std <- beta[selected_terms] * sds
  var_std <- diag(V)[selected_terms] * sds^2
  logit_est_std[m, ] <- beta_std
  logit_var_std[m, ] <- var_std

  mu <- fitted(logit_fit, type = "response")
  ylog <- dat$low_wellbeing
  y1 <- sum(ylog == 1)
  y0 <- sum(ylog == 0)
  auc <- (
    sum(rank(mu, ties.method = "average")[ylog == 1]) - y1 * (y1 + 1) / 2
  ) / (y1 * y0)
  ll <- as.numeric(logLik(logit_fit))
  mu0 <- mean(ylog)
  ll0 <- sum(ylog * log(mu0) + (1 - ylog) * log(1 - mu0))
  cox_snell <- 1 - exp((2 / length(ylog)) * (ll0 - ll))
  nagelkerke <- cox_snell / (1 - exp((2 / length(ylog)) * ll0))
  logit_fit_rows[[m]] <- data.frame(
    imputation = m, N = length(ylog), events = y1,
    McFadden_R2 = 1 - ll / ll0, Nagelkerke_R2 = nagelkerke,
    Brier_score = mean((ylog - mu)^2), AUC = auc,
    Accuracy_0_5 = mean((mu >= 0.5) == ylog),
    stringsAsFactors = FALSE
  )
}

fit_summary <- do.call(rbind, fit_summary_rows)
vif_all <- do.call(rbind, vif_rows)
logit_fit_summary <- do.call(rbind, logit_fit_rows)

summarize_by_model <- function(df, group_col, cols) {
  out <- list()
  for (nm in unique(df[[group_col]])) {
    sub <- df[df[[group_col]] == nm, ]
    row <- data.frame(Model = nm, stringsAsFactors = FALSE)
    for (col in cols) {
      row[[paste0(col, "_mean")]] <- mean(sub[[col]])
      row[[paste0(col, "_median")]] <- median(sub[[col]])
      row[[paste0(col, "_min")]] <- min(sub[[col]])
      row[[paste0(col, "_max")]] <- max(sub[[col]])
    }
    out[[nm]] <- row
  }
  ans <- do.call(rbind, out)
  rownames(ans) <- NULL
  ans
}

ols_model_summary <- summarize_by_model(
  fit_summary, "model",
  c("R2", "Adjusted_R2", "Delta_R2", "Delta_Adjusted_R2",
    "HC3_Wald_F", "HC3_p_change")
)
ols_model_summary$Proportion_HC3_p_change_lt_0_05 <- vapply(
  ols_model_summary$Model,
  function(nm) mean(fit_summary$HC3_p_change[fit_summary$model == nm] < 0.05),
  numeric(1)
)

pool_ols_model <- function(nm, standardized = FALSE) {
  est <- if (standardized) ols_est_std[[nm]] else ols_est[[nm]]
  var <- if (standardized) ols_var_std[[nm]] else ols_var[[nm]]
  terms <- colnames(est)
  out <- list()
  for (j in seq_along(terms)) {
    if (is.na(est[1, j])) next
    pooled <- pool_rubin(est[, j], var[, j], 4087 - length(terms))
    out[[terms[j]]] <- data.frame(
      Model = nm, term = terms[j],
      Label = if (terms[j] == "(Intercept)") "(Intercept)" else unname(labels[terms[j]]),
      B = unname(pooled["estimate"]),
      SE = unname(pooled["SE"]),
      df = unname(pooled["df"]),
      t = unname(pooled["statistic"]),
      p = unname(pooled["p"]),
      CI_lower = unname(pooled["CI_lower"]),
      CI_upper = unname(pooled["CI_upper"]),
      FMI = unname(pooled["FMI"]),
      between_variance = unname(pooled["between_variance"]),
      stringsAsFactors = FALSE
    )
  }
  ans <- do.call(rbind, out)
  rownames(ans) <- NULL
  ans
}

ols_pooled_raw <- do.call(rbind, lapply(model_names, pool_ols_model, standardized = FALSE))
ols_pooled_std <- do.call(rbind, lapply(model_names, pool_ols_model, standardized = TRUE))

vif_summary <- do.call(rbind, lapply(split(vif_all, vif_all$variable), function(x) {
  data.frame(
    variable = x$variable[1], Label = unname(labels[x$variable[1]]),
    VIF_median = median(x$VIF), VIF_min = min(x$VIF), VIF_max = max(x$VIF),
    stringsAsFactors = FALSE
  )
}))
ols_pooled_raw <- merge(
  ols_pooled_raw, vif_summary,
  by.x = c("term", "Label"), by.y = c("variable", "Label"),
  all.x = TRUE, sort = FALSE
)
ols_pooled_std <- merge(
  ols_pooled_std, vif_summary,
  by.x = c("term", "Label"), by.y = c("variable", "Label"),
  all.x = TRUE, sort = FALSE
)

final_raw <- ols_pooled_raw[ols_pooled_raw$Model == "Model 3: + Need" &
                              ols_pooled_raw$term != "(Intercept)", ]
final_raw <- final_raw[match(selected_terms, final_raw$term), ]
final_std <- ols_pooled_std[ols_pooled_std$Model == "Model 3: + Need" &
                              ols_pooled_std$term != "(Intercept)", ]
final_std <- final_std[match(selected_terms, final_std$term), ]

# Pool logistic coefficients on log-OR scale, then exponentiate.
pool_logit_rows <- function(est_matrix, var_matrix, standardized = FALSE) {
  out <- list()
  for (term in colnames(est_matrix)) {
    if (term == "(Intercept)") next
    df_complete <- if (standardized) {
      4087 - (ncol(est_matrix) + 1L)
    } else {
      4087 - ncol(est_matrix)
    }
    pooled <- pool_rubin(est_matrix[, term], var_matrix[, term], df_complete)
    out[[term]] <- data.frame(
      term = term, Label = unname(labels[term]),
      log_OR = unname(pooled["estimate"]),
      SE_log_OR = unname(pooled["SE"]),
      df = unname(pooled["df"]),
      t = unname(pooled["statistic"]),
      p = unname(pooled["p"]),
      OR = exp(unname(pooled["estimate"])),
      OR_CI_lower = exp(unname(pooled["CI_lower"])),
      OR_CI_upper = exp(unname(pooled["CI_upper"])),
      FMI = unname(pooled["FMI"]),
      between_variance = unname(pooled["between_variance"]),
      stringsAsFactors = FALSE
    )
  }
  ans <- do.call(rbind, out)
  rownames(ans) <- NULL
  ans
}
logit_pooled_raw <- pool_logit_rows(logit_est, logit_var)
logit_pooled_std <- pool_logit_rows(logit_est_std, logit_var_std)
logit_pooled_raw <- logit_pooled_raw[match(selected_terms, logit_pooled_raw$term), ]
logit_pooled_std <- logit_pooled_std[match(selected_terms, logit_pooled_std$term), ]
names(logit_pooled_std)[names(logit_pooled_std) == "OR"] <- "OR_per_SD"
names(logit_pooled_std)[names(logit_pooled_std) == "OR_CI_lower"] <- "OR_per_SD_CI_lower"
names(logit_pooled_std)[names(logit_pooled_std) == "OR_CI_upper"] <- "OR_per_SD_CI_upper"

metrics <- c("McFadden_R2", "Nagelkerke_R2", "Brier_score", "AUC", "Accuracy_0_5")
logit_fit_summary_out <- do.call(rbind, lapply(metrics, function(metric) {
  vals <- logit_fit_summary[[metric]]
  data.frame(
    Metric = metric,
    mean = mean(vals),
    median = median(vals),
    min = min(vals),
    max = max(vals),
    stringsAsFactors = FALSE
  )
}))

# Compare with complete-case primary outputs.
cc_ols <- read.csv(
  file.path(out_dir, "Hierarchical_OLS_Final_HC3_3914.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
ols_compare <- merge(
  final_raw[, c("term", "Label", "B", "SE", "p", "CI_lower", "CI_upper", "FMI")],
  cc_ols[, c("term", "Label", "B", "HC3_SE", "p", "CI_lower", "CI_upper")],
  by = c("term", "Label"), all.x = TRUE, suffixes = c("_MI50", "_CompleteCase"),
  sort = FALSE
)
ols_compare <- ols_compare[match(selected_terms, ols_compare$term), ]

cc_logit <- read.csv(
  file.path(out_dir, "Logistic_OR_HC3_3914.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
logit_compare <- merge(
  logit_pooled_std[, c(
    "term", "Label", "OR_per_SD", "OR_per_SD_CI_lower",
    "OR_per_SD_CI_upper", "p", "FMI"
  )],
  cc_logit[, c(
    "term", "Label", "OR_per_SD", "OR_per_SD_CI_lower",
    "OR_per_SD_CI_upper", "p"
  )],
  by = c("term", "Label"), all.x = TRUE, suffixes = c("_MI50", "_CompleteCase"),
  sort = FALSE
)
logit_compare <- logit_compare[match(selected_terms, logit_compare$term), ]

write.csv(prop, file.path(mi_dir, "MI50_LASSO_Selection_Proportions_4087.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(final_raw, file.path(out_dir, "MI50_OLS_Final_Raw_Pooled_4087.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(final_std, file.path(out_dir, "MI50_OLS_Final_Standardized_Pooled_4087.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(logit_pooled_raw, file.path(out_dir, "MI50_Logistic_OR_Raw_Pooled_4087.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(logit_pooled_std, file.path(out_dir, "MI50_Logistic_OR_perSD_Pooled_4087.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(ols_model_summary, file.path(out_dir, "MI50_OLS_Model_R2_Summary_4087.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# Workbook.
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

wb <- createWorkbook(creator = "Wellbeing Study")
summary_df <- data.frame(
  Item = c(
    "Imputations", "Iterations", "MI seed", "Imputed variable",
    "Records analyzed", "Imputation method", "LASSO selection rule",
    "Selected threshold", "Selected variables",
    "Pooling", "HC3", "Outcome"
  ),
  Value = c(
    50, 20, 42, "bpsqi_s5_efficiency; sleep_quality derived by summing five components",
    4087, "Predictive mean matching (mice 3.20.0)",
    "Identical 10-fold sklearn LASSO in every completed dataset",
    "Selected proportion >= 0.80", paste(labels[selected_terms], collapse = "; "),
    "Rubin's rules with Barnard-Rubin degrees of freedom",
    "HC3 sandwich covariance computed within each imputation",
    "Continuous WHO-5 for hierarchical OLS; WHO-5 <13 for logistic"
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Summary", summary_df, widths = c(32, 120))
add_sheet(
  wb, "LASSO_Selection", prop,
  widths = c(30, 48, 12, 18, 22, 22, 22, 24, 16, 16),
  decimal_cols = c(4:10)
)
add_sheet(
  wb, "OLS_Model_Summary", ols_model_summary,
  widths = rep(18, ncol(ols_model_summary))
)
add_sheet(
  wb, "OLS_Final_Raw", final_raw,
  widths = c(28, 28, 44, 12, 12, 8, 11, 13, 12, 12, 12, 18, 12, 12, 12),
  decimal_cols = c(4:5, 7, 9:15), p_cols = 8
)
add_sheet(
  wb, "OLS_Final_Std", final_std,
  widths = c(28, 28, 44, 12, 12, 8, 11, 13, 12, 12, 12, 18, 12, 12, 12),
  decimal_cols = c(4:5, 7, 9:15), p_cols = 8
)
add_sheet(
  wb, "OLS_CC_vs_MI50", ols_compare,
  widths = c(30, 46, 12, 12, 12, 16, 16, 14, 12, 12, 13, 16, 16),
  decimal_cols = c(3:5, 9:11), p_cols = c(6, 12)
)
add_sheet(
  wb, "Logistic_OR_perSD", logit_pooled_std,
  widths = c(30, 46, 12, 12, 12, 12, 13, 12, 16, 16, 14, 18),
  decimal_cols = c(3:4, 8:9, 11:12), p_cols = 7
)
add_sheet(
  wb, "Logistic_Pooled_Raw", logit_pooled_raw,
  widths = c(30, 46, 12, 12, 12, 12, 13, 12, 16, 16, 14, 18),
  decimal_cols = c(3:4, 8:9, 11:12), p_cols = 7
)
add_sheet(
  wb, "Logistic_Fit_Summary", logit_fit_summary_out,
  widths = c(22, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16)
)
add_sheet(
  wb, "Logistic_CC_vs_MI50", logit_compare,
  widths = c(30, 46, 12, 16, 16, 13, 12, 12, 16, 16, 13),
  decimal_cols = c(3:5, 7:9), p_cols = c(6, 10)
)

notes <- data.frame(
  Item = c(
    "Missingness target", "Derived sleep score", "Imputation model",
    "MI-LASSO threshold", "Downstream model set", "Rubin pooling",
    "FMI", "R2 reporting", "Interpretation caveat"
  ),
  Definition = c(
    "Only bpsqi_s5_efficiency was incomplete (173/4,087); all other analysis variables were complete.",
    "sleep_quality = bpsqi_s1_quality + bpsqi_s2_latency + bpsqi_s3_duration + bpsqi_s4_disturbance + imputed bpsqi_s5_efficiency.",
    "PMM with all analysis predictors, WHO-5, and the four observed B-PSQI components; 50 imputations and 20 iterations.",
    "A variable entered downstream models if selected at lambda.1se in at least 80% of the 50 completed datasets.",
    "The selected set was held fixed across imputations: Predisposing, Enabling and Need blocks as shown in model summary.",
    "Scalar estimands were combined on the linear/log-odds scale using Rubin's rules with Barnard-Rubin degrees of freedom.",
    "Fraction of missing information from the between- and within-imputation variance components.",
    "Mean, median, minimum and maximum across the 50 completed analyses; R2 is not treated as one pooled regression coefficient.",
    "MI is a sensitivity analysis under a MAR-like assumption; invalid sleep-time records may not be missing at random."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(32, 118))

workbook_path <- file.path(out_dir, "MI50_LASSO_OLS_Logistic_4087.xlsx")
saveWorkbook(wb, workbook_path, overwrite = TRUE)

cat("MI50 pooled LASSO-OLS-logistic complete.\n")
cat("Selected variables:", paste(labels[selected_terms], collapse = "; "), "\n\n")
cat("OLS model summary:\n")
print(
  ols_model_summary[, c(
    "Model", "R2_mean", "R2_min", "R2_max", "Adjusted_R2_mean",
    "Delta_R2_mean", "Delta_R2_min", "Delta_R2_max",
    "Proportion_HC3_p_change_lt_0_05"
  )],
  digits = 5, row.names = FALSE
)
cat("\nOLS final raw pooled coefficients:\n")
print(
  final_raw[, c("Label", "B", "SE", "p", "CI_lower", "CI_upper", "FMI")],
  digits = 5, row.names = FALSE
)
cat("\nLogistic pooled OR per 1 SD:\n")
print(
  logit_pooled_std[, c(
    "Label", "OR_per_SD", "OR_per_SD_CI_lower",
    "OR_per_SD_CI_upper", "p", "FMI"
  )],
  digits = 5, row.names = FALSE
)
cat("\nWorkbook:", workbook_path, "\n")
