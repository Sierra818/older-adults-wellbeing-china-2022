# Consolidated from: 11_hierarchical_ols_4184.R, 12_logistic_regression_4184.R

# ----- 11_hierarchical_ols_4184.R -----
local({
#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(openxlsx)
  library(ragg)
})

root <- normalizePath(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
out_dir <- file.path(root, "outputs")
input <- file.path(root, "data", "analysis_dataset", "Wellbeing_Primary_4184_Analysis_Data.csv")

dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 4184L)

outcome <- "well_being"
y <- as.numeric(dat[[outcome]])
y_sd <- sd(y)

blocks <- list(
  "Predisposing" = c(
    "neuroticism", "self_efficacy", "family_social_status"
  ),
  "Enabling" = c(
    "perceived_social_support",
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

write.csv(summary_df, file.path(out_dir, "Hierarchical_OLS_Model_Summary_4184.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(final_out, file.path(out_dir, "Hierarchical_OLS_Final_HC3_4184.csv"),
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

wb <- createWorkbook(creator = "Codex")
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
    "Complete-case primary analysis sample, N = 4,184; no missing values in these variables.",
    "Neuroticism, self-efficacy, and perceived family social status.",
    "Model 1 plus perceived social support and neighbourhood relationships.",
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

workbook_path <- file.path(out_dir, "Hierarchical_OLS_4184.xlsx")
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

diag_stem <- file.path(out_dir, "Hierarchical_OLS_Diagnostics_4184")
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

})

# ----- 12_logistic_regression_4184.R -----
local({
#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(openxlsx))

root <- normalizePath(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
out_dir <- file.path(root, "outputs")
input <- file.path(root, "data", "analysis_dataset", "Wellbeing_Primary_4184_Analysis_Data.csv")

dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 4184L)

outcome <- "low_wellbeing"
predictors <- c(
  "neuroticism", "self_efficacy", "family_social_status",
  "perceived_social_support",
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
  file.path(out_dir, "Logistic_OR_HC3_4184.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  side_by_side,
  file.path(out_dir, "Logistic_OR_ModelBased_vs_HC3_4184.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  model_fit,
  file.path(out_dir, "Logistic_Model_Fit_4184.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

wb <- createWorkbook(creator = "Codex")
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
    "low_wellbeing = 1 when well_being < 13 (raw score ≤12), 0 otherwise; verified for all 4,184 records.",
    "Primary complete-case analysis sample, N = 4,184; no missing values in outcome or predictors.",
    paste(labels[predictors], collapse = "; "),
    "Unpenalised logistic regression with logit link and intercept; same eight predictors retained by the LASSO 1-SE rule for the continuous hierarchical model.",
    "Inverse Fisher information (standard maximum-likelihood covariance).",
    "HC3 heteroskedasticity-consistent sandwich covariance using squared response residuals and leverage adjustment (1-h_ii)^2.",
    "Exponentiated unstandardised logistic coefficient; per one-unit increase on the predictor's original scale.",
    "Exponentiated coefficient multiplied by the predictor's sample SD; expresses association per one-SD higher predictor.",
    "Brier score, apparent AUC and accuracy are in-sample descriptive values, not external-validation estimates of predictive performance."
  ),
  stringsAsFactors = FALSE
)
add_sheet(wb, "Methods_Notes", notes, widths = c(34, 115))

workbook_path <- file.path(out_dir, "Logistic_Low_Wellbeing_4184.xlsx")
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

})
