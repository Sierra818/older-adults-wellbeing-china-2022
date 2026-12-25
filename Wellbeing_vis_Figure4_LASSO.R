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

# Draw all main, sensitivity, and MI50 LASSO figures.

# --- Main two-panel LASSO ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
exclude_eq5d <- FALSE

if (exclude_eq5d) {
  out_dir <- file.path(root, "results", "sensitivity_excluding_eq5d")
  cv_file <- "Lasso_CV_Results_Excluding_EQ5D_3914.csv"
  meta_file <- "Lasso_Model_Metadata_Excluding_EQ5D_3914.csv"
  path_file <- "Lasso_Coefficient_Path_Excluding_EQ5D_3914.csv"
  figure_stem <- "Figure_LASSO_TwoPanel_Excluding_EQ5D_3914"
} else {
  out_dir <- file.path(root, "results")
  cv_file <- "Lasso_CV_Results_3914.csv"
  meta_file <- "Lasso_Model_Metadata_3914.csv"
  path_file <- "Lasso_Coefficient_Path_3914.csv"
  figure_stem <- "Figure_LASSO_TwoPanel_3914"
}

cv <- read.csv(file.path(out_dir, cv_file),
               check.names = FALSE, fileEncoding = "UTF-8-BOM")
meta <- read.csv(file.path(out_dir, meta_file),
                 check.names = FALSE, fileEncoding = "UTF-8-BOM")
path <- read.csv(file.path(out_dir, path_file),
                 check.names = FALSE, fileEncoding = "UTF-8-BOM")

meta_get <- function(key) {
  value <- meta$value[meta$item == key]
  if (!length(value)) stop("Missing metadata item: ", key)
  value[[1]]
}

lambda_min <- as.numeric(meta_get("lambda_min"))
lambda_1se <- as.numeric(meta_get("lambda_1se"))
n_min <- as.integer(meta_get("selected_at_lambda_min"))
n_1se <- as.integer(meta_get("selected_at_lambda_1se"))

cv <- cv[order(cv$log10_alpha), ]
wide <- reshape(
  path[, c("log10_alpha", "variable", "coefficient")],
  idvar = "log10_alpha",
  timevar = "variable",
  direction = "wide"
)
wide <- wide[order(wide$log10_alpha), ]
path_x <- wide$log10_alpha
path_matrix <- as.matrix(wide[, -1, drop = FALSE])
storage.mode(path_matrix) <- "double"
n_nonzero <- rowSums(abs(path_matrix) > 1e-10)

# Conventional R/glmnet-style top axis: number of nonzero coefficients at
# evenly spaced log10(lambda) positions. The top axis is denser than the
# bottom tick labels, while every count is taken from the actual fitted path.
bottom_positions <- seq(-3, 1, by = 1)
top_positions <- seq(-3, 1, by = 0.5)
top_index <- vapply(
  top_positions,
  function(pos) which.min(abs(path_x - pos)),
  integer(1)
)
top_counts <- n_nonzero[top_index]

palette <- hcl.colors(ncol(path_matrix), palette = "Dark 3")
palette <- adjustcolor(palette, alpha.f = 0.78)

draw_figure <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)

  par(
    mfrow = c(1, 2),
    mar = c(4.1, 4.25, 4.25, 1.05),
    oma = c(0, 0, 0, 0),
    mgp = c(2.35, 0.62, 0),
    tcl = -0.24,
    las = 1,
    family = "sans",
    cex.axis = 0.84,
    cex.lab = 0.95,
    xaxs = "i",
    yaxs = "i"
  )

  # Panel A: 10-fold cross-validation error.
  lower <- cv$cv_mse_mean - cv$cv_mse_se
  upper <- cv$cv_mse_mean + cv$cv_mse_se
  y_lim <- range(c(lower, upper))
  y_lim <- y_lim + c(-0.025, 0.03) * diff(y_lim)

  plot(
    cv$log10_alpha, cv$cv_mse_mean,
    type = "n",
    xlim = range(cv$log10_alpha),
    ylim = y_lim,
    xaxt = "n",
    yaxt = "n",
    xlab = expression(log[10](lambda)),
    ylab = "Mean squared error"
  )
  axis(1, at = bottom_positions)
  axis(2, at = seq(17, 33, by = 2), labels = FALSE, tcl = -0.12,
       lwd.ticks = 0.65)
  axis(2, at = seq(16, 34, by = 2))
  axis(3, at = cv$log10_alpha[top_index], labels = top_counts,
       line = 0.45, cex.axis = 0.78, tcl = -0.20)
  title("10-Fold Cross-Validation Error", line = 2.55, cex.main = 0.88,
        font.main = 2)
  mtext("(a)", side = 3, line = 2.40, adj = -0.19, cex = 0.96, font = 2)

  arrows(
    cv$log10_alpha, lower,
    cv$log10_alpha, upper,
    angle = 90, code = 3, length = 0.012,
    col = "#7C7C7C", lwd = 0.62
  )
  points(
    cv$log10_alpha, cv$cv_mse_mean,
    pch = 19, col = "#D7191C", cex = 0.52
  )
  abline(v = log10(lambda_min), col = "#4D4D4D", lty = 3, lwd = 1.0)
  abline(v = log10(lambda_1se), col = "#111111", lty = 2, lwd = 1.0)
  lambda_label_y <- y_lim[2] - 0.045 * diff(y_lim)
  text(
    log10(lambda_min) + 0.075, lambda_label_y,
    labels = expression(lambda[min]),
    adj = c(0, 0.5), cex = 0.80, col = "#4D4D4D"
  )
  text(
    log10(lambda_1se) + 0.075, lambda_label_y,
    labels = expression(lambda["1SE"]),
    adj = c(0, 0.5), cex = 0.80, col = "#111111"
  )

  # Panel B: full coefficient profile.
  y_limits <- range(path_matrix, na.rm = TRUE)
  y_limits <- y_limits + c(-0.06, 0.08) * diff(y_limits)

  plot(
    NA_real_, NA_real_,
    xlim = range(path_x),
    ylim = y_limits,
    xaxt = "n",
    yaxt = "n",
    xlab = expression(log[10](lambda)),
    ylab = "Coefficient"
  )
  axis(1, at = bottom_positions)
  axis(2, at = seq(-0.25, 1.75, by = 0.5), labels = FALSE, tcl = -0.12,
       lwd.ticks = 0.65)
  axis(2, at = seq(-0.5, 2.0, by = 0.5))
  axis(3, at = path_x[top_index], labels = top_counts,
       line = 0.45, cex.axis = 0.78, tcl = -0.20)
  title("LASSO Coefficient Profile Plot", line = 2.55, cex.main = 0.88,
        font.main = 2)
  mtext("(b)", side = 3, line = 2.40, adj = -0.19, cex = 0.96, font = 2)

  abline(h = 0, col = "#505050", lwd = 0.72)
  for (j in seq_len(ncol(path_matrix))) {
    lines(path_x, path_matrix[, j], col = palette[j], lwd = 0.72)
  }
  box()
}

save_figure <- function(stem) {
  png_path <- file.path(out_dir, paste0(stem, ".png"))
  tiff_path <- file.path(out_dir, paste0(stem, ".tiff"))
  svg_path <- file.path(out_dir, paste0(stem, ".svg"))
  pdf_path <- file.path(out_dir, paste0(stem, ".pdf"))

  ragg::agg_png(png_path, width = 7.1, height = 3.85, units = "in",
                res = 600, background = "white")
  draw_figure()
  dev.off()

  ragg::agg_tiff(tiff_path, width = 7.1, height = 3.85, units = "in",
                 res = 600, background = "white", compression = "lzw")
  draw_figure()
  dev.off()

  svglite::svglite(svg_path, width = 7.1, height = 3.85, bg = "white")
  draw_figure()
  dev.off()

  grDevices::pdf(pdf_path, width = 7.1, height = 3.85,
                 useDingbats = FALSE, bg = "white")
  draw_figure()
  dev.off()
}

save_figure(figure_stem)

cat("Top-axis nonzero counts:", paste(top_counts, collapse = ", "), "\n")
cat("A: 10-fold cross-validation error\n")
cat("B: LASSO coefficient profile\n")
cat("Lambdas:",
    sprintf("lambda.min=%.6g (%d nonzero), lambda.1se=%.6g (%d nonzero)\n",
            lambda_min, n_min, lambda_1se, n_1se))

# --- EQ-5D-5L exclusion two-panel LASSO ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
exclude_eq5d <- TRUE

if (exclude_eq5d) {
  out_dir <- file.path(root, "results", "sensitivity_excluding_eq5d")
  cv_file <- "Lasso_CV_Results_Excluding_EQ5D_3914.csv"
  meta_file <- "Lasso_Model_Metadata_Excluding_EQ5D_3914.csv"
  path_file <- "Lasso_Coefficient_Path_Excluding_EQ5D_3914.csv"
  figure_stem <- "Figure_LASSO_TwoPanel_Excluding_EQ5D_3914"
} else {
  out_dir <- file.path(root, "results")
  cv_file <- "Lasso_CV_Results_3914.csv"
  meta_file <- "Lasso_Model_Metadata_3914.csv"
  path_file <- "Lasso_Coefficient_Path_3914.csv"
  figure_stem <- "Figure_LASSO_TwoPanel_3914"
}

cv <- read.csv(file.path(out_dir, cv_file),
               check.names = FALSE, fileEncoding = "UTF-8-BOM")
meta <- read.csv(file.path(out_dir, meta_file),
                 check.names = FALSE, fileEncoding = "UTF-8-BOM")
path <- read.csv(file.path(out_dir, path_file),
                 check.names = FALSE, fileEncoding = "UTF-8-BOM")

meta_get <- function(key) {
  value <- meta$value[meta$item == key]
  if (!length(value)) stop("Missing metadata item: ", key)
  value[[1]]
}

lambda_min <- as.numeric(meta_get("lambda_min"))
lambda_1se <- as.numeric(meta_get("lambda_1se"))
n_min <- as.integer(meta_get("selected_at_lambda_min"))
n_1se <- as.integer(meta_get("selected_at_lambda_1se"))

cv <- cv[order(cv$log10_alpha), ]
wide <- reshape(
  path[, c("log10_alpha", "variable", "coefficient")],
  idvar = "log10_alpha",
  timevar = "variable",
  direction = "wide"
)
wide <- wide[order(wide$log10_alpha), ]
path_x <- wide$log10_alpha
path_matrix <- as.matrix(wide[, -1, drop = FALSE])
storage.mode(path_matrix) <- "double"
n_nonzero <- rowSums(abs(path_matrix) > 1e-10)

# Conventional R/glmnet-style top axis: number of nonzero coefficients at
# evenly spaced log10(lambda) positions. The top axis is denser than the
# bottom tick labels, while every count is taken from the actual fitted path.
bottom_positions <- seq(-3, 1, by = 1)
top_positions <- seq(-3, 1, by = 0.5)
top_index <- vapply(
  top_positions,
  function(pos) which.min(abs(path_x - pos)),
  integer(1)
)
top_counts <- n_nonzero[top_index]

palette <- hcl.colors(ncol(path_matrix), palette = "Dark 3")
palette <- adjustcolor(palette, alpha.f = 0.78)

draw_figure <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)

  par(
    mfrow = c(1, 2),
    mar = c(4.1, 4.25, 4.25, 1.05),
    oma = c(0, 0, 0, 0),
    mgp = c(2.35, 0.62, 0),
    tcl = -0.24,
    las = 1,
    family = "sans",
    cex.axis = 0.84,
    cex.lab = 0.95,
    xaxs = "i",
    yaxs = "i"
  )

  # Panel A: 10-fold cross-validation error.
  lower <- cv$cv_mse_mean - cv$cv_mse_se
  upper <- cv$cv_mse_mean + cv$cv_mse_se
  y_lim <- range(c(lower, upper))
  y_lim <- y_lim + c(-0.025, 0.03) * diff(y_lim)

  plot(
    cv$log10_alpha, cv$cv_mse_mean,
    type = "n",
    xlim = range(cv$log10_alpha),
    ylim = y_lim,
    xaxt = "n",
    yaxt = "n",
    xlab = expression(log[10](lambda)),
    ylab = "Mean squared error"
  )
  axis(1, at = bottom_positions)
  axis(2, at = seq(17, 33, by = 2), labels = FALSE, tcl = -0.12,
       lwd.ticks = 0.65)
  axis(2, at = seq(16, 34, by = 2))
  axis(3, at = cv$log10_alpha[top_index], labels = top_counts,
       line = 0.45, cex.axis = 0.78, tcl = -0.20)
  title("10-Fold Cross-Validation Error", line = 2.55, cex.main = 0.88,
        font.main = 2)
  mtext("(a)", side = 3, line = 2.40, adj = -0.19, cex = 0.96, font = 2)

  arrows(
    cv$log10_alpha, lower,
    cv$log10_alpha, upper,
    angle = 90, code = 3, length = 0.012,
    col = "#7C7C7C", lwd = 0.62
  )
  points(
    cv$log10_alpha, cv$cv_mse_mean,
    pch = 19, col = "#D7191C", cex = 0.52
  )
  abline(v = log10(lambda_min), col = "#4D4D4D", lty = 3, lwd = 1.0)
  abline(v = log10(lambda_1se), col = "#111111", lty = 2, lwd = 1.0)
  lambda_label_y <- y_lim[2] - 0.045 * diff(y_lim)
  text(
    log10(lambda_min) + 0.075, lambda_label_y,
    labels = expression(lambda[min]),
    adj = c(0, 0.5), cex = 0.80, col = "#4D4D4D"
  )
  text(
    log10(lambda_1se) + 0.075, lambda_label_y,
    labels = expression(lambda["1SE"]),
    adj = c(0, 0.5), cex = 0.80, col = "#111111"
  )

  # Panel B: full coefficient profile.
  y_limits <- range(path_matrix, na.rm = TRUE)
  y_limits <- y_limits + c(-0.06, 0.08) * diff(y_limits)

  plot(
    NA_real_, NA_real_,
    xlim = range(path_x),
    ylim = y_limits,
    xaxt = "n",
    yaxt = "n",
    xlab = expression(log[10](lambda)),
    ylab = "Coefficient"
  )
  axis(1, at = bottom_positions)
  axis(2, at = seq(-0.25, 1.75, by = 0.5), labels = FALSE, tcl = -0.12,
       lwd.ticks = 0.65)
  axis(2, at = seq(-0.5, 2.0, by = 0.5))
  axis(3, at = path_x[top_index], labels = top_counts,
       line = 0.45, cex.axis = 0.78, tcl = -0.20)
  title("LASSO Coefficient Profile Plot", line = 2.55, cex.main = 0.88,
        font.main = 2)
  mtext("(b)", side = 3, line = 2.40, adj = -0.19, cex = 0.96, font = 2)

  abline(h = 0, col = "#505050", lwd = 0.72)
  for (j in seq_len(ncol(path_matrix))) {
    lines(path_x, path_matrix[, j], col = palette[j], lwd = 0.72)
  }
  box()
}

save_figure <- function(stem) {
  png_path <- file.path(out_dir, paste0(stem, ".png"))
  tiff_path <- file.path(out_dir, paste0(stem, ".tiff"))
  svg_path <- file.path(out_dir, paste0(stem, ".svg"))
  pdf_path <- file.path(out_dir, paste0(stem, ".pdf"))

  ragg::agg_png(png_path, width = 7.1, height = 3.85, units = "in",
                res = 600, background = "white")
  draw_figure()
  dev.off()

  ragg::agg_tiff(tiff_path, width = 7.1, height = 3.85, units = "in",
                 res = 600, background = "white", compression = "lzw")
  draw_figure()
  dev.off()

  svglite::svglite(svg_path, width = 7.1, height = 3.85, bg = "white")
  draw_figure()
  dev.off()

  grDevices::pdf(pdf_path, width = 7.1, height = 3.85,
                 useDingbats = FALSE, bg = "white")
  draw_figure()
  dev.off()
}

save_figure(figure_stem)

cat("Top-axis nonzero counts:", paste(top_counts, collapse = ", "), "\n")
cat("A: 10-fold cross-validation error\n")
cat("B: LASSO coefficient profile\n")
cat("Lambdas:",
    sprintf("lambda.min=%.6g (%d nonzero), lambda.1se=%.6g (%d nonzero)\n",
            lambda_min, n_min, lambda_1se, n_1se))

# --- MI50 selection proportions ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
mi_dir <- file.path(out_dir, "mi50")

prop <- read.csv(
  file.path(mi_dir, "MI50_LASSO_Selection_Proportions_4087.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
stopifnot(nrow(prop) == 28L)

parents <- list(
  "Predisposing — demographic/lifestyle" = c(
    "age", "gender", "region", "residence_code", "marital_status",
    "number_of_children", "alcohol_intake", "smoking_status"
  ),
  "Predisposing — psychological/social" = c(
    "extraversion", "agreeableness", "conscientiousness", "neuroticism",
    "openness", "self_efficacy", "family_social_status"
  ),
  "Enabling" = c(
    "household_income", "perceived_social_support",
    "family_health_score", "neighbourhood_relationships"
  ),
  "Need" = c(
    "number_of_chronic_diseases", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
)

parent_of <- function(variable) {
  for (nm in names(parents)) {
    for (p in parents[[nm]]) {
      if (variable == p || startsWith(variable, paste0(p, "_"))) return(p)
    }
  }
  stop("Unknown variable: ", variable)
}
prop$parent <- vapply(prop$variable, parent_of, character(1))
prop$domain <- ifelse(
  prop$parent %in% parents[["Predisposing — demographic/lifestyle"]] |
    prop$parent %in% parents[["Predisposing — psychological/social"]],
  "Predisposing",
  ifelse(prop$parent %in% parents[["Enabling"]], "Enabling", "Need")
)

domain_cols <- c(
  Predisposing = "#7667A8",
  Enabling = "#2F7D68",
  Need = "#596C86"
)
prop$colour <- ifelse(
  prop$selected_proportion >= 0.8,
  unname(domain_cols[prop$domain]),
  "#BDBDBD"
)
prop$y <- rev(seq_len(nrow(prop)))

draw <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  par(
    mar = c(4.1, 16.2, 1.55, 1.2),
    mgp = c(2.55, 0.58, 0),
    tcl = -0.23,
    las = 1,
    family = "sans",
    cex.axis = 0.78,
    cex.lab = 0.88
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(-0.02, 1.03), ylim = c(0.45, nrow(prop) + 0.55),
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  segments(-0.02, prop$y, 1.03, prop$y, col = "#EEEEEE", lwd = 0.48)
  abline(v = 0.8, lty = 2, lwd = 0.85, col = "#666666")
  segments(0, prop$y, prop$selected_proportion, prop$y,
           col = prop$colour, lwd = 1.25)
  points(prop$selected_proportion, prop$y, pch = 16,
         col = prop$colour, cex = 0.62)
  axis(1, at = seq(0, 1, by = 0.25),
       labels = c("0.00", "0.25", "0.50", "0.75", "1.00"))
  mtext(
    expression("Proportion of imputations selected at " * lambda[1*SE]),
    side = 1, line = 2.45, cex = 0.82
  )
  mtext(
    prop$label, side = 2, at = prop$y,
    line = 0.65, adj = 1, las = 1, cex = 0.69
  )
}

stem <- file.path(mi_dir, "Figure_MI50_LASSO_Selection_Proportions_4087")
ragg::agg_png(paste0(stem, ".png"), width = 7.1, height = 6.35,
              units = "in", res = 600, background = "white")
draw(); dev.off()
ragg::agg_tiff(paste0(stem, ".tiff"), width = 7.1, height = 6.35,
               units = "in", res = 600, background = "white",
               compression = "lzw")
draw(); dev.off()
svglite::svglite(paste0(stem, ".svg"), width = 7.1, height = 6.35,
                 bg = "white")
draw(); dev.off()
grDevices::pdf(paste0(stem, ".pdf"), width = 7.1, height = 6.35,
               useDingbats = FALSE, bg = "white")
draw(); dev.off()

cat("MI50 selection figure written:", paste0(stem, ".{png,tiff,svg,pdf}"), "\n")

# --- MI50 median CV/path ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results", "mi50")

cv <- read.csv(
  file.path(out_dir, "MI50_LASSO_CV_Results_4087.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
meta <- read.csv(
  file.path(out_dir, "MI50_LASSO_PerImputation_Summary_4087.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
path <- read.csv(
  file.path(out_dir, "MI50_LASSO_Coefficient_Paths_AllImputations_4087.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)

lambda_min <- median(meta$lambda_min)
lambda_1se <- median(meta$lambda_1se)
n_min <- median(meta$selected_min)
n_1se <- median(meta$selected_1se)

# Median and 2.5th-97.5th percentile CV MSE at each alpha across 50 imputations.
cv_alphas <- sort(unique(cv$alpha))
cv_summary <- do.call(rbind, lapply(cv_alphas, function(a) {
  vals <- cv$cv_mse_mean[cv$alpha == a]
  data.frame(
    alpha = a, log10_alpha = log10(a),
    p025 = unname(quantile(vals, 0.025)),
    median = median(vals),
    p975 = unname(quantile(vals, 0.975))
  )
}))
cv_summary <- cv_summary[order(cv_summary$log10_alpha), ]

# Median coefficient path by variable across 50 imputations.
vars <- unique(path$variable)
alphas_log <- sort(unique(path$log10_alpha))
path_median <- sapply(vars, function(v) {
  sub <- path[path$variable == v, ]
  sub$coefficient[match(alphas_log, sub$log10_alpha)]
})
colnames(path_median) <- vars

# Median number of nonzero coefficients at each alpha.
path$nonzero <- abs(path$coefficient) > 1e-10
nz_imp <- aggregate(nonzero ~ imputation + alpha, data = path, FUN = sum)
nz_alpha <- sort(unique(nz_imp$alpha))
nz_median <- tapply(nz_imp$nonzero, nz_imp$alpha, median)[as.character(nz_alpha)]

bottom_positions <- seq(-3, 1, by = 1)
top_positions <- seq(-3, 1, by = 0.5)
top_index <- vapply(
  top_positions, function(pos) which.min(abs(log10(nz_alpha) - pos)), integer(1)
)
top_counts <- as.integer(nz_median[top_index])
top_x <- log10(nz_alpha[top_index])

palette <- adjustcolor(hcl.colors(length(vars), palette = "Dark 3"), alpha.f = 0.78)

draw <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  par(
    mfrow = c(1, 2),
    mar = c(4.1, 4.25, 4.25, 1.05),
    mgp = c(2.35, 0.62, 0),
    tcl = -0.24,
    las = 1,
    family = "sans",
    cex.axis = 0.84,
    cex.lab = 0.95,
    xaxs = "i",
    yaxs = "i"
  )

  # (a) Cross-validation across imputations.
  y_all <- c(cv_summary$p025, cv_summary$p975)
  y_lim <- range(y_all)
  y_lim <- y_lim + c(-0.025, 0.03) * diff(y_lim)
  plot(
    cv_summary$log10_alpha, cv_summary$median,
    type = "n", xlim = range(cv_summary$log10_alpha), ylim = y_lim,
    xaxt = "n", xlab = expression(log[10](lambda)),
    ylab = "Median cross-validated MSE"
  )
  axis(1, at = bottom_positions)
  axis(2, at = seq(16, 34, by = 2))
  axis(2, at = seq(17, 33, by = 2), labels = FALSE,
       tcl = -0.12, lwd.ticks = 0.65)
  axis(3, at = top_x, labels = top_counts,
       line = 0.45, cex.axis = 0.78, tcl = -0.20)
  title("10-Fold Cross-Validation Error", line = 2.55,
        cex.main = 0.88, font.main = 2)
  mtext("(a)", side = 3, line = 2.40, adj = -0.19, cex = 0.96, font = 2)

  # All 50 CV curves in light grey, then median + 2.5th-97.5th percentile band.
  for (m in seq_len(50)) {
    sub <- cv[cv$imputation == m, ]
    sub <- sub[order(sub$log10_alpha), ]
    lines(sub$log10_alpha, sub$cv_mse_mean, col = "#E4E4E4", lwd = 0.55)
  }
  polygon(
    c(cv_summary$log10_alpha, rev(cv_summary$log10_alpha)),
    c(cv_summary$p025, rev(cv_summary$p975)),
    col = adjustcolor("#D9D9D9", alpha.f = 0.70), border = NA
  )
  lines(cv_summary$log10_alpha, cv_summary$median,
        col = "#7C7C7C", lwd = 0.72)
  points(cv_summary$log10_alpha, cv_summary$median,
         pch = 19, col = "#D7191C", cex = 0.50)
  abline(v = log10(lambda_min), col = "#4D4D4D", lty = 3, lwd = 1.0)
  abline(v = log10(lambda_1se), col = "#111111", lty = 2, lwd = 1.0)
  label_y <- y_lim[2] - 0.045 * diff(y_lim)
  text(log10(lambda_min) + 0.075, label_y,
       labels = expression(lambda[min]), adj = c(0, 0.5),
       cex = 0.80, col = "#4D4D4D")
  text(log10(lambda_1se) + 0.075, label_y,
       labels = expression(lambda["1SE"]), adj = c(0, 0.5),
       cex = 0.80, col = "#111111")

  # (b) Median coefficient paths.
  y_limits <- range(path_median, na.rm = TRUE)
  y_limits <- y_limits + c(-0.06, 0.08) * diff(y_limits)
  plot(
    NA_real_, NA_real_, xlim = range(alphas_log), ylim = y_limits,
    xaxt = "n", xlab = expression(log[10](lambda)), ylab = "Coefficient"
  )
  axis(1, at = bottom_positions)
  axis(2, at = seq(-0.5, 2.0, by = 0.5))
  axis(2, at = seq(-0.25, 1.75, by = 0.5), labels = FALSE,
       tcl = -0.12, lwd.ticks = 0.65)
  axis(3, at = top_x, labels = top_counts,
       line = 0.45, cex.axis = 0.78, tcl = -0.20)
  title("LASSO Coefficient Profile Plot", line = 2.55,
        cex.main = 0.88, font.main = 2)
  mtext("(b)", side = 3, line = 2.40, adj = -0.19, cex = 0.96, font = 2)
  abline(h = 0, col = "#505050", lwd = 0.72)
  for (j in seq_along(vars)) {
    lines(alphas_log, path_median[, j], col = palette[j], lwd = 0.72)
  }
  box()
}

stem <- file.path(out_dir, "Figure_MI50_LASSO_TwoPanel_Median_4087")
ragg::agg_png(paste0(stem, ".png"), width = 7.1, height = 3.85,
              units = "in", res = 600, background = "white")
draw(); dev.off()
ragg::agg_tiff(paste0(stem, ".tiff"), width = 7.1, height = 3.85,
               units = "in", res = 600, background = "white",
               compression = "lzw")
draw(); dev.off()
svglite::svglite(paste0(stem, ".svg"), width = 7.1, height = 3.85,
                 bg = "white")
draw(); dev.off()
grDevices::pdf(paste0(stem, ".pdf"), width = 7.1, height = 3.85,
               useDingbats = FALSE, bg = "white")
draw(); dev.off()

cat("MI50 median two-panel LASSO figure written.\n")
cat("lambda.min =", lambda_min, "lambda.1se =", lambda_1se,
    "nonzero =", n_1se, "\n")
