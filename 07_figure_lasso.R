suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
})

root <- normalizePath(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
args <- commandArgs(trailingOnly = TRUE)
exclude_eq5d <- length(args) >= 1L && identical(args[[1]], "exclude_eq5d")

if (exclude_eq5d) {
  out_dir <- file.path(root, "outputs", "sensitivity_excluding_eq5d")
  cv_file <- "Lasso_CV_Results_Excluding_EQ5D_4184.csv"
  meta_file <- "Lasso_Model_Metadata_Excluding_EQ5D_4184.csv"
  path_file <- "Lasso_Coefficient_Path_Excluding_EQ5D_4184.csv"
  figure_stem <- "Figure_LASSO_TwoPanel_Excluding_EQ5D_4184"
} else {
  out_dir <- file.path(root, "outputs")
  cv_file <- "Lasso_CV_Results_4184.csv"
  meta_file <- "Lasso_Model_Metadata_4184.csv"
  path_file <- "Lasso_Coefficient_Path_4184.csv"
  figure_stem <- "Figure_LASSO_TwoPanel_4184"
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
