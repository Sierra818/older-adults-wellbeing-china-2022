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

# Draw main, EQ-5D sensitivity, and MI50 forest plots.

# --- Main forest plot ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
  library(openxlsx)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
exclude_eq5d <- FALSE
mi50 <- FALSE

if (mi50) {
  out_dir <- file.path(root, "results", "mi50")
  raw <- openxlsx::read.xlsx(
    file.path(root, "results", "MI50_LASSO_OLS_Logistic_4087.xlsx"),
    sheet = "Logistic_OR_perSD"
  )
  dat <- data.frame(
    term = raw$term,
    Label = raw$Label,
    OR_per_1SD = raw$OR_per_SD,
    HC3_OR_per_1SD_CI_lower = raw$OR_per_SD_CI_lower,
    HC3_OR_per_1SD_CI_upper = raw$OR_per_SD_CI_upper,
    HC3_p = raw$p,
    stringsAsFactors = FALSE
  )
  figure_stem <- "Figure_MI50_Logistic_Forest_4087"
} else if (exclude_eq5d) {
  out_dir <- file.path(root, "results", "sensitivity_excluding_eq5d")
  raw <- openxlsx::read.xlsx(
    file.path(root, "results", "Sensitivity_EQ5D_Excluded_3914.xlsx"),
    sheet = "Logistic_HC3"
  )
  dat <- data.frame(
    term = raw$term,
    Label = raw$Label,
    OR_per_1SD = raw$OR_per_SD,
    HC3_OR_per_1SD_CI_lower = raw$OR_per_SD_CI_lower,
    HC3_OR_per_1SD_CI_upper = raw$OR_per_SD_CI_upper,
    HC3_p = raw$p,
    stringsAsFactors = FALSE
  )
  figure_stem <- "Figure_Logistic_Forest_Excluding_EQ5D_3914"
} else {
  out_dir <- file.path(root, "results")
  dat <- read.csv(
    file.path(out_dir, "Logistic_OR_ModelBased_vs_HC3_3914.csv"),
    check.names = FALSE,
    fileEncoding = "UTF-8-BOM"
  )
  figure_stem <- "Figure_Logistic_Forest_3914"
}

if (mi50) {
  order_terms <- c(
    "neuroticism", "self_efficacy", "family_social_status",
    "extraversion", "openness", "agreeableness",
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
} else {
  order_terms <- c(
    "neuroticism", "self_efficacy", "family_social_status",
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
}
dat <- dat[match(order_terms, dat$term), ]
# The EQ-5D-5L exclusion sensitivity has no EQ-5D-5L row.
dat <- dat[!is.na(dat$term), ]
stopifnot(!anyNA(dat$term))

labels <- c(
  neuroticism = "Neuroticism (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  extraversion = "Extraversion (BFI-10)",
  openness = "Openness (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

dat$plot_label <- unname(labels[dat$term])
dat$y <- rev(seq_len(nrow(dat)))

# Colour encodes the three Andersen domains; ordering remains theory-based.
predisposing_terms <- c(
  "neuroticism", "self_efficacy", "family_social_status",
  "extraversion", "openness", "agreeableness"
)
enabling_terms <- c(
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships"
)
dat$domain <- ifelse(
  dat$term %in% predisposing_terms,
  "Predisposing",
  ifelse(dat$term %in% enabling_terms, "Enabling", "Need")
)
domain_colours <- c(
  Predisposing = "#7667A8",
  Enabling = "#2F7D68",
  Need = "#596C86"
)
point_colours <- unname(domain_colours[dat$domain])
ci_colours <- adjustcolor(point_colours, alpha.f = 0.78)

format_p <- function(p) {
  ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
}

draw_forest <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)

  # Three aligned columns sharing the same y coordinates:
  # variable labels | forest plot | OR (95% CI) and P value.
  layout(matrix(c(1, 2, 3), nrow = 1), widths = c(2.15, 3.05, 1.90))
  x_limits <- c(0.33, 1.60)
  y_limits <- c(0.45, 10.55)
  header_y <- 10.10
  row_y <- seq(9, 1, length.out = nrow(dat))

  # Left column: variable names.
  par(
    mar = c(3.90, 0.15, 1.55, 0.15),
    las = 1,
    family = "sans",
    xpd = NA
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(0, 1), ylim = y_limits,
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  text(0.995, header_y, "Variable", adj = c(1, 0.5),
       cex = 0.78, font = 2)
  text(0.995, row_y, dat$plot_label, adj = c(1, 0.5), cex = 0.78)

  # Middle column: forest plot.
  par(
    mar = c(3.90, 1.25, 1.55, 0.70),
    mgp = c(2.30, 0.55, 0),
    tcl = -0.22,
    las = 1,
    family = "sans",
    xpd = FALSE
  )
  plot(
    dat$OR_per_1SD, row_y,
    type = "n",
    log = "x",
    xlim = x_limits,
    ylim = y_limits,
    axes = FALSE,
    xlab = "",
    ylab = "",
    xaxs = "i",
    yaxs = "i"
  )

  # Restrained horizontal guides, matching the white-background journal style.
  segments(x_limits[1], row_y, x_limits[2], row_y,
           col = "#EEEEEE", lwd = 0.55)
  abline(v = 1, lty = 2, lwd = 0.80, col = "#666666")

  # HC3 95% CIs and point estimates. Colours match the LASSO figure:
  # muted red point estimates and neutral grey interval lines.
  segments(
    dat$HC3_OR_per_1SD_CI_lower, row_y,
    dat$HC3_OR_per_1SD_CI_upper, row_y,
    col = ci_colours, lwd = 1.10
  )
  segments(
    dat$HC3_OR_per_1SD_CI_lower, row_y - 0.11,
    dat$HC3_OR_per_1SD_CI_lower, row_y + 0.11,
    col = ci_colours, lwd = 0.90
  )
  segments(
    dat$HC3_OR_per_1SD_CI_upper, row_y - 0.11,
    dat$HC3_OR_per_1SD_CI_upper, row_y + 0.11,
    col = ci_colours, lwd = 0.90
  )
  points(
    dat$OR_per_1SD, row_y,
    pch = 15, col = point_colours, cex = 0.90
  )

  axis(
    1,
    at = c(0.40, 0.60, 0.80, 1.00, 1.25, 1.50),
    labels = c("0.40", "0.60", "0.80", "1.00", "1.25", "1.50"),
    col = "#333333", col.axis = "#222222", cex.axis = 0.72
  )
  mtext("Odds ratio per 1-SD higher score (HC3 95% CI)",
        side = 1, line = 2.25, cex = 0.68)

  # Right column: numeric table aligned to the same rows.
  par(
    mar = c(3.90, 0.10, 1.55, 0.15),
    las = 1,
    family = "sans",
    xpd = NA
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(0, 1), ylim = y_limits,
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  text(0.00, header_y, "OR (95% CI)", adj = c(0, 0.5),
       cex = 0.78, font = 2)
  text(0.62, header_y, "P", adj = c(0, 0.5),
       cex = 0.78, font = 3)
  text(
    0.00, row_y,
    sprintf(
      "%.3f (%.3f-%.3f)",
      dat$OR_per_1SD,
      dat$HC3_OR_per_1SD_CI_lower,
      dat$HC3_OR_per_1SD_CI_upper
    ),
    adj = c(0, 0.5), cex = 0.78
  )
  text(
    0.62, row_y, format_p(dat$HC3_p),
    adj = c(0, 0.5), cex = 0.78
  )
}

stem <- file.path(out_dir, figure_stem)
figure_height <- if (mi50) 5.45 else 4.55

ragg::agg_png(paste0(stem, ".png"), width = 7.1, height = figure_height,
              units = "in", res = 600, background = "white")
draw_forest()
dev.off()

ragg::agg_tiff(paste0(stem, ".tiff"), width = 7.1, height = figure_height,
               units = "in", res = 600, background = "white",
               compression = "lzw")
draw_forest()
dev.off()

svglite::svglite(paste0(stem, ".svg"), width = 7.1, height = figure_height,
                 bg = "white")
draw_forest()
dev.off()

grDevices::pdf(paste0(stem, ".pdf"), width = 7.1, height = figure_height,
               useDingbats = FALSE, bg = "white")
draw_forest()
dev.off()

cat("Forest plot written:", paste0(stem, ".{png,tiff,svg,pdf}"), "\n")

# --- EQ-5D-5L exclusion forest plot ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
  library(openxlsx)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
exclude_eq5d <- TRUE
mi50 <- FALSE

if (mi50) {
  out_dir <- file.path(root, "results", "mi50")
  raw <- openxlsx::read.xlsx(
    file.path(root, "results", "MI50_LASSO_OLS_Logistic_4087.xlsx"),
    sheet = "Logistic_OR_perSD"
  )
  dat <- data.frame(
    term = raw$term,
    Label = raw$Label,
    OR_per_1SD = raw$OR_per_SD,
    HC3_OR_per_1SD_CI_lower = raw$OR_per_SD_CI_lower,
    HC3_OR_per_1SD_CI_upper = raw$OR_per_SD_CI_upper,
    HC3_p = raw$p,
    stringsAsFactors = FALSE
  )
  figure_stem <- "Figure_MI50_Logistic_Forest_4087"
} else if (exclude_eq5d) {
  out_dir <- file.path(root, "results", "sensitivity_excluding_eq5d")
  raw <- openxlsx::read.xlsx(
    file.path(root, "results", "Sensitivity_EQ5D_Excluded_3914.xlsx"),
    sheet = "Logistic_HC3"
  )
  dat <- data.frame(
    term = raw$term,
    Label = raw$Label,
    OR_per_1SD = raw$OR_per_SD,
    HC3_OR_per_1SD_CI_lower = raw$OR_per_SD_CI_lower,
    HC3_OR_per_1SD_CI_upper = raw$OR_per_SD_CI_upper,
    HC3_p = raw$p,
    stringsAsFactors = FALSE
  )
  figure_stem <- "Figure_Logistic_Forest_Excluding_EQ5D_3914"
} else {
  out_dir <- file.path(root, "results")
  dat <- read.csv(
    file.path(out_dir, "Logistic_OR_ModelBased_vs_HC3_3914.csv"),
    check.names = FALSE,
    fileEncoding = "UTF-8-BOM"
  )
  figure_stem <- "Figure_Logistic_Forest_3914"
}

if (mi50) {
  order_terms <- c(
    "neuroticism", "self_efficacy", "family_social_status",
    "extraversion", "openness", "agreeableness",
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
} else {
  order_terms <- c(
    "neuroticism", "self_efficacy", "family_social_status",
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
}
dat <- dat[match(order_terms, dat$term), ]
# The EQ-5D-5L exclusion sensitivity has no EQ-5D-5L row.
dat <- dat[!is.na(dat$term), ]
stopifnot(!anyNA(dat$term))

labels <- c(
  neuroticism = "Neuroticism (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  extraversion = "Extraversion (BFI-10)",
  openness = "Openness (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

dat$plot_label <- unname(labels[dat$term])
dat$y <- rev(seq_len(nrow(dat)))

# Colour encodes the three Andersen domains; ordering remains theory-based.
predisposing_terms <- c(
  "neuroticism", "self_efficacy", "family_social_status",
  "extraversion", "openness", "agreeableness"
)
enabling_terms <- c(
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships"
)
dat$domain <- ifelse(
  dat$term %in% predisposing_terms,
  "Predisposing",
  ifelse(dat$term %in% enabling_terms, "Enabling", "Need")
)
domain_colours <- c(
  Predisposing = "#7667A8",
  Enabling = "#2F7D68",
  Need = "#596C86"
)
point_colours <- unname(domain_colours[dat$domain])
ci_colours <- adjustcolor(point_colours, alpha.f = 0.78)

format_p <- function(p) {
  ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
}

draw_forest <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)

  # Three aligned columns sharing the same y coordinates:
  # variable labels | forest plot | OR (95% CI) and P value.
  layout(matrix(c(1, 2, 3), nrow = 1), widths = c(2.15, 3.05, 1.90))
  x_limits <- c(0.33, 1.60)
  y_limits <- c(0.45, 10.55)
  header_y <- 10.10
  row_y <- seq(9, 1, length.out = nrow(dat))

  # Left column: variable names.
  par(
    mar = c(3.90, 0.15, 1.55, 0.15),
    las = 1,
    family = "sans",
    xpd = NA
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(0, 1), ylim = y_limits,
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  text(0.995, header_y, "Variable", adj = c(1, 0.5),
       cex = 0.78, font = 2)
  text(0.995, row_y, dat$plot_label, adj = c(1, 0.5), cex = 0.78)

  # Middle column: forest plot.
  par(
    mar = c(3.90, 1.25, 1.55, 0.70),
    mgp = c(2.30, 0.55, 0),
    tcl = -0.22,
    las = 1,
    family = "sans",
    xpd = FALSE
  )
  plot(
    dat$OR_per_1SD, row_y,
    type = "n",
    log = "x",
    xlim = x_limits,
    ylim = y_limits,
    axes = FALSE,
    xlab = "",
    ylab = "",
    xaxs = "i",
    yaxs = "i"
  )

  # Restrained horizontal guides, matching the white-background journal style.
  segments(x_limits[1], row_y, x_limits[2], row_y,
           col = "#EEEEEE", lwd = 0.55)
  abline(v = 1, lty = 2, lwd = 0.80, col = "#666666")

  # HC3 95% CIs and point estimates. Colours match the LASSO figure:
  # muted red point estimates and neutral grey interval lines.
  segments(
    dat$HC3_OR_per_1SD_CI_lower, row_y,
    dat$HC3_OR_per_1SD_CI_upper, row_y,
    col = ci_colours, lwd = 1.10
  )
  segments(
    dat$HC3_OR_per_1SD_CI_lower, row_y - 0.11,
    dat$HC3_OR_per_1SD_CI_lower, row_y + 0.11,
    col = ci_colours, lwd = 0.90
  )
  segments(
    dat$HC3_OR_per_1SD_CI_upper, row_y - 0.11,
    dat$HC3_OR_per_1SD_CI_upper, row_y + 0.11,
    col = ci_colours, lwd = 0.90
  )
  points(
    dat$OR_per_1SD, row_y,
    pch = 15, col = point_colours, cex = 0.90
  )

  axis(
    1,
    at = c(0.40, 0.60, 0.80, 1.00, 1.25, 1.50),
    labels = c("0.40", "0.60", "0.80", "1.00", "1.25", "1.50"),
    col = "#333333", col.axis = "#222222", cex.axis = 0.72
  )
  mtext("Odds ratio per 1-SD higher score (HC3 95% CI)",
        side = 1, line = 2.25, cex = 0.68)

  # Right column: numeric table aligned to the same rows.
  par(
    mar = c(3.90, 0.10, 1.55, 0.15),
    las = 1,
    family = "sans",
    xpd = NA
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(0, 1), ylim = y_limits,
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  text(0.00, header_y, "OR (95% CI)", adj = c(0, 0.5),
       cex = 0.78, font = 2)
  text(0.62, header_y, "P", adj = c(0, 0.5),
       cex = 0.78, font = 3)
  text(
    0.00, row_y,
    sprintf(
      "%.3f (%.3f-%.3f)",
      dat$OR_per_1SD,
      dat$HC3_OR_per_1SD_CI_lower,
      dat$HC3_OR_per_1SD_CI_upper
    ),
    adj = c(0, 0.5), cex = 0.78
  )
  text(
    0.62, row_y, format_p(dat$HC3_p),
    adj = c(0, 0.5), cex = 0.78
  )
}

stem <- file.path(out_dir, figure_stem)
figure_height <- if (mi50) 5.45 else 4.55

ragg::agg_png(paste0(stem, ".png"), width = 7.1, height = figure_height,
              units = "in", res = 600, background = "white")
draw_forest()
dev.off()

ragg::agg_tiff(paste0(stem, ".tiff"), width = 7.1, height = figure_height,
               units = "in", res = 600, background = "white",
               compression = "lzw")
draw_forest()
dev.off()

svglite::svglite(paste0(stem, ".svg"), width = 7.1, height = figure_height,
                 bg = "white")
draw_forest()
dev.off()

grDevices::pdf(paste0(stem, ".pdf"), width = 7.1, height = figure_height,
               useDingbats = FALSE, bg = "white")
draw_forest()
dev.off()

cat("Forest plot written:", paste0(stem, ".{png,tiff,svg,pdf}"), "\n")

# --- MI50 pooled forest plot ---
suppressPackageStartupMessages({
  library(svglite)
  library(ragg)
  library(openxlsx)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
exclude_eq5d <- FALSE
mi50 <- TRUE

if (mi50) {
  out_dir <- file.path(root, "results", "mi50")
  raw <- openxlsx::read.xlsx(
    file.path(root, "results", "MI50_LASSO_OLS_Logistic_4087.xlsx"),
    sheet = "Logistic_OR_perSD"
  )
  dat <- data.frame(
    term = raw$term,
    Label = raw$Label,
    OR_per_1SD = raw$OR_per_SD,
    HC3_OR_per_1SD_CI_lower = raw$OR_per_SD_CI_lower,
    HC3_OR_per_1SD_CI_upper = raw$OR_per_SD_CI_upper,
    HC3_p = raw$p,
    stringsAsFactors = FALSE
  )
  figure_stem <- "Figure_MI50_Logistic_Forest_4087"
} else if (exclude_eq5d) {
  out_dir <- file.path(root, "results", "sensitivity_excluding_eq5d")
  raw <- openxlsx::read.xlsx(
    file.path(root, "results", "Sensitivity_EQ5D_Excluded_3914.xlsx"),
    sheet = "Logistic_HC3"
  )
  dat <- data.frame(
    term = raw$term,
    Label = raw$Label,
    OR_per_1SD = raw$OR_per_SD,
    HC3_OR_per_1SD_CI_lower = raw$OR_per_SD_CI_lower,
    HC3_OR_per_1SD_CI_upper = raw$OR_per_SD_CI_upper,
    HC3_p = raw$p,
    stringsAsFactors = FALSE
  )
  figure_stem <- "Figure_Logistic_Forest_Excluding_EQ5D_3914"
} else {
  out_dir <- file.path(root, "results")
  dat <- read.csv(
    file.path(out_dir, "Logistic_OR_ModelBased_vs_HC3_3914.csv"),
    check.names = FALSE,
    fileEncoding = "UTF-8-BOM"
  )
  figure_stem <- "Figure_Logistic_Forest_3914"
}

if (mi50) {
  order_terms <- c(
    "neuroticism", "self_efficacy", "family_social_status",
    "extraversion", "openness", "agreeableness",
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
} else {
  order_terms <- c(
    "neuroticism", "self_efficacy", "family_social_status",
    "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "sleep_quality",
    "loneliness_score", "quality_of_life"
  )
}
dat <- dat[match(order_terms, dat$term), ]
# The EQ-5D-5L exclusion sensitivity has no EQ-5D-5L row.
dat <- dat[!is.na(dat$term), ]
stopifnot(!anyNA(dat$term))

labels <- c(
  neuroticism = "Neuroticism (BFI-10)",
  self_efficacy = "Self-efficacy (NGSES-SF)",
  family_social_status = "Perceived family social status",
  extraversion = "Extraversion (BFI-10)",
  openness = "Openness (BFI-10)",
  agreeableness = "Agreeableness (BFI-10)",
  perceived_social_support = "Perceived social support (PSSS)",
  family_health_score = "Family health (FHS-SF)",
  neighbourhood_relationships = "Neighbourhood relationships (SANR)",
  sleep_quality = "Sleep quality (B-PSQI)",
  loneliness_score = "Loneliness (T-ILS)",
  quality_of_life = "Health-related quality of life (EQ-5D-5L)"
)

dat$plot_label <- unname(labels[dat$term])
dat$y <- rev(seq_len(nrow(dat)))

# Colour encodes the three Andersen domains; ordering remains theory-based.
predisposing_terms <- c(
  "neuroticism", "self_efficacy", "family_social_status",
  "extraversion", "openness", "agreeableness"
)
enabling_terms <- c(
  "perceived_social_support", "family_health_score",
  "neighbourhood_relationships"
)
dat$domain <- ifelse(
  dat$term %in% predisposing_terms,
  "Predisposing",
  ifelse(dat$term %in% enabling_terms, "Enabling", "Need")
)
domain_colours <- c(
  Predisposing = "#7667A8",
  Enabling = "#2F7D68",
  Need = "#596C86"
)
point_colours <- unname(domain_colours[dat$domain])
ci_colours <- adjustcolor(point_colours, alpha.f = 0.78)

format_p <- function(p) {
  ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
}

draw_forest <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)

  # Three aligned columns sharing the same y coordinates:
  # variable labels | forest plot | OR (95% CI) and P value.
  layout(matrix(c(1, 2, 3), nrow = 1), widths = c(2.15, 3.05, 1.90))
  x_limits <- c(0.33, 1.60)
  y_limits <- c(0.45, 10.55)
  header_y <- 10.10
  row_y <- seq(9, 1, length.out = nrow(dat))

  # Left column: variable names.
  par(
    mar = c(3.90, 0.15, 1.55, 0.15),
    las = 1,
    family = "sans",
    xpd = NA
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(0, 1), ylim = y_limits,
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  text(0.995, header_y, "Variable", adj = c(1, 0.5),
       cex = 0.78, font = 2)
  text(0.995, row_y, dat$plot_label, adj = c(1, 0.5), cex = 0.78)

  # Middle column: forest plot.
  par(
    mar = c(3.90, 1.25, 1.55, 0.70),
    mgp = c(2.30, 0.55, 0),
    tcl = -0.22,
    las = 1,
    family = "sans",
    xpd = FALSE
  )
  plot(
    dat$OR_per_1SD, row_y,
    type = "n",
    log = "x",
    xlim = x_limits,
    ylim = y_limits,
    axes = FALSE,
    xlab = "",
    ylab = "",
    xaxs = "i",
    yaxs = "i"
  )

  # Restrained horizontal guides, matching the white-background journal style.
  segments(x_limits[1], row_y, x_limits[2], row_y,
           col = "#EEEEEE", lwd = 0.55)
  abline(v = 1, lty = 2, lwd = 0.80, col = "#666666")

  # HC3 95% CIs and point estimates. Colours match the LASSO figure:
  # muted red point estimates and neutral grey interval lines.
  segments(
    dat$HC3_OR_per_1SD_CI_lower, row_y,
    dat$HC3_OR_per_1SD_CI_upper, row_y,
    col = ci_colours, lwd = 1.10
  )
  segments(
    dat$HC3_OR_per_1SD_CI_lower, row_y - 0.11,
    dat$HC3_OR_per_1SD_CI_lower, row_y + 0.11,
    col = ci_colours, lwd = 0.90
  )
  segments(
    dat$HC3_OR_per_1SD_CI_upper, row_y - 0.11,
    dat$HC3_OR_per_1SD_CI_upper, row_y + 0.11,
    col = ci_colours, lwd = 0.90
  )
  points(
    dat$OR_per_1SD, row_y,
    pch = 15, col = point_colours, cex = 0.90
  )

  axis(
    1,
    at = c(0.40, 0.60, 0.80, 1.00, 1.25, 1.50),
    labels = c("0.40", "0.60", "0.80", "1.00", "1.25", "1.50"),
    col = "#333333", col.axis = "#222222", cex.axis = 0.72
  )
  mtext("Odds ratio per 1-SD higher score (HC3 95% CI)",
        side = 1, line = 2.25, cex = 0.68)

  # Right column: numeric table aligned to the same rows.
  par(
    mar = c(3.90, 0.10, 1.55, 0.15),
    las = 1,
    family = "sans",
    xpd = NA
  )
  plot(
    NA_real_, NA_real_,
    xlim = c(0, 1), ylim = y_limits,
    axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i"
  )
  text(0.00, header_y, "OR (95% CI)", adj = c(0, 0.5),
       cex = 0.78, font = 2)
  text(0.62, header_y, "P", adj = c(0, 0.5),
       cex = 0.78, font = 3)
  text(
    0.00, row_y,
    sprintf(
      "%.3f (%.3f-%.3f)",
      dat$OR_per_1SD,
      dat$HC3_OR_per_1SD_CI_lower,
      dat$HC3_OR_per_1SD_CI_upper
    ),
    adj = c(0, 0.5), cex = 0.78
  )
  text(
    0.62, row_y, format_p(dat$HC3_p),
    adj = c(0, 0.5), cex = 0.78
  )
}

stem <- file.path(out_dir, figure_stem)
figure_height <- if (mi50) 5.45 else 4.55

ragg::agg_png(paste0(stem, ".png"), width = 7.1, height = figure_height,
              units = "in", res = 600, background = "white")
draw_forest()
dev.off()

ragg::agg_tiff(paste0(stem, ".tiff"), width = 7.1, height = figure_height,
               units = "in", res = 600, background = "white",
               compression = "lzw")
draw_forest()
dev.off()

svglite::svglite(paste0(stem, ".svg"), width = 7.1, height = figure_height,
                 bg = "white")
draw_forest()
dev.off()

grDevices::pdf(paste0(stem, ".pdf"), width = 7.1, height = figure_height,
               useDingbats = FALSE, bg = "white")
draw_forest()
dev.off()

cat("Forest plot written:", paste0(stem, ".{png,tiff,svg,pdf}"), "\n")
