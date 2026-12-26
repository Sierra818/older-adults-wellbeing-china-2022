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

# Background demographic/lifestyle block + Andersen domains: binary logistic sensitivity analysis.
# Outputs: Background_Logistic_Sensitivity_HC3_3914.csv/.xlsx and
#          Background_Logistic_Sensitivity_Model_Fit_3914.csv

suppressPackageStartupMessages(library(openxlsx))

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
input <- file.path(.wellbeing_data_dir, "4087_analysis_dataset",
                   "Wellbeing_Primary_3914_Analysis_Data.csv")
dat <- read.csv(input, check.names = FALSE, fileEncoding = "UTF-8-BOM")
stopifnot(nrow(dat) == 3914L)

y <- dat$low_wellbeing
stopifnot(all(y == as.integer(dat$well_being < 13)))

# Same 11 background indicators and reference levels as the OLS background sensitivity analysis.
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
  ~ age_ge70 + female + region + urban + married + children + smoking + alcohol,
  data = bg
)

predisposing <- c("neuroticism", "self_efficacy", "family_social_status")
enabling <- c("perceived_social_support", "family_health_score", "neighbourhood_relationships")
need <- c("sleep_quality", "loneliness_score", "quality_of_life")
X_predisposing <- as.matrix(dat[predisposing])
X_enabling <- as.matrix(dat[enabling])
X_need <- as.matrix(dat[need])

models <- list(
  "Model 1: Background" = X_bg,
  "Model 2: + Predisposing" = cbind(X_bg, X_predisposing),
  "Model 3: + Enabling" = cbind(X_bg, X_predisposing, X_enabling),
  "Model 4: + Need" = cbind(X_bg, X_predisposing, X_enabling, X_need)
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

coef_rows <- list()
summary_rows <- list()
for (model_name in names(models)) {
  X <- models[[model_name]]
  fit <- suppressWarnings(glm.fit(x = X, y = y, family = binomial(link = "logit"), intercept = FALSE))
  stopifnot(fit$converged)
  # glm.fit returns a list; restore the glm/lm methods used by logLik(), AIC(), and BIC().
  fit$y <- y
  class(fit) <- c("glm", "lm")
  mu <- fitted(fit, type = "response")
  W <- mu * (1 - mu)
  bread <- solve(crossprod(X * sqrt(W)))
  leverage <- W * rowSums((X %*% bread) * X)
  if (any(leverage >= 1)) stop("HC3 leverage reached 1; denominator invalid")
  adjusted_score <- X * ((y - mu) / (1 - leverage))
  V <- bread %*% crossprod(adjusted_score) %*% bread
  beta <- fit$coefficients
  se <- sqrt(diag(V))
  z <- beta / se
  p <- 2 * pnorm(abs(z), lower.tail = FALSE)
  crit <- qnorm(0.975)
  coef_rows[[model_name]] <- data.frame(
    model = model_name, term = names(beta), Label = unname(labels[names(beta)]),
    B = unname(beta), HC3_SE = unname(se), z = unname(z), p = unname(p),
    OR = unname(exp(beta)),
    OR_CI_lower = unname(exp(beta - crit * se)),
    OR_CI_upper = unname(exp(beta + crit * se)),
    stringsAsFactors = FALSE
  )
  ll_model <- as.numeric(logLik(fit))
  null_mu <- mean(y)
  ll_null <- sum(y * log(null_mu) + (1 - y) * log(1 - null_mu))
  cox_snell <- 1 - exp((2 / length(y)) * (ll_null - ll_model))
  nagelkerke <- cox_snell / (1 - exp((2 / length(y)) * ll_null))
  summary_rows[[model_name]] <- data.frame(
    Model = model_name, N = length(y), Events = sum(y), Parameters = ncol(X) - 1L,
    McFadden_pseudo_R2 = 1 - ll_model / ll_null,
    Nagelkerke_pseudo_R2 = nagelkerke,
    AIC = AIC(fit), BIC = BIC(fit), Converged = fit$converged,
    stringsAsFactors = FALSE
  )
}
coef_df <- do.call(rbind, coef_rows)
rownames(coef_df) <- NULL
summary_df <- do.call(rbind, summary_rows)
rownames(summary_df) <- NULL

write.csv(coef_df, file.path(out_dir, "Background_Logistic_Sensitivity_HC3_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(summary_df, file.path(out_dir, "Background_Logistic_Sensitivity_Model_Fit_3914.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

wb <- createWorkbook()
addWorksheet(wb, "OR_HC3")
writeData(wb, "OR_HC3", coef_df)
addWorksheet(wb, "Model_Fit")
writeData(wb, "Model_Fit", summary_df)
saveWorkbook(wb, file.path(out_dir, "Background_Logistic_Sensitivity_HC3_3914.xlsx"), overwrite = TRUE)

cat("Background demographic/lifestyle block logistic sensitivity complete.\n")
cat("Models:", paste(names(models), collapse = "; "), "\n")
cat("Outputs written to:", out_dir, "\n")
