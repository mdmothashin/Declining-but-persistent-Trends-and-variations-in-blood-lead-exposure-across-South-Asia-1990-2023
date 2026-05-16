# =========================================================
# METHODS REFERENCES USED IN THE ANALYSIS
# =========================================================

# Data source:
# Global Burden of Disease Collaborative Network.
# Global Burden of Disease Study 2023 (GBD 2023)
# Lead Exposure Estimates 1990–2023.
# Seattle, United States of America:
# Institute for Health Metrics and Evaluation (IHME), 2025.

# =========================================================
# Statistical references
# =========================================================

# Linear regression:
# Montgomery DC, Peck EA, Vining GG.
# Introduction to Linear Regression Analysis.
# 5th ed. Wiley; 2012.

# Polynomial regression:
# Kutner MH, Nachtsheim CJ, Neter J, Li W.
# Applied Linear Statistical Models.
# 5th ed. McGraw-Hill; 2005.

# Segmented regression:
# Muggeo VMR.
# Estimating regression models with unknown break-points.
# Statistics in Medicine. 2003;22(19):3055–3071.
# doi:10.1002/sim.1545

# Segmented R package:
# Muggeo VMR.
# segmented: An R Package to Fit Regression Models
# with Broken-Line Relationships.
# R News. 2008;8(1):20–25.

# AIC:
# Akaike H.
# A new look at the statistical model identification.
# IEEE Transactions on Automatic Control.
# 1974;19(6):716–723.

# BIC:
# Schwarz G.
# Estimating the dimension of a model.
# Annals of Statistics.
# 1978;6(2):461–464.

# ggplot2:
# Wickham H.
# ggplot2: Elegant Graphics for Data Analysis.
# Springer-Verlag New York; 2016.

# =========================================================
# LOAD PACKAGES
# =========================================================

rm(list = ls())

library(openxlsx)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(segmented)

# =========================================================
# FILE PATH
# =========================================================

file_path <- "E:/From User/Downloads/for analysis (2).xlsx"

# =========================================================
# SELECT COUNTRY SHEET
# =========================================================

sheet_to_read <- "Afghanistan"

# =========================================================
# OUTPUT DIRECTORIES
# =========================================================

country_name <- gsub("[^A-Za-z0-9]+", "_", sheet_to_read)

base_out_dir <- file.path(
  "E:/From User/Downloads",
  paste0(country_name, "_outputs")
)

if (!dir.exists(base_out_dir)) dir.create(base_out_dir)

trend_dir <- file.path(base_out_dir, "trend_plots")
if (!dir.exists(trend_dir)) dir.create(trend_dir)

seg_dir <- file.path(base_out_dir, "segmented_plots")
if (!dir.exists(seg_dir)) dir.create(seg_dir)

# =========================================================
# READ DATA
# =========================================================

dat_raw <- read_excel(file_path, sheet = sheet_to_read)

# =========================================================
# DATA CLEANING
# =========================================================

dat_raw <- dat_raw %>%
  mutate(
    age_group_name = trimws(age_group_name),
    rei_name       = trimws(rei_name),
    year_id        = as.numeric(year_id),
    population     = as.numeric(population),
    mean           = as.numeric(mean),
    upper          = as.numeric(upper),
    lower          = as.numeric(lower)
  ) %>%
  distinct()

dat <- dat_raw %>%
  dplyr::select(
    age_group_name,
    year_id,
    rei_id,
    rei_name,
    population,
    mean,
    upper,
    lower
  )

# =========================================================
# AGE GROUP ORDER
# =========================================================

desired_order <- c(
  "Neonates",
  "<1",
  "<5",
  "0 to 14",
  "<20",
  "25+"
)

dat$age_group_name <- factor(
  dat$age_group_name,
  levels = desired_order
)

dat <- dat %>%
  filter(!is.na(age_group_name))

# =========================================================
# LINEAR TREND ANALYSIS
# =========================================================

linear_results <- dat %>%
  group_by(age_group_name) %>%
  do({
    
    model <- lm(mean ~ year_id, data = .)
    
    data.frame(
      intercept      = coef(model)[1],
      slope          = coef(model)[2],
      r_squared      = summary(model)$r.squared,
      adj_r_squared  = summary(model)$adj.r.squared,
      p_value        = summary(model)$coefficients[2, 4]
    )
    
  }) %>%
  ungroup()

print(linear_results)

# =========================================================
# POLYNOMIAL REGRESSION
# =========================================================

poly_results <- dat %>%
  group_by(age_group_name) %>%
  do({
    
    model_lin <- lm(mean ~ year_id, data = .)
    
    model_poly <- lm(
      mean ~ year_id + I(year_id^2),
      data = .
    )
    
    data.frame(
      linear_r2   = summary(model_lin)$r.squared,
      poly_r2     = summary(model_poly)$r.squared,
      linear_aic  = AIC(model_lin),
      poly_aic    = AIC(model_poly),
      linear_bic  = BIC(model_lin),
      poly_bic    = BIC(model_poly),
      better_model = ifelse(
        AIC(model_poly) < AIC(model_lin),
        "Polynomial",
        "Linear"
      )
    )
    
  }) %>%
  ungroup()

print(poly_results)

# =========================================================
# SEGMENTED REGRESSION
# =========================================================

age_groups <- unique(dat$age_group_name)
age_groups <- age_groups[!is.na(age_groups)]

segmented_results <- list()

for (ag in age_groups) {
  
  dat_sub <- dat %>%
    filter(age_group_name == ag)
  
  lm_fit <- lm(mean ~ year_id, data = dat_sub)
  
  seg_fit <- segmented(
    lm_fit,
    seg.Z = ~year_id,
    npsi = 1
  )
  
  bp <- summary(seg_fit)$psi
  sl <- slope(seg_fit)$year_id
  
  segmented_results[[as.character(ag)]] <- data.frame(
    age_group_name  = as.character(ag),
    
    breakpoint      = bp[, "Est."],
    breakpoint_se   = bp[, "St.Err"],
    
    slope_before    = sl[1, "Est."],
    slope_before_se = sl[1, "St.Err."],
    slope_before_lci = sl[1, "CI(95%).l"],
    slope_before_uci = sl[1, "CI(95%).u"],
    
    slope_after     = sl[2, "Est."],
    slope_after_se  = sl[2, "St.Err."],
    slope_after_lci = sl[2, "CI(95%).l"],
    slope_after_uci = sl[2, "CI(95%).u"]
  )
  
}

segmented_results_df <- bind_rows(segmented_results)

print(segmented_results_df)

# =========================================================
# SAVE RESULTS
# =========================================================

excel_out <- file.path(
  base_out_dir,
  paste0(country_name, "_all_results.xlsx")
)

write.xlsx(
  list(
    "Linear_Trend" = linear_results,
    "Linear_vs_Polynomial" = poly_results,
    "Segmented_Trend" = segmented_results_df
  ),
  file = excel_out,
  overwrite = TRUE
)

cat("\nAnalysis completed for:", sheet_to_read, "\n")
cat("Results saved at:\n", excel_out, "\n")