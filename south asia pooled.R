# =========================================================
# SOUTH ASIA REGIONAL ANALYSIS PIPELINE (FULL CODE)
# =========================================================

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
# SOUTH ASIA COUNTRIES
# =========================================================
south_asia_countries <- c(
  "Afghanistan",
  "Bangladesh",
  "Bhutan",
  "India",
  "Maldives",
  "Nepal",
  "Pakistan",
  "Sri Lanka"
)

# =========================================================
# OUTPUT DIRECTORY
# =========================================================
base_out_dir <- file.path(
  "E:/From User/Downloads",
  "South_Asia_outputs"
)

if (!dir.exists(base_out_dir)) dir.create(base_out_dir)

# =========================================================
# READ ALL COUNTRY SHEETS AND COMBINE
# =========================================================
all_data <- lapply(south_asia_countries, function(ctry) {
  
  df <- read_excel(file_path, sheet = ctry) %>%
    mutate(country = ctry)
  
  return(df)
})

dat <- bind_rows(all_data)

# =========================================================
# DATA CLEANING
# =========================================================
dat <- dat %>%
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

dat$age_group_name <- factor(dat$age_group_name, levels = desired_order)
dat <- dat %>% filter(!is.na(age_group_name))

# =========================================================
# SOUTH ASIA POPULATION-WEIGHTED AGGREGATION
# =========================================================
sa_agg <- dat %>%
  group_by(age_group_name, year_id, rei_name) %>%
  summarise(
    sa_population = sum(population, na.rm = TRUE),
    
    sa_mean = sum(mean * population, na.rm = TRUE) / sa_population,
    sa_upper = sum(upper * population, na.rm = TRUE) / sa_population,
    sa_lower = sum(lower * population, na.rm = TRUE) / sa_population,
    
    .groups = "drop"
  )

# =========================================================
# LINEAR TREND ANALYSIS (SOUTH ASIA)
# =========================================================
linear_results <- sa_agg %>%
  group_by(age_group_name) %>%
  do({
    
    model <- lm(sa_mean ~ year_id, data = .)
    
    data.frame(
      intercept     = coef(model)[1],
      slope         = coef(model)[2],
      r_squared     = summary(model)$r.squared,
      adj_r_squared = summary(model)$adj.r.squared,
      p_value       = summary(model)$coefficients[2, 4]
    )
  }) %>%
  ungroup()

# =========================================================
# POLYNOMIAL MODEL COMPARISON
# =========================================================
poly_results <- sa_agg %>%
  group_by(age_group_name) %>%
  do({
    
    model_lin <- lm(sa_mean ~ year_id, data = .)
    
    model_poly <- lm(sa_mean ~ year_id + I(year_id^2), data = .)
    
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

# =========================================================
# SEGMENTED REGRESSION
# =========================================================
age_groups <- unique(sa_agg$age_group_name)
age_groups <- age_groups[!is.na(age_groups)]

segmented_results <- list()

for (ag in age_groups) {
  
  dat_sub <- sa_agg %>%
    filter(age_group_name == ag)
  
  lm_fit <- lm(sa_mean ~ year_id, data = dat_sub)
  
  seg_fit <- segmented(lm_fit, seg.Z = ~year_id, npsi = 1)
  
  bp <- summary(seg_fit)$psi
  sl <- slope(seg_fit)$year_id
  
  segmented_results[[as.character(ag)]] <- data.frame(
    age_group_name = as.character(ag),
    
    breakpoint     = bp[, "Est."],
    breakpoint_se  = bp[, "St.Err"],
    
    slope_before   = sl[1, "Est."],
    slope_after    = sl[2, "Est."]
  )
}

segmented_results_df <- bind_rows(segmented_results)

# =========================================================
# SAVE OUTPUTS
# =========================================================
excel_out <- file.path(
  base_out_dir,
  "South_Asia_all_results.xlsx"
)

write.xlsx(
  list(
    "Linear_Trend" = linear_results,
    "Polynomial_Model" = poly_results,
    "Segmented_Trend" = segmented_results_df,
    "South_Asia_Aggregated_Data" = sa_agg
  ),
  file = excel_out,
  overwrite = TRUE
)

# =========================================================
# FINAL MESSAGE
# =========================================================
cat("\nSouth Asia analysis completed successfully\n")
cat("Results saved at:\n", excel_out, "\n")