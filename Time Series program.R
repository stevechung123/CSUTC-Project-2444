# ============================================================
# Project 2444: Time-Series Regression for Data.xlsx
# Main approach:
#   1) Read annual data 
#   2) Build composite predictors:
#        - HouseholdVMT
#        - FreightVMT
#        - Urbanization
#   3) Fit GLS models with AR(1) errors
#   4) Fit first-difference robustness models
#   5) Run diagnostics and produce summaries
# ============================================================

# ----------------------------
# 0. Packages
# ----------------------------
required_packages <- c(
  "readxl",
  "dplyr",
  "stringr",
  "janitor",
  "nlme",
  "ggplot2",
  "lmtest",
  "sandwich",
  "broom"
)

new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages)
}

library(readxl)
library(dplyr)
library(stringr)
library(janitor)
library(nlme)
library(ggplot2)
library(lmtest)
library(sandwich)
library(broom)

# ----------------------------
# 1. Read the Excel file
# ----------------------------
#setwd("/Users/schung-local/Desktop/Research/CSUTC Project 2444 ")
file_path <- "/Users/schung-local/Desktop/Research/CSUTC Project 2444 /Data.xlsx"

# Read first sheet
dat_raw <- read_excel(file_path, sheet = 1)

# Clean column names
dat <- dat_raw %>%
  clean_names()

# Preview names
cat("Column names:\n")
print(names(dat))

# ----------------------------
# 2. Function to find columns
# ----------------------------
find_col <- function(data, patterns, required = TRUE) {
  nm <- names(data)
  idx <- rep(FALSE, length(nm))
  
  for (p in patterns) {
    idx <- idx | str_detect(nm, regex(p, ignore_case = TRUE))
  }
  
  hits <- nm[idx]
  
  if (length(hits) == 0) {
    if (required) {
      stop(
        paste0(
          "No column matched these patterns: ",
          paste(patterns, collapse = ", "),
          "\nAvailable columns are:\n",
          paste(nm, collapse = ", ")
        )
      )
    } else {
      return(character(0))
    }
  }
  
  hits
}

# ----------------------------
# 3. Identify key columns
#    Adjust patterns below if needed after checking names(dat)
# ----------------------------

# Year
year_col <- find_col(dat, c("^year$"))[1]

# Pollutants
pm25_col <- find_col(dat, c("^pm2_5$", "^pm25$", "pm_?2_?5"))[1]
pm10_col <- find_col(dat, c("^pm10$"))[1]
no2_col  <- find_col(dat, c("^no2$"))[1]

# Optional outcomes
co_col <- find_col(dat, c("^co$"), required = FALSE)
o3_col <- find_col(dat, c("^o3$", "^ozone$"), required = FALSE)
so2_col <- find_col(dat, c("^so2$"), required = FALSE)

# Household VMT
household_col <- find_col(
  dat,
  c("daily.*commute.*household", "household.*vmt", "daily_commute")
)[1]

# Freight-related VMT columns
# These are summed into a single FreightVMT predictor
freight_cols <- find_col(
  dat,
  c(
    "out.*state",
    "interstate",
    "irp",
    "local.*commercial",
    "delivery",
    "tractors",
    "vocational",
    "port.*drayage",
    "freight"
  ),
  required = FALSE
)

# Remove household if accidentally matched
freight_cols <- setdiff(freight_cols, household_col)

if (length(freight_cols) == 0) {
  stop("No freight-related VMT columns were found. Please review the column names and patterns.")
}

# Urbanization components
urban_low_col <- find_col(dat, c("developed.*low"))[1]
urban_med_col <- find_col(dat, c("developed.*medium"))[1]
urban_high_col <- find_col(dat, c("developed.*high"))[1]

cat("\nSelected columns:\n")
cat("Year:", year_col, "\n")
cat("PM2.5:", pm25_col, "\n")
cat("PM10:", pm10_col, "\n")
cat("NO2:", no2_col, "\n")
cat("Household VMT:", household_col, "\n")
cat("Freight VMT components:", paste(freight_cols, collapse = ", "), "\n")
cat("Urban low:", urban_low_col, "\n")
cat("Urban medium:", urban_med_col, "\n")
cat("Urban high:", urban_high_col, "\n")

# ----------------------------
# 4. Create modeling dataset
# ----------------------------
dat_model <- dat %>%
  mutate(
    Year = as.numeric(.data[[year_col]]),
    PM25 = as.numeric(.data[[pm25_col]]),
    PM10 = as.numeric(.data[[pm10_col]]),
    NO2  = as.numeric(.data[[no2_col]]),
    HouseholdVMT = as.numeric(.data[[household_col]]),
    FreightVMT = rowSums(across(all_of(freight_cols)), na.rm = TRUE),
    Urbanization = as.numeric(.data[[urban_low_col]]) +
      as.numeric(.data[[urban_med_col]]) +
      as.numeric(.data[[urban_high_col]])
  ) %>%
  arrange(Year)

# Optional outcomes if present
if (length(co_col) > 0) {
  dat_model <- dat_model %>%
    mutate(CO = as.numeric(.data[[co_col[1]]]))
}

if (length(o3_col) > 0) {
  dat_model <- dat_model %>%
    mutate(O3 = as.numeric(.data[[o3_col[1]]]))
}

if (length(so2_col) > 0) {
  dat_model <- dat_model %>%
    mutate(SO2 = as.numeric(.data[[so2_col[1]]]))
}

# ----------------------------
# 5. Optional scaling
#    Scaling helps interpretation and numerical stability
# ----------------------------
dat_model <- dat_model %>%
  mutate(
    HouseholdVMT_z = as.numeric(scale(HouseholdVMT)),
    FreightVMT_z = as.numeric(scale(FreightVMT)),
    Urbanization_z = as.numeric(scale(Urbanization))
  )

# ----------------------------
# 6. Quick plots
# ----------------------------
plot_series <- function(data, yvar, title_text) {
  ggplot(data, aes(x = Year, y = .data[[yvar]])) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(
      title = title_text,
      x = "Year",
      y = yvar
    ) +
    theme_minimal(base_size = 13)
}

print(plot_series(dat_model, "PM25", "PM2.5 over Time"))
print(plot_series(dat_model, "PM10", "PM10 over Time"))
print(plot_series(dat_model, "NO2",  "NO2 over Time"))
print(plot_series(dat_model, "HouseholdVMT", "Household VMT over Time"))
print(plot_series(dat_model, "FreightVMT", "Freight VMT over Time"))
print(plot_series(dat_model, "Urbanization", "Urbanization over Time"))

# ----------------------------
# 7. Correlation matrix
# ----------------------------
corr_dat <- dat_model %>%
  select(PM25, PM10, NO2, HouseholdVMT, FreightVMT, Urbanization)

cat("\nCorrelation matrix:\n")
print(round(cor(corr_dat, use = "pairwise.complete.obs"), 3))

# ----------------------------
# 8. GLS function with AR(1) errors
# ----------------------------
fit_gls_ar1 <- function(data, outcome) {
  formula_gls <- as.formula(
    paste0(outcome, " ~ HouseholdVMT_z + FreightVMT_z + Urbanization_z")
  )
  
  model <- gls(
    formula_gls,
    data = data,
    correlation = corAR1(form = ~ Year),
    method = "ML",
    na.action = na.omit
  )
  
  return(model)
}

# ----------------------------
# 9. Fit main GLS models
# ----------------------------
gls_pm25 <- fit_gls_ar1(dat_model, "PM25")
gls_pm10 <- fit_gls_ar1(dat_model, "PM10")
gls_no2  <- fit_gls_ar1(dat_model, "NO2")

cat("\n============================\n")
cat("GLS AR(1) Model: PM2.5\n")
cat("============================\n")
print(summary(gls_pm25))
cat("\nAIC:", AIC(gls_pm25), "\n")

cat("\n============================\n")
cat("GLS AR(1) Model: PM10\n")
cat("============================\n")
print(summary(gls_pm10))
cat("\nAIC:", AIC(gls_pm10), "\n")

cat("\n============================\n")
cat("GLS AR(1) Model: NO2\n")
cat("============================\n")
print(summary(gls_no2))
cat("\nAIC:", AIC(gls_no2), "\n")

# ----------------------------
# 10. Compare with OLS (optional)
# ----------------------------
ols_pm25 <- lm(PM25 ~ HouseholdVMT_z + FreightVMT_z + Urbanization_z, data = dat_model)
ols_pm10 <- lm(PM10 ~ HouseholdVMT_z + FreightVMT_z + Urbanization_z, data = dat_model)
ols_no2  <- lm(NO2  ~ HouseholdVMT_z + FreightVMT_z + Urbanization_z, data = dat_model)

cat("\n============================\n")
cat("OLS vs GLS AIC Comparison\n")
cat("============================\n")
print(data.frame(
  Model = c("PM25_OLS", "PM25_GLS", "PM10_OLS", "PM10_GLS", "NO2_OLS", "NO2_GLS"),
  AIC = c(AIC(ols_pm25), AIC(gls_pm25),
          AIC(ols_pm10), AIC(gls_pm10),
          AIC(ols_no2),  AIC(gls_no2))
))

# ----------------------------
# 11. Residual diagnostics
# ----------------------------
diagnose_gls <- function(model, title_text = "Model") {
  res <- residuals(model, type = "normalized")
  par(mfrow = c(1, 2))
  plot(res, type = "b", main = paste(title_text, "- Residuals"), ylab = "Residuals", xlab = "Index")
  acf(res, main = paste(title_text, "- Residual ACF"))
  par(mfrow = c(1, 1))
}

diagnose_gls(gls_pm25, "PM2.5 GLS")
diagnose_gls(gls_pm10, "PM10 GLS")
diagnose_gls(gls_no2,  "NO2 GLS")

# ----------------------------
# 12. First-difference robustness models
# ----------------------------
dat_diff <- dat_model %>%
  arrange(Year) %>%
  mutate(
    d_PM25 = PM25 - lag(PM25),
    d_PM10 = PM10 - lag(PM10),
    d_NO2  = NO2  - lag(NO2),
    d_HouseholdVMT = HouseholdVMT - lag(HouseholdVMT),
    d_FreightVMT = FreightVMT - lag(FreightVMT),
    d_Urbanization = Urbanization - lag(Urbanization)
  ) %>%
  mutate(
    d_HouseholdVMT_z = as.numeric(scale(d_HouseholdVMT)),
    d_FreightVMT_z = as.numeric(scale(d_FreightVMT)),
    d_Urbanization_z = as.numeric(scale(d_Urbanization))
  )

fd_pm25 <- lm(
  d_PM25 ~ d_HouseholdVMT_z + d_FreightVMT_z + d_Urbanization_z,
  data = dat_diff
)

fd_pm10 <- lm(
  d_PM10 ~ d_HouseholdVMT_z + d_FreightVMT_z + d_Urbanization_z,
  data = dat_diff
)

fd_no2 <- lm(
  d_NO2 ~ d_HouseholdVMT_z + d_FreightVMT_z + d_Urbanization_z,
  data = dat_diff
)

cat("\n============================\n")
cat("First-Difference Model: PM2.5\n")
cat("============================\n")
print(summary(fd_pm25))
cat("\nRobust SE:\n")
print(coeftest(fd_pm25, vcov = vcovHC(fd_pm25, type = "HC1")))

cat("\n============================\n")
cat("First-Difference Model: PM10\n")
cat("============================\n")
print(summary(fd_pm10))
cat("\nRobust SE:\n")
print(coeftest(fd_pm10, vcov = vcovHC(fd_pm10, type = "HC1")))

cat("\n============================\n")
cat("First-Difference Model: NO2\n")
cat("============================\n")
print(summary(fd_no2))
cat("\nRobust SE:\n")
print(coeftest(fd_no2, vcov = vcovHC(fd_no2, type = "HC1")))

# ----------------------------
# 13. Optional extra outcomes
# ----------------------------
if ("CO" %in% names(dat_model)) {
  gls_co <- gls(
    CO ~ HouseholdVMT_z + FreightVMT_z + Urbanization_z,
    data = dat_model,
    correlation = corAR1(form = ~ Year),
    method = "ML",
    na.action = na.omit
  )
  cat("\n============================\n")
  cat("GLS AR(1) Model: CO\n")
  cat("============================\n")
  print(summary(gls_co))
  cat("\nAIC:", AIC(gls_co), "\n")
}

if ("O3" %in% names(dat_model)) {
  gls_o3 <- gls(
    O3 ~ HouseholdVMT_z + FreightVMT_z + Urbanization_z,
    data = dat_model,
    correlation = corAR1(form = ~ Year),
    method = "ML",
    na.action = na.omit
  )
  cat("\n============================\n")
  cat("GLS AR(1) Model: O3\n")
  cat("============================\n")
  print(summary(gls_o3))
  cat("\nAIC:", AIC(gls_o3), "\n")
}

# ----------------------------
# 14. Export tidy coefficient tables
# ----------------------------
tidy_gls <- function(model, outcome_name) {
  tt <- summary(model)$tTable
  out <- data.frame(
    outcome = outcome_name,
    term = rownames(tt),
    estimate = tt[, "Value"],
    std_error = tt[, "Std.Error"],
    t_value = tt[, "t-value"],
    p_value = tt[, "p-value"],
    row.names = NULL
  )
  out
}

results_main <- bind_rows(
  tidy_gls(gls_pm25, "PM25"),
  tidy_gls(gls_pm10, "PM10"),
  tidy_gls(gls_no2, "NO2")
)

write.csv(results_main, "gls_main_results.csv", row.names = FALSE)

results_fd <- bind_rows(
  broom::tidy(fd_pm25) %>% mutate(outcome = "d_PM25"),
  broom::tidy(fd_pm10) %>% mutate(outcome = "d_PM10"),
  broom::tidy(fd_no2)  %>% mutate(outcome = "d_NO2")
)

write.csv(results_fd, "first_difference_results.csv", row.names = FALSE)

cat("\nSaved output files:\n")
cat("- gls_main_results.csv\n")
cat("- first_difference_results.csv\n")
