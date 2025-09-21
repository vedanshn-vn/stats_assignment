# PACKAGES (run once per session)
install.packages(setdiff(c("tidyverse","janitor","skimr","lubridate","broom","readxl","modelsummary"), installed.packages()[,1]))
library(tidyverse)   # dplyr, ggplot2, tibble, readr, tidyr, stringr, forcats
library(janitor)
library(skimr)
library(lubridate)
library(broom)
library(readxl)
library(modelsummary)

# DATA: use the object already in Environment (Placement_1_csv)
df <- Placement_1_csv |> clean_names()

# sanity peek
tibble::glimpse(df)
head(df, 10)

df <- df |>
  dplyr::mutate(across(where(is.character), readr::parse_guess))

tibble::glimpse(df)

# Start from your cleaned df
df <- Placement_1_csv |> janitor::clean_names()

# 1) Make 'placed' a factor with "No" as the baseline (so models compare to "No")
df <- df |>
  dplyr::mutate(
    placed = factor(placed, levels = c("No","Yes"))
  )

# 2) Make a numeric 0/1 version for some tasks
df <- df |>
  dplyr::mutate(placed01 = ifelse(placed == "Yes", 1, 0))

# 3) Treat salary 0 as "no salary" (set to NA) to avoid messing up averages
df <- df |>
  dplyr::mutate(
    salary_inr_lpa = dplyr::na_if(salary_inr_lpa, 0)
  )

# Peek so you SEE it worked
tibble::glimpse(df)

# How many rows, columns
print(dim(df))

# Count placed vs not placed (with %)
df |>
  dplyr::count(placed, name = "n") |>
  dplyr::mutate(pct = round(100*n/sum(n), 1)) |>
  print()

# Average CGPA overall and by placement
df |>
  dplyr::summarise(
    n = dplyr::n(),
    mean_cgpa = mean(cgpa, na.rm = TRUE),
    sd_cgpa   = sd(cgpa, na.rm = TRUE)
  ) |>
  print()

df |>
  dplyr::group_by(placed) |>
  dplyr::summarise(
    n = dplyr::n(),
    mean_cgpa = mean(cgpa, na.rm = TRUE),
    sd_cgpa   = sd(cgpa, na.rm = TRUE)
  ) |>
  print()

# Internships distribution (how many students did 0,1,2,...)
df |>
  dplyr::count(internships, name = "n", sort = TRUE) |>
  print()

# Salary summary among PLACED only
df |>
  dplyr::filter(placed == "Yes") |>
  dplyr::summarise(
    n = dplyr::n(),
    mean_salary = mean(salary_inr_lpa, na.rm = TRUE),
    median_salary = median(salary_inr_lpa, na.rm = TRUE),
    sd_salary = sd(salary_inr_lpa, na.rm = TRUE),
    min_salary = min(salary_inr_lpa, na.rm = TRUE),
    max_salary = max(salary_inr_lpa, na.rm = TRUE)
  ) |>

  # Use only placed students with non-missing salary 
  # Question 1 (1)
  df_lin <- df |>
  dplyr::filter(placed == "Yes", !is.na(salary_inr_lpa))

tibble::glimpse(df_lin)

# Q1 (1)

var_dict <- tibble::tibble(
  variable = c("cgpa","internships","placed","salary_inr_lpa"),
  type     = c("numeric (7–10 approx)","integer (0,1,2,3,...)","factor (No/Yes)","numeric (LPA)"),
  meaning  = c("Cumulative GPA",
               "Number of internships completed",
               "Placement outcome",
               "Annual salary (Lakhs INR per annum) for placed students; 0s treated as NA")
)
print(var_dict)

# Q1 (2)

M1 <- lm(salary_inr_lpa ~ 1,                data = df_lin)                 # intercept only
M2 <- lm(salary_inr_lpa ~ cgpa,            data = df_lin)                 # add CGPA
M3 <- lm(salary_inr_lpa ~ cgpa + internships, data = df_lin)              # add internships
M4 <- lm(salary_inr_lpa ~ cgpa * internships, data = df_lin)              # add interaction

# Compare models in one table (also opens in Viewer). File saved in project folder.
modelsummary::modelsummary(list(M1,M2,M3,M4),
                           statistic = "({p.value})", stars = TRUE, output = "models_Q1.html")

# Q1 (3)

lin_stats <- dplyr::bind_rows(
  broom::glance(M1) |> dplyr::mutate(model="M1"),
  broom::glance(M2) |> dplyr::mutate(model="M2"),
  broom::glance(M3) |> dplyr::mutate(model="M3"),
  broom::glance(M4) |> dplyr::mutate(model="M4")
) |>
  dplyr::select(model, r.squared, adj.r.squared, AIC, BIC, statistic, p.value, df, df.residual)

print(lin_stats)

#Q1 (4)

best <- M1   # change if you picked a different one
coefs <- coef(best)
print(coefs)

# Pretty equation string for your report (for M3 layout)
if (identical(best, M1)) {
  eqn <- paste0(
    "salary_inr_lpa = ",
    round(coefs[1],3), " + ",
    round(coefs["cgpa"],3),"*cgpa + ",
    round(coefs["internships"],3),"*internships"
  )
  cat(eqn, "\n")
}

#Q1 (5)

broom::tidy(best, conf.int = TRUE) |>
  dplyr::arrange(term) |>
  print()

# Q1 (6)

gl <- broom::glance(best)
gl$statistic    # F-statistic
gl$p.value      # p-value

# Q1 (7)

param <- "cgpa"   # change to "internships" if you prefer
tab <- summary(best)$coefficients
print(tab[param, , drop = FALSE])    # shows t-stat and p-value

ci <- confint(best)[param, , drop = FALSE]
print(ci)                              # 95% CI

# Agreement rule you can state:
# If CI excludes 0, it agrees with t/p that the effect is statistically significant.

#Regression 

# If not already in memory:
df_lin <- df |> dplyr::filter(placed == "Yes", !is.na(salary_inr_lpa))
M1 <- lm(salary_inr_lpa ~ 1, data = df_lin)
M2 <- lm(salary_inr_lpa ~ cgpa, data = df_lin)
M3 <- lm(salary_inr_lpa ~ cgpa + internships, data = df_lin)
M4 <- lm(salary_inr_lpa ~ cgpa * internships, data = df_lin)
best <- M1   # or whichever you chose

# Multi-model table (nice for pasting)
modelsummary::modelsummary(
  list(M1, M2, M3, M4),
  statistic = "({p.value})", stars = TRUE,
  gof_map = c("nobs","r.squared","adj.r.squared","aic","bic","rmse"),
  output = "models_Q1.html"
)

# Single “best model” table
modelsummary::modelsummary(
  best,
  estimate = "{estimate} ({std.error})",
  statistic = "p = {p.value}",
  gof_map = c("nobs","r.squared","adj.r.squared","aic","bic","rmse"),
  output = "best_model_Q1.html"
)



