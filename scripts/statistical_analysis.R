# ==============================================================================
# statistical_analysis.R  -  Task 5 (5A Hypothesis Test + 5B lm() Model)
# ==============================================================================
# Working file for Task 5. Run it top to bottom (Ctrl/Cmd + Shift + Enter) from
# the project folder. When finished, the Task 5A block below gets moved into
# STEP 2 of app.R (the cleaning section is already in app.R, so it is NOT copied).
# ==============================================================================

library(tidyverse)
library(broom)

# ---- Setup: same cleaning as STEP 1 of app.R (needed so this file runs alone) ----

state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),        # drop statewide / unknown-county rows
    str_sub(area_fips, 1, 2) <= "56",            # 50 states + DC only
    industry_label != "Total_All_Industries",
    annual_avg_emplvl > 0, annual_avg_estabs > 0, annual_avg_wkly_wage > 0
  ) |>
  mutate(
    state_fips        = str_sub(area_fips, 1, 2),
    industry_clean    = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
    log_wkly_wage     = log(annual_avg_wkly_wage)
  ) |>
  left_join(state_lookup, by = "state_fips")

qcew_model <- qcew_clean |> filter(annual_avg_emplvl >= 50)   # small-county noise floor
qcew_5a    <- qcew_model |>
  filter(str_detect(industry_clean, regex("Information|Finance", ignore_case = TRUE)))

# Which industries are in the data? (Finance appears only after re-running fetch_bls_data.R)
count(qcew_clean, industry_clean)


# ==============================================================================
# TASK 5A: ONE-WAY ANOVA  (copy this block into STEP 2 of app.R when done)
# ==============================================================================
# Question: Do mean county weekly wages in the Information sector differ across
#           the 4 U.S. Census regions (Northeast, Midwest, South, West)?
# H0: The mean (log) weekly wage is the same in all 4 regions.
# H1: At least one region's mean is different.
# Decision rule: reject H0 if p-value < 0.05.

# 1. Keep only Information-sector counties that have a region assigned
anova_df <- qcew_5a |>
  filter(industry_clean == "Information Tech Media", !is.na(region))

# 2. Run the ANOVA on LOG wages (wages are right-skewed; logs make them closer to normal)
anova_fit  <- aov(log_wkly_wage ~ region, data = anova_df)
anova_tidy <- broom::tidy(anova_fit)        # table with F-statistic and p-value

# 3. Robustness check: Welch ANOVA does NOT assume equal spread in every region
welch_fit <- oneway.test(log_wkly_wage ~ region, data = anova_df, var.equal = FALSE)

# 4. Region averages in real dollars (for the plain-English conclusion)
anova_means <- anova_df |>
  group_by(region) |>
  summarise(Counties      = n(),
            `Mean Wage`   = mean(annual_avg_wkly_wage),
            `Median Wage` = median(annual_avg_wkly_wage)) |>
  arrange(desc(`Mean Wage`))

# 5. Tukey post-hoc test: WHICH pairs of regions differ?
anova_tukey <- broom::tidy(TukeyHSD(anova_fit))

# ---- Look at the results ----
nrow(anova_df)     # sample size (N)
anova_tidy         # F-statistic and p-value
welch_fit          # Welch check
anova_means        # dollars by region
anova_tukey        # pairwise comparisons

# ==============================================================================
# TASK 5B: lm() MODEL  (coming next)
# ==============================================================================
  # Question: How well do workplace size (workers_per_estab), number of businesses
  #           (annual_avg_estabs), and industry predict a county's weekly wage?
  # Model:    log(wage) = b0 + b1*log(workers_per_estab) + b2*log(annual_avg_estabs) + industry
  # Why logs: wages, workplace size and business counts are all right-skewed
  #           (a few huge counties). Logs pull in those long tails, make the
  #           relationship closer to a straight line, and let us read slopes as
  #           "% change in X -> % change in wage".
  
  # 1. Data: counties with 50+ workers (teammates' qcew_model), region known
  model_df <- qcew_model |> filter(!is.na(region))

# 2. Fit the model ONCE
wage_lm <- lm(log_wkly_wage ~ log(workers_per_estab) + log(annual_avg_estabs) + industry_clean,
              data = model_df)

# 3. Goodness of fit: N, R-squared, adjusted R-squared, F-statistic, p-value
wage_glance <- broom::glance(wage_lm)

# 4. Coefficient table + plain-English meaning of each slope
wage_tidy <- broom::tidy(wage_lm) |>
  mutate(
    Meaning = case_when(
      term == "(Intercept)" ~
        "Baseline: predicted log wage for Healthcare when both size measures equal 1",
      term == "log(workers_per_estab)" ~
        paste0("Doubling workers per business -> wages about ",
               round(100 * (2^estimate - 1), 1), "% higher"),
      term == "log(annual_avg_estabs)" ~
        paste0("Doubling the number of businesses -> wages about ",
               round(100 * (2^estimate - 1), 1), "% higher"),
      str_detect(term, "industry_clean") ~
        paste0(str_remove(term, "industry_clean"), " pays about ",
               round(100 * (exp(estimate) - 1), 1), "% vs. Healthcare (same size)")
    )
  )

# 5. Fitted values + residuals for the diagnostic plot
wage_aug <- broom::augment(wage_lm)

# ---- Look at the results ----
wage_glance |> select(nobs, r.squared, adj.r.squared, statistic, p.value, sigma)
wage_tidy

# 6. Linear trend plot: actual data + fitted lm line for each industry
ggplot(model_df, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry_clean)) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_y_log10(labels = scales::label_dollar()) +
  labs(title = "More businesses in a county, higher weekly wages",
       subtitle = "Each dot = one county-industry; lines = linear fit on log scales",
       x = "Number of establishments (log scale)", y = "Avg. weekly wage (log scale)",
       color = NULL, caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
  theme_minimal() + theme(legend.position = "top")

# 7. Residuals vs. fitted plot: should look like a flat, even cloud around 0
ggplot(wage_aug, aes(x = .fitted, y = .resid)) +
  geom_point(alpha = 0.2, size = 0.8) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "steelblue") +
  labs(title = "Residuals vs. Fitted",
       x = "Fitted log(weekly wage)", y = "Residual (actual - fitted)",
       caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
  theme_minimal()

# 8. Example prediction: a Retail county with 15 workers per store and 100 stores
example_row <- tibble(workers_per_estab = 15, annual_avg_estabs = 100,
                      industry_clean = "Retail Trade")
exp(predict(wage_lm, newdata = example_row, interval = "confidence"))  # back to dollars

