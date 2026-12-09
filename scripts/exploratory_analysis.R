library(tidyverse)

oews_nat <-read_csv("data/bls_oews_national.csv")
oews_msa <-read_csv("data/bls_oews_msa.csv")

qcew_raw <- read_csv("data/bls_qcew_county.csv",
                     col_types = cols(area_fips = col_character()))

# ---- Explore ----
glimpse(qcew_raw)                       # column names + types
count(qcew_raw, industry_label)         # which industries we have
summary(qcew_raw$annual_avg_wkly_wage)  # wage range, any weird values

# ---- Task 3: Weighted vs. Unweighted ----
qcew_clean <- qcew_raw |>
  filter(!str_detect(area_fips, "(000|999)$"),   # drop statewide / unknown-county rows
         str_sub(area_fips, 1, 2) <= "56",         # 50 states + DC only
         industry_label != "Total_All_Industries",
         annual_avg_emplvl > 0,
         annual_avg_wkly_wage > 0)

task3 <- qcew_clean |>
  group_by(industry_label) |>
  summarise(
    n_counties        = n(),
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
    gap_pct           = 100 * (weighted_avg / unweighted_median - 1)
  ) |>
  arrange(desc(gap_pct))

task3

# ---- Task 3 chart: typical county vs. typical worker ----
qcew_clean <- qcew_clean |> mutate(industry = str_replace_all(industry_label, "_", " "))
task3      <- task3      |> mutate(industry = str_replace_all(industry_label, "_", " "))

ggplot(qcew_clean, aes(x = industry, y = annual_avg_wkly_wage)) +
  geom_violin(fill = "grey85", color = NA) +
  geom_boxplot(width = 0.12, outlier.shape = NA) +
  geom_point(data = task3, aes(y = weighted_avg), color = "red", size = 3) +
  scale_y_log10(labels = scales::label_dollar(accuracy = 1)) +
  labs(title    = "Typical County vs. Typical Worker: Weekly Wages by Industry",
       subtitle = "Violin/box = distribution across counties (box line = unweighted median)\nRed dot = employment-weighted average (typical worker)",
       x = NULL, y = "Average weekly wage (log scale)",
       caption = "Source: U.S. Bureau of Labor Statistics, QCEW") +
  theme_minimal()

# ---- Task 3: verify against official BLS US000 (private sector) ----
# Official values from BLS QCEW US000 rows (own_code 5), pulled once in the Console
bls_us000 <- tibble(
  industry_label = c("Information_Tech_Media", "Retail_Trade", "Healthcare_Social_Assistance"),
  bls_official   = c(3355, 809, 1243)
)

task3_verify <- task3 |>
  left_join(bls_us000, by = "industry_label") |>
  mutate(diff_pct = round(100 * (weighted_avg / bls_official - 1), 1)) |>
  select(industry, n_counties, unweighted_median, weighted_avg, bls_official, diff_pct, gap_pct)

task3_verify
