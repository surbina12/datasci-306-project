
# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------

qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
oews_nat <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
oews_msa <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

# 1. Audit missing values in each dataset

# OEWS Metropolitan Area
missing_oews_msa <- colSums(is.na(oews_msa))
print(missing_oews_msa)

# OEWS National
missing_oews_nat <- colSums(is.na(oews_nat))
print(missing_oews_nat)

# QCEW County
missing_qcew <- colSums(is.na(qcew_raw))
print(missing_qcew)


# 2. Check dataset dimensions

dim(oews_msa)
dim(oews_nat)
dim(qcew_raw)


# 3. Examine OEWS occupation group categories

oews_msa %>%
  count(o_group, sort = TRUE)

oews_nat %>%
  count(o_group, sort = TRUE)


# 4. Inspect observations with missing median annual wages

oews_msa %>%
  filter(is.na(a_median)) %>%
  select(area_title, occ_title, o_group, tot_emp, a_median) %>%
  head(10)

oews_nat %>%
  filter(is.na(a_median)) %>%
  select(area_title, occ_title, o_group, tot_emp, a_median) %>%
  head(10)

# 5. Inspect observations with missing median hourly wages

oews_msa %>%
  filter(is.na(h_median)) %>%
  select(area_title, occ_title, o_group, tot_emp, h_median) %>%
  head(10)

oews_nat %>%
  filter(is.na(h_median)) %>%
  select(area_title, occ_title, o_group, tot_emp, h_median) %>%
  head(10)

# --- END STEP 1b -------------------------------------------------------------
# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- c("TODO: Load your data in STEP 1")




