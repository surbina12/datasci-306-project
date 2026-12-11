# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom", "ggridges", "ggrepel", "usmap"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `#(STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(ggridges)   # ridgeline chart (Erin, Task 4)
library(ggrepel)    # non-overlapping labels in bubble chart (Erin, Task 4)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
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

# ==============================================================================
# (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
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

#load the QCEW county-level dataset
#character columns preserve FIPS codes and industry codes, including leading zeros
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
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

# 1b. (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------
# --- STEP 1b: Clean, Audit & Engineer Features --------------------------

#define states considered coastal for the QCEW geographic comparison
coastal_states <- c("AL","AK","CA","CT","DE","FL","GA","HI","LA","ME","MD","MA",
                    "MS","NH","NJ","NY","NC","OR","RI","SC","TX","VA","WA","DC")
# ---- Missing Value Audit ----
#count missing (NA) values in each column of the raw datasets
#missing values are retained unless a specific calculation requires that field
missing_qcew <- colSums(is.na(qcew_raw))
missing_oews_nat <- colSums(is.na(oews_nat))
missing_oews_msa <- colSums(is.na(oews_msa))

# ---- QCEW Country Data Cleaning and Feature Engineering ----

#remove non-county aggregate records, terrirories, and all-industry totals,
#and records with non-positive employment, establishment, or wage values
qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    industry_label != "Total_All_Industries",
    annual_avg_emplvl > 0, annual_avg_estabs > 0, annual_avg_wkly_wage > 0
  ) |>
  mutate(
    #extract the two-digit state FIPS code for joining with the state lookup
    state_fips = str_sub(area_fips, 1, 2),
    
    #replace underscores with spaces to make industry labels easier to read
    industry_clean = str_replace_all(industry_label, "_", " "),
    
    #calculate average number of workers per establishment
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
    
    ##calculate natural log of average weekly wages
    log_wkly_wage = log(annual_avg_wkly_wage)
  ) |>
  
  #add state abbr. and census regions using the state FIPS lookup
  left_join(state_lookup, by = "state_fips") |>
  
  #classify each state as coastal or inland based on state abbr
  mutate(coastal = if_else(state_abbr %in% coastal_states, "Coastal", "Inland"))

#create subset excluding county-industry records with <50 employees
#this subset intended for MODEL AND DISTRIBUTION ANALYSES
qcew_model <- qcew_clean |> filter(annual_avg_emplvl >= 50)        # lm() + distribution plots

#create industry subset w/  information and finance records
#this subset is for corresponding HYPOTHESIS TEST
qcew_5a    <- qcew_model |>                                         # hypothesis test
  filter(str_detect(industry_clean, regex("Information|Finance", ignore_case = TRUE)))

# ---- OEWS national occupation data ----

#create lookup connecting detailed occupations to major occupation family
soc_lookup <- oews_nat |>
  filter(o_group == "major") |>
  transmute(soc_prefix = str_sub(occ_code, 1, 2), soc_family = occ_title)

#keep detailed occupation records with positive annual median wages
oews_nat_clean <- oews_nat |>
  filter(o_group == "detailed", !is.na(a_median), a_median > 0) |>
  mutate(
    #extract two-digit SOC prefix to identify major occupation family
    soc_prefix   = str_sub(occ_code, 1, 2),
    
    #compare 90th percentile wage to 10th percentile wage
    #NA if percentile is missing or negative
    spread_ratio = if_else(
      !is.na(a_pct10) & a_pct10 > 0 &
        !is.na(a_pct90) & a_pct90 > 0,
      a_pct90 / a_pct10,
      NA_real_
    ),
    #measure diff between mean and median annual wages
    pay_skew     = (a_mean - a_median) / a_median
  ) |>
  #add broader occupation family to each detailed occupation
  left_join(soc_lookup, by = "soc_prefix")

oews_nat_range <- oews_nat_clean |>
  filter(
    !is.na(a_pct10), a_pct10 > 0,
    !is.na(a_pct90), a_pct90 > 0
  )
#keep detailed metro occupation records with positive median wages
oews_msa_clean <- oews_msa |>
  filter(o_group == "detailed", !is.na(a_median), a_median > 0) |>
  mutate(
    #simplify metro area names for easier display
    metro_short  = str_replace(area_title, "-[^,]*,", ","),
    
    #calculate wage spread between 90th and 10th percentiles 
    spread_ratio = if_else(
      !is.na(a_pct10) & a_pct10 > 0 &
        !is.na(a_pct90) & a_pct90 > 0,
      a_pct90 / a_pct10,
      NA_real_
    )
  )
# ---- 5. Metropolitan Pay Premium ----

#match each metro occupation to national median wage
#calculate percentage diff between metro and national wages
msa_premium <- oews_msa_clean |>
  left_join(oews_nat_clean |> select(occ_code, a_median_nat = a_median), by = "occ_code") |>
  mutate(metro_pay_premium = 100 * (a_median - a_median_nat) / a_median_nat)

# ---- Audit table ----
#summarize number of records before and after each cleaning step
#this table can be used to document data filtering in the dashboard 
audit_log <- tibble(
  Dataset      = c("QCEW county", "QCEW model subset", "OEWS national", "OEWS national (range plots)", "OEWS metro"),
  `Raw rows`   = c(nrow(qcew_raw), nrow(qcew_clean), nrow(oews_nat), nrow(oews_nat_clean), nrow(oews_msa)),
  `Clean rows` = c(nrow(qcew_clean), nrow(qcew_model), nrow(oews_nat_clean), nrow(oews_nat_range), nrow(oews_msa_clean)),
  `What was removed` = c(
    "000/999 rows, territories, Total_All_Industries, non-positive values",
    "Counties with fewer than 50 average employees (small-area noise)",
    "Non-detailed o_group rows, NA/non-positive a_median",
    "Rows missing or with non-positive a_pct10 or a_pct90",
    "Non-detailed o_group rows, NA/non-positive a_median"
  )
)

# --- END STEP 1b -------------------------------------------------------------

#Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
#filter_choices <- c("Load your data in STEP 1")
filter_choices <- sort(unique(qcew_clean$industry_clean))

# ==============================================================================
# (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------
# Task 5A: One-Way ANOVA - do Information-sector county weekly wages differ by Census region?
# H0: mean (log) weekly wage is the same in all 4 regions | H1: at least one region differs
# Decision rule: reject H0 if p-value < 0.05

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

# 6. Pull out the numbers we display on Tab 3
anova_F    <- anova_tidy$statistic[1]
anova_p    <- anova_tidy$p.value[1]
anova_df1  <- anova_tidy$df[1]
anova_df2  <- anova_tidy$df[2]
anova_decision <- if_else(anova_p < 0.05, "Reject H0", "Fail to reject H0")

# --- END STEP 2 --------------------------------------------------------------

# ==============================================================================
# TASK 3: "TYPICAL COUNTY" vs. "TYPICAL WORKER" (Erin's analysis, moved from
# exploratory_analysis.R so it shows on Tab 2). Uses the shared qcew_clean above.
# ==============================================================================
task3 <- qcew_clean |>
  group_by(industry_label, industry_clean) |>
  summarise(
    n_counties        = n(),
    total_emp         = sum(annual_avg_emplvl),
    unweighted_median = median(annual_avg_wkly_wage),                         # typical county
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), # typical worker
    .groups = "drop"
  ) |>
  mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1)) |>
  arrange(desc(gap_pct))

# Official BLS US000 national private-sector (own_code 5) average weekly wages, 2024 annual average.
# Source: BLS QCEW Data Viewer (https://data.bls.gov/cew/apps/data_views/data_views.htm),
# U.S. total for NAICS 51, 44-45 and 62. Typed in by hand so app.R makes no live BLS API calls.
bls_us000 <- tibble(
  industry_label = c("Information_Tech_Media", "Retail_Trade", "Healthcare_Social_Assistance"),
  bls_official   = c(3355, 809, 1243)
)

task3_verify <- task3 |>
  left_join(bls_us000, by = "industry_label") |>
  mutate(diff_pct = 100 * (weighted_avg / bls_official - 1))

# ==============================================================================
# TASK 4 HELPERS (Erin's charts, moved from task4.R)
# ==============================================================================
# Occupation family lookup (2-digit SOC prefix -> readable name) for the dumbbell chart
soc_families <- tibble(
  family = c("11","13","15","17","29","35","41","43","47","51","53"),
  family_name = c("Management","Business & Finance","Computer & Math","Engineering",
                  "Healthcare Practitioners","Food Prep & Serving","Sales",
                  "Office & Admin","Construction","Production","Transportation"))
family_choices <- setNames(soc_families$family, soc_families$family_name)
state_choices  <- sort(unique(qcew_clean$state_abbr))
# Erin: only occupations found in 20+ metros (with 500+ workers) so the bubble chart has enough points
occ_choices <- oews_msa |>
  filter(o_group == "detailed", !is.na(loc_quotient), tot_emp >= 500) |>
  count(occ_title) |>
  filter(n >= 20) |>
  pull(occ_title) |>
  sort()


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Where Work Pays", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    # --- Sidebar Filters for Tab 2 (Charts) ---
    #(STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices, selected = "Information Tech Media"),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50, ticks = FALSE),
        selectizeInput("selected_states", "States to compare (ridgeline)", choices = state_choices,
                       selected = c("CA", "TX", "NY", "OH", "MI"), multiple = TRUE,
                       options = list(maxItems = 8)),
        selectInput("selected_family", "Occupation family (dumbbell)", choices = family_choices, selected = "15"),
        selectInput("selected_occ", "Occupation (bubble chart)", choices = occ_choices, selected = "Software Developers"),
        radioButtons("bar_which", "Bar chart shows", choices = c("Highest", "Lowest"), selected = "Highest", inline = TRUE),
        radioButtons("strip_measure", "Strip plot wage measure",
                     choices = c("Entry (10th pct)" = "a_pct10", "Median" = "a_median", "Senior (90th pct)" = "a_pct90"),
                     selected = "a_median")
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 360px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),
    
    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: How Industry, Location & Career Stage Shape U.S. Wages", style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Focus area: Industry Spotlight. "),
              "We compare three private-sector industries - Information (tech & media), Healthcare, and Retail - to see how much a worker's pay depends on ",
              "which industry they work in, where their county is, how big local workplaces are, and how far they are in their career.",
              style = "color: #4a5568;"),
            p(tags$b("Datasets (3 of 4 BLS sources): "),
              tags$b("QCEW 2024 county data"), " (bls_qcew_county.csv - weekly wages, jobs, and business counts for every U.S. county), ",
              tags$b("OEWS national occupation data"), " (bls_oews_national.csv - entry-level, median, and senior pay for ~800 detailed occupations), and ",
              tags$b("OEWS metro-area data"), " (bls_oews_msa.csv - the same pay data for each metro area, used for the concentration-vs-pay chart).",
              style = "color: #4a5568;"),
            h4("Research questions", style = "font-weight: 600;"),
            tags$ol(
              tags$li(tags$b("Industry & region: "), "Which industries pay the most, and do Information-sector wages differ across the four U.S. Census regions? ",
                      tags$span("(Tab 2 charts + Task 5A ANOVA)", style = "color: #64748b;")),
              tags$li(tags$b("Workplace scale: "), "Do average workplace size, the number of businesses, and industry predict a county's weekly wage? ",
                      tags$span("(Task 5B lm() model)", style = "color: #64748b;")),
              tags$li(tags$b("Career pay gaps: "), "Which occupation families have the biggest gap between entry-level (10th percentile) and senior (90th percentile) pay, and do metros where a job is concentrated pay more for it? ",
                      tags$span("(Tab 2 charts: dumbbell & bubble scatter)", style = "color: #64748b;"))
            )
          )
        ),
        
        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("All cleaning runs once when the app starts (top of app.R). QCEW: area_fips is read as text so leading zeros survive; statewide/unknown rows ",
              "(ending in 000/999), territories (FIPS > 56), the Total_All_Industries row, and non-positive values are removed; county-industries with fewer ",
              "than 50 workers are excluded from distributions and models to limit small-county noise; in the metro data, metros with fewer than 500 workers in a job are dropped from the bubble chart. OEWS: only o_group == \"detailed\" rows are kept to avoid ",
              "counting the same workers up to 5 times, and top-coded or suppressed wages stay NA and are dropped only from the charts that need them. ",
              "We do not use bls_timeseries.csv, so the 2025-10-01 missing-month gap does not apply to our analysis."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 12,
            p("Derived columns created during cleaning and where they are used:"),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3): Typical County vs. Typical Worker",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_1", height = 360),
            p(tags$b("Insight: "), "For every industry the typical worker (dot) earns more than the typical county (box line), because big, high-paying ",
              "metro counties hold most of the jobs. The gap is extreme in Information: the median county pays about $1,240/week, but the average ",
              "Information worker earns about $3,390 (+174%), because tech and media jobs are packed into a few hubs. Healthcare (+21%) and Retail (+24%) ",
              "are spread much more evenly across the country. Use the sidebar slider to drop small counties and watch the boxes shift.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("task3_table"),
            p(tags$b("BLS US000 check: "), "This table uses ALL counties (the KPI cards above follow the sidebar slider). Our employment-weighted averages land within about 1% of BLS's official national (US000) private-sector ",
              "weekly wages. The small differences are expected: counties whose data BLS suppresses for confidentiality (disclosure code \"N\") ",
              "are missing from our county file but are included in the official national total.",
              style = "margin-top: 8px; color: #4a5568; font-size: 13px;")
          )
        ),
        
        # Charts 2 & 3 (Erin - Task 4)
        fluidRow(
          box(
            title = "Chart 2: Ridgeline - County Wages by State",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_2", height = 360),
            p(tags$b("Insight: "), "(Default view: Information) Within the same industry, the state matters. California counties have the highest median in all three industries ",
              "(e.g., Information about $1,590/week vs. about $1,230 in Ohio), and each state's ridge is wide - rural and metro counties in the same state ",
              "can differ by hundreds of dollars a week. Change the industry or states in the sidebar to compare.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: Dumbbell - Entry-Level vs. Senior Pay",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_3", height = 360),
            p(tags$b("Insight: "), "Career upside varies hugely by job. In Computer & Math, Computer and Information Research Scientists go from about $81K ",
              "(10th percentile) to $232K (90th) - a $151K gap. Pick Food Prep & Serving and the biggest gaps are only about $50-60K. ",
              "Jobs whose 90th percentile is top-coded by BLS (50 occupations, e.g., many physicians) are left out because their true top pay is unknown.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 4 (Erin - Task 4): full-width map
        fluidRow(
          box(
            title = "Chart 4: Choropleth Map - Where the Selected Industry Pays the Most",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_4", height = 420),
            p(tags$b("Insight: "), "(Default view: Information) For Information, the top-paying counties (500+ workers) are the San Francisco Bay Area (San Mateo, Santa Clara, San Francisco, Alameda), ",
              "Seattle's King County, and the Boston area - plus one surprise, rural Crook County, Oregon, home to large tech data centers. ",
              "The lowest state medians are in the Midwest and South (Indiana, Missouri, Arkansas, about $1,000/week). Healthcare looks different: ",
              "its peaks are hospital towns such as Olmsted County, MN (Mayo Clinic). Grey counties are suppressed by BLS for confidentiality.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Charts 5 & 6
        fluidRow(
          box(
            title = "Chart 5: Bubble Scatter - Does Job Concentration Mean Higher Pay?",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_5", height = 380),
            p(tags$b("Insight: "), "It depends on the job. For Software Developers, metros with more developers pay much more (correlation r = 0.60): ",
              "San Jose has 7x the U.S. concentration and a $208K median. For Registered Nurses the link is slightly negative (r = -0.20), and for ",
              "Electricians there is none - pay for those jobs follows local cost of living, not clustering. Metros with fewer than 500 workers in the ",
              "job are left out so tiny areas with extreme location quotients don't distort the chart.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 6: Horizontal Bar - Highest & Lowest Paying Jobs",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 380),
            p(tags$b("Insight: "), "The best-paid jobs with a published median are physicians, airline pilots, and nurse anesthetists at about $210K-$240K a year; ",
              "the lowest are fast-food cooks, restaurant hosts, and counter workers at about $30K - roughly an 8x difference. ",
              "Surgeons and some other doctors would rank even higher, but BLS top-codes their pay, so they are not shown.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 7 (Erin - Task 4): bonus strip plot
        fluidRow(
          box(
            title = "Chart 7: Jittered Strip Plot - Pay Spread Within Occupation Families",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_7", height = 400),
            p(tags$b("Insight: "), "Family medians climb from about $34K in Food Prep & Serving to about $107K in Management. ",
              "Healthcare Practitioners have the widest spread (about $37K to $238K) - the same family holds both aides-level and physician pay. ",
              "Transportation looks low overall but has one far-right dot: airline pilots. Bigger dots are jobs with more workers. ",
              "Switch the sidebar measure to compare entry-level and senior pay.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # =======================================================================
      tabItem(
        tabName = "model",
        # ---- Task 5A: Statistical Hypothesis Test ----
        fluidRow(
          box(
            title = "Task 5A: Do Information-Sector County Wages Differ by U.S. Census Region? (One-Way ANOVA)",
            status = "warning", solidHeader = TRUE, width = 12,
            p(tags$b("Question: "), "Is the average weekly wage in Information-sector (NAICS 51) counties the same in the Northeast, Midwest, South, and West?"),
            tags$ul(
              tags$li(tags$b("H0 (null): "), "Average Information-sector county wages are the same in all 4 regions - where a county is located makes no difference."),
              tags$li(tags$b("H1 (alternative): "), "At least one region's average Information-sector wage is different from the others.")
            ),
            p(tags$b("Method: "), "One-way ANOVA (aov) on log(weekly wage), because county wages are right-skewed and logs make them closer to normal. ",
              "Counties with fewer than 50 Information workers are excluded to avoid small-county noise. Significance level: alpha = 0.05.",
              style = "color: #4a5568;"),
            tableOutput("hypothesis_test_table"),
            fluidRow(style = "margin-left: 0; margin-right: 0;",
              column(6, h4("Average weekly wage by region", style = "font-weight: 600;"), tableOutput("anova_means_table")),
              column(6, h4("Which regions differ? (Tukey post-hoc)", style = "font-weight: 600;"), tableOutput("anova_tukey_table"))
            ),
            uiOutput("anova_conclusion")
          )
        ),
        
        # ---- Task 5B: Model Rationale ----
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Do Workplace Size, Business Count & Industry Predict County Wages? (lm)", style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Target: "), "log(average weekly wage) for each county-industry in 2024 QCEW data. ",
              tags$b("Predictors: "), "log(workers per establishment) = average workplace size; log(number of establishments) = how big/urban the local industry is; and industry (categorical, Healthcare = baseline).",
              style = "color: #4a5568;"),
            p(tags$b("Why lm() fits: "), "Wages, workplace size, and business counts are all heavily right-skewed (a few giant counties). On log scales the relationships are close to straight lines, ",
              "so a linear model is appropriate and each slope reads as a percentage effect. Rows are filtered the same way as the rest of the app (counties only, 50 states + DC, positive values, 50+ workers).",
              style = "color: #4a5568;"),
            uiOutput("lm_equation")
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        
        # ---- Live Prediction Inputs + Benchmark Plot ----
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Industry", choices = filter_choices),
            numericInput("pred_estabs", "Number of establishments in the county (businesses)", value = 100, min = 3, max = 50000, step = 10),
            sliderInput("pred_wpe", "Workers per establishment (average workplace size)", min = 1, max = 100, value = 12, step = 1),
            p("Typical county values: ~90 establishments and ~11 workers per establishment.",
              style = "font-size: 12px; color: #64748b;")
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # ---- Coefficient Table ----
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table"),
            p(tags$b("How to read it: "), "Every p-value is far below 0.05, so each predictor adds real explanatory power. Industry is by far the biggest driver: ",
              "a county's Information jobs pay roughly 65% more than its Healthcare jobs of the same size, while Retail pays about 32% less. ",
              "Size matters less but consistently: doubling either workplace size or the number of businesses raises predicted pay by about 5-7%.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # ---- Trend & Residual Diagnostics ----
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "In every industry the line slopes upward: counties with more businesses pay more. The industry gap holds at every county size - ",
              "Information sits highest and its line climbs fastest, because big tech hubs pay far above small-town Information jobs, while Retail stays lowest everywhere.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "Most residuals form an even band around 0, so the linear form works well for typical counties. ",
              "Two warnings: (1) the vertical band near 7.0-7.2 (Information counties) is much wider, so errors are less even for that sector; ",
              "(2) the curve bends upward on the right, meaning the model under-predicts the highest-paying counties such as tech and finance hubs. ",
              "Omitted factors (education, cost of living, specific employers) likely explain the rest, and the model shows association, not causation.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  # Audit counts (computed once per session from the raw and cleaned data)
  qcew_counties    <- qcew_raw |> filter(!str_detect(area_fips, "(000|999)$"))
  n_noncounty      <- nrow(qcew_raw) - nrow(qcew_counties)
  n_territory      <- sum(str_sub(qcew_counties$area_fips, 1, 2) > "56")
  n_total_rows     <- sum(qcew_counties$industry_label == "Total_All_Industries" & str_sub(qcew_counties$area_fips, 1, 2) <= "56")
  n_small          <- nrow(qcew_clean) - nrow(qcew_model)
  county_counts    <- qcew_clean |> count(industry_clean)
  n_nondetailed    <- sum(oews_nat$o_group != "detailed", na.rm = TRUE)
  oews_detailed    <- oews_nat |> filter(o_group == "detailed")
  n_topcode_p90    <- sum(is.na(oews_detailed$a_pct90))
  n_no_median      <- sum(is.na(oews_detailed$a_median))
  n_no_hourly      <- sum(is.na(oews_detailed$h_median))
  msa_detailed     <- oews_msa |> filter(o_group == "detailed")
  n_msa_small      <- sum(is.na(msa_detailed$tot_emp) | msa_detailed$tot_emp < 500 | is.na(msa_detailed$loc_quotient))
  
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "QCEW clean county-industry rows (2024)", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(oews_nat_clean)), "OEWS detailed occupations with a median wage", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(paste(n_distinct(qcew_clean$industry_clean), "industries"),
             paste0("compared across ", comma(n_distinct(qcew_clean$area_fips)), " counties in 50 states + DC"),
             color = "purple", width = NULL)
  })
  
  output$audit_table <- renderTable({
    tibble(
      `Audit check` = c(
        "QCEW raw rows loaded",
        "Statewide / unknown-county rows (FIPS ending 000 or 999)",
        "Territories (Puerto Rico, Virgin Islands: FIPS > 56)",
        "Total_All_Industries rows (would double-count)",
        "Clean QCEW county-industry rows",
        "County-industries with < 50 workers (dropped from charts/models)",
        "Counties reported per industry (disclosure suppression)",
        "OEWS rows that are not 'detailed' (SOC double-counting)",
        "Detailed OEWS jobs with top-coded 90th percentile (NA)",
        "Detailed OEWS jobs with no annual median (NA)",
        "Detailed OEWS jobs with no hourly median (non-hourly schedules)",
        "OEWS metro rows with < 500 workers or no location quotient (small-area cutoff)",
        "bls_timeseries.csv 2025-10-01 gap"
      ),
      Result = c(
        comma(nrow(qcew_raw)),
        paste(comma(n_noncounty), "removed"),
        paste(comma(n_territory), "removed"),
        paste(comma(n_total_rows), "removed"),
        comma(nrow(qcew_clean)),
        paste(comma(n_small), "excluded"),
        paste0(county_counts$industry_clean, ": ", comma(county_counts$n), collapse = "; "),
        paste(comma(n_nondetailed), "removed"),
        paste(comma(n_topcode_p90), "kept as NA; dropped from 90/10 charts"),
        paste(comma(n_no_median), "removed"),
        paste(comma(n_no_hourly), "- we use annual columns instead"),
        paste(comma(n_msa_small), "excluded from the bubble chart"),
        "Not applicable (dataset not used)"
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    tibble(
      Feature = c("workers_per_estab", "log_wkly_wage", "region / state_abbr", "spread_ratio", "pay_skew", "Metro Pay Premium (%)"),
      Formula = c("annual_avg_emplvl / annual_avg_estabs", "log(annual_avg_wkly_wage)", "join state_lookup on 2-digit state FIPS",
                  "a_pct90 / a_pct10", "(a_mean - a_median) / a_median", "100 x (metro median - U.S. median) / U.S. median"),
      `What it measures` = c(
        "Average workplace size in a county-industry (Task 5B predictor)",
        "Wages on a log scale to tame right skew (Task 5A test & 5B target)",
        "U.S. Census region and state for each county (Task 5A groups, maps)",
        "How many times more the top 10% earn than the bottom 10% (Question 3)",
        "How far high earners pull the average above the typical worker (Question 3)",
        "Metro pay vs. national pay for the same job (optional extension)"
      )
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # Reactive data for Tab 2: counties that pass the sidebar "Minimum County Employment" slider
  filtered_data <- reactive({
    qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
  })
  
  # Task 3 numbers for the industry picked in the sidebar
  selected_task3 <- reactive({
    filtered_data() |>
      filter(industry_clean == input$selected_industry) |>
      summarise(n_counties = n(),
                total_emp  = sum(annual_avg_emplvl),
                unweighted_median = median(annual_avg_wkly_wage),
                weighted_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)))
  })
  
  output$kpi_total_emp <- renderValueBox({
    st <- selected_task3()
    valueBox(comma(st$total_emp), paste0(input$selected_industry, " jobs in ", comma(st$n_counties), " counties"),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    valueBox(dollar(selected_task3()$weighted_avg, accuracy = 1), "Typical WORKER: employment-weighted avg weekly wage",
             color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    st <- selected_task3()
    valueBox(dollar(st$unweighted_median, accuracy = 1),
             paste0("Typical COUNTY: unweighted median (gap ", percent(st$weighted_avg / st$unweighted_median - 1, accuracy = 1), ")"),
             color = "purple", width = NULL)
  })
  
  # Summary table uses ALL clean counties so it matches the official BLS US000 check
  output$task3_table <- renderTable({
    task3_verify |>
      transmute(Industry          = str_remove(industry_clean, " Social Assistance| Tech Media"),
                Counties          = comma(n_counties),
                `Median county`   = dollar(unweighted_median, accuracy = 1),
                `Typical worker`  = dollar(weighted_avg, accuracy = 1),
                Gap               = paste0("+", round(gap_pct), "%"),
                `BLS US000`       = dollar(bls_official, accuracy = 1),
                `vs. BLS`         = paste0(sprintf("%+.1f", diff_pct), "%"))
  }, striped = TRUE, width = "100%")
  
  output$chart_1 <- renderPlot({
    df   <- filtered_data()
    summ <- df |>
      group_by(industry_clean) |>
      summarise(weighted_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), .groups = "drop")
    ggplot(df, aes(x = industry_clean, y = annual_avg_wkly_wage)) +
      geom_violin(aes(fill = industry_clean == input$selected_industry), color = NA, alpha = 0.8) +
      geom_boxplot(width = 0.12, outlier.shape = NA, fill = "white") +
      geom_point(data = summ, aes(y = weighted_avg), color = "#e11d48", size = 4) +
      scale_fill_manual(values = c(`TRUE` = "#93c5fd", `FALSE` = "#e2e8f0"), guide = "none") +
      scale_x_discrete(labels = function(x) str_replace_all(x, c(" Social Assistance" = "", " Tech Media" = ""))) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      labs(title    = "Typical county vs. typical worker",
           subtitle = paste0("Box line = median county | Red dot = typical worker\n",
                             "Counties with ", comma(input$min_emp), "+ workers"),
           x = NULL, y = "Average weekly wage (log scale)",
           caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
      theme_bls()
  }, res = 96)
  
  # ---- Chart 2 (Erin): ridgeline of county wages by state ----
  output$chart_2 <- renderPlot({
    req(length(input$selected_states) >= 1)
    df <- filtered_data() |>
      filter(industry_clean == input$selected_industry, state_abbr %in% input$selected_states) |>
      group_by(state_abbr) |> filter(n() >= 3) |> ungroup()    # need a few counties to draw a density
    validate(need(nrow(df) > 0, "Not enough counties for these states - pick other states or lower the employment slider."))
    ggplot(df, aes(annual_avg_wkly_wage, fct_reorder(state_abbr, annual_avg_wkly_wage, median))) +
      geom_density_ridges(fill = "steelblue", alpha = 0.7, scale = 0.95,
                          quantile_lines = TRUE, quantiles = 2) +
      scale_x_log10(labels = label_dollar(accuracy = 1),
                    breaks = c(300, 500, 1000, 2000, 5000),
                    guide = guide_axis(check.overlap = TRUE)) +
      labs(title = paste("County weekly wages:", input$selected_industry),
           subtitle = "Each ridge = one state's counties; line = state median",
           x = "Average weekly wage (log scale)", y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
      theme_bls()
  }, res = 96)
  
  # ---- Chart 3 (Erin): dumbbell of 10th vs. 90th percentile pay ----
  output$chart_3 <- renderPlot({
    fam_name <- names(family_choices)[family_choices == input$selected_family]
    oews_nat |>
      filter(o_group == "detailed", str_sub(occ_code, 1, 2) == input$selected_family,
             !is.na(a_pct10), !is.na(a_pct90),                 # drop top-coded / suppressed wages
             !str_detect(occ_title, "All Other")) |>          # drop catch-all categories
      mutate(gap = a_pct90 - a_pct10) |>
      slice_max(gap, n = 10) |>
      mutate(job = fct_reorder(str_trunc(occ_title, 34), gap)) |>   # one line per job so labels never overlap
      ggplot(aes(y = job)) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, yend = job), color = "grey70", linewidth = 1.5) +
      geom_point(aes(x = a_pct10), color = "#1b9e77", size = 3) +
      geom_point(aes(x = a_pct90), color = "#d95f02", size = 3) +
      scale_x_continuous(labels = label_dollar(accuracy = 1, scale = 1e-3, suffix = "K")) +
      labs(title = paste("Pay gap:", fam_name),
           subtitle = "Green = 10th pct | orange = 90th pct",
           x = "Annual wage (USD)", y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
      theme_bls(base_size = 11)
  }, res = 96)
  
  # ---- Chart 4 (Erin): county choropleth map ----
  output$chart_4 <- renderPlot({
    if (!requireNamespace("usmap", quietly = TRUE)) {
      return(placeholder_plot("Map needs the usmap package: run install.packages(\"usmap\") once in the Console, then restart the app."))
    }
    df <- qcew_clean |>
      filter(industry_clean == input$selected_industry) |>
      transmute(fips = area_fips, wage = annual_avg_wkly_wage)
    lims <- quantile(df$wage, c(0.02, 0.98), na.rm = TRUE)   # trim extreme outliers from the color range
    usmap::plot_usmap(regions = "counties", data = df, values = "wage", color = NA) +
      scale_fill_viridis_c(name = "Weekly wage", labels = label_dollar(accuracy = 1),
                           trans = "log10", limits = lims, oob = scales::squish,
                           na.value = "grey90") +
      labs(title = paste("Where", input$selected_industry, "pays the most"),
           subtitle = "County average weekly wage; colors capped at 2nd/98th percentile; grey = suppressed or no data",
           caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
      theme(legend.position = "right",
            plot.title = element_text(size = 15, face = "bold"),
            plot.subtitle = element_text(size = 10),
            plot.caption = element_text(color = "#718096", hjust = 0))
  }, res = 96)
  
  # ---- Chart 5 (Erin): bubble scatter of metro concentration vs. pay ----
  output$chart_5 <- renderPlot({
    occ <- input$selected_occ
    df <- oews_msa |>
      filter(o_group == "detailed", occ_title == occ, tot_emp >= 500,       # small-area cutoff
             !is.na(loc_quotient), !is.na(a_median),
             !str_detect(area_title, ", PR$")) |>                          # 50 states + DC only
      mutate(metro = str_remove(area_title, "-.*(?=,)"))                   # "San Jose-Sunnyvale-Santa Clara, CA" -> "San Jose, CA"
    nat_median <- oews_nat |> filter(occ_title == occ) |> pull(a_median) |> first()
    r <- cor(df$loc_quotient, df$a_median)
    ggplot(df, aes(loc_quotient, a_median)) +
      geom_hline(yintercept = nat_median, linetype = "dashed", color = "grey50") +
      geom_vline(xintercept = 1, linetype = "dotted", color = "grey50") +
      geom_point(aes(size = tot_emp), alpha = 0.5, color = "steelblue") +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#d95f02", linewidth = 0.8) +
      geom_label_repel(data = slice_max(df, a_median, n = 4),
                       aes(label = metro), size = 3.2, fill = alpha("white", 0.85),
                       label.size = 0, label.padding = 0.15, box.padding = 0.6,
                       point.padding = 0.5, force = 4, max.overlaps = Inf,
                       min.segment.length = 0, seed = 42) +
      scale_y_continuous(labels = label_dollar(accuracy = 1, scale = 1e-3, suffix = "K")) +
      scale_size_area(name = "Workers", labels = label_comma(), max_size = 10) +
      labs(title = paste0(occ, ": concentration vs. pay"),
           subtitle = paste0(nrow(df), " metros (500+ workers) | r = ", round(r, 2),
                             " | dashed = U.S. median"),
           x = "Location quotient (1 = U.S. average)",
           y = "Median annual wage",
           caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
      theme_bls(base_size = 11) + theme(legend.position = "right")
  }, res = 96)
  # ---- Chart 6 (Erin): horizontal bar of highest / lowest paying jobs ----
  output$chart_6 <- renderPlot({
    which <- input$bar_which
    n <- 12
    df <- oews_nat |>
      filter(o_group == "detailed", !is.na(a_median),          # top-coded medians stay out
             !str_detect(occ_title, "All Other"))
    df <- if (which == "Highest") slice_max(df, a_median, n = n) else slice_min(df, a_median, n = n)
    ggplot(df, aes(a_median, fct_reorder(str_trunc(occ_title, 38), a_median, .desc = (which == "Lowest")))) +
      geom_col(fill = if (which == "Highest") "#2c7fb8" else "#de2d26", width = 0.7) +
      geom_text(aes(label = label_dollar(scale = 1e-3, suffix = "K", accuracy = 1)(a_median)),
                hjust = -0.15, size = 3.2) +
      scale_x_continuous(labels = label_dollar(accuracy = 1, scale = 1e-3, suffix = "K"),
                         expand = expansion(mult = c(0, 0.25))) +
      labs(title = paste(which, "paying jobs in the U.S."),
           subtitle = paste0(if (which == "Highest") "Top " else "Bottom ", n, " by median annual wage"),
           x = "Median annual wage", y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
      theme_bls(base_size = 11) +
      theme(panel.grid.major.y = element_blank())
  }, res = 96)
  
  # ---- Chart 7 (Erin): jittered strip plot by occupation family ----
  output$chart_7 <- renderPlot({
    measure <- input$strip_measure
    measure_label <- c(a_pct10 = "10th percentile (entry-level)", a_median = "median",
                       a_pct90 = "90th percentile (senior)")[[measure]]
    df <- oews_nat |>
      filter(o_group == "detailed", !str_detect(occ_title, "All Other")) |>
      mutate(family = str_sub(occ_code, 1, 2), wage = .data[[measure]]) |>
      filter(!is.na(wage), !is.na(tot_emp)) |>
      inner_join(soc_families, by = "family")
    ggplot(df, aes(wage, fct_reorder(family_name, wage, median))) +
      geom_point(aes(size = tot_emp), alpha = 0.4, color = "steelblue",
                 position = position_jitter(height = 0.2, width = 0, seed = 1)) +
      stat_summary(fun = median, geom = "point", orientation = "y",
                   shape = 124, size = 6, color = "#d95f02") +
      scale_x_continuous(labels = label_dollar(accuracy = 1, scale = 1e-3, suffix = "K")) +
      scale_size_area(name = "Workers", labels = label_comma(), max_size = 9) +
      labs(title = "Pay spread within occupation families",
           subtitle = paste0("Each dot = one job's ", measure_label, " annual wage (size = workers); orange line = family median",
                             if (measure == "a_pct90") "
Top-coded jobs (e.g., surgeons, CEOs) not shown" else ""),
           x = "Annual wage", y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
      theme_bls(base_size = 11) + theme(legend.position = "right")
  }, res = 96)
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  # (anova_fit, anova_means, anova_tukey, welch_fit were created ONCE in STEP 2)
  output$hypothesis_test_table <- renderTable({
    tibble(
      Test                 = "One-way ANOVA: log(weekly wage) ~ region",
      `Groups compared`    = "4 Census regions (Information sector)",
      `Sample size (N)`    = comma(nrow(anova_df)),
      `F-statistic`        = paste0("F(", anova_df1, ", ", anova_df2, ") = ", round(anova_F, 1)),
      `p-value`            = format.pval(anova_p, digits = 3, eps = 0.001),
      `Welch check` = paste0("F = ", round(welch_fit$statistic, 1), ", p ",
                                              format.pval(welch_fit$p.value, digits = 3, eps = 0.001)),
      `Decision (alpha = 0.05)` = anova_decision
    )
  }, striped = TRUE, width = "100%")
  
  output$anova_means_table <- renderTable({
    anova_means |>
      mutate(`Mean Wage`   = dollar(`Mean Wage`, accuracy = 1),
             `Median Wage` = dollar(`Median Wage`, accuracy = 1)) |>
      rename(Region = region)
  }, striped = TRUE, width = "100%")
  
  output$anova_tukey_table <- renderTable({
    anova_tukey |>
      transmute(`Region pair` = contrast,
                `Wage difference` = percent(exp(estimate) - 1, accuracy = 0.1),
                `Adj. p-value`    = format.pval(adj.p.value, digits = 2, eps = 0.001),
                Significant       = if_else(adj.p.value < 0.05, "Yes", "No"))
  }, striped = TRUE, width = "100%")
  
  output$anova_conclusion <- renderUI({
    top <- anova_means[1, ]; bottom <- anova_means[nrow(anova_means), ]
    p(tags$b("Plain-English conclusion: "),
      paste0(anova_decision, ". Information-sector pay clearly depends on region: the average ", top$region,
             " county pays ", dollar(top$`Mean Wage`, accuracy = 1), "/week versus ",
             dollar(bottom$`Mean Wage`, accuracy = 1), " in the ", bottom$region,
             " - a gap far too large to be random chance (p < 0.001). The result holds even without assuming equal spread (Welch test). ",
             "Tukey comparisons show every pair of regions differs except West vs. Northeast, so the two coastal regions pay similarly while the Midwest pays least."),
      style = "margin-top: 8px; color: #1e293b; background: #fef9c3; padding: 10px; border-radius: 6px;")
  })
  
  # ============================================================================
  # STEP 7 (LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit ONCE per session here (outside any reactive) - only predict() is reactive.
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  
  # 1. Data: teammates' qcew_model (county rows, 50+ workers), region known
  model_df <- qcew_model |> filter(!is.na(region))
  
  # 2. Fit the model
  wage_lm <- lm(log_wkly_wage ~ log(workers_per_estab) + log(annual_avg_estabs) + industry_clean,
                data = model_df)
  
  # 3. Model summaries with broom
  wage_glance <- broom::glance(wage_lm)   # N, R2, adj R2, F, p-value
  wage_tidy   <- broom::tidy(wage_lm)     # one row per coefficient
  wage_aug    <- broom::augment(wage_lm)  # fitted values + residuals
  
  # Name of the baseline industry (alphabetically first level = Healthcare)
  base_industry <- levels(factor(model_df$industry_clean))[1]
  
  # --- END STEP 7 -------------------------------------------------------------
  
  # ---- Fitted equation card ----
  output$lm_equation <- renderUI({
    b <- wage_tidy$estimate
    ind_terms <- wage_tidy |> filter(str_detect(term, "industry_clean"))
    ind_txt <- paste0(sprintf("%+.3f", ind_terms$estimate), " x [", str_remove(ind_terms$term, "industry_clean"), "]",
                      collapse = " ")
    p(tags$b("Fitted equation: "),
      tags$code(paste0("log(wage) = ", round(b[1], 3), " ", sprintf("%+.3f", b[2]), " x log(workers/estab) ",
                       sprintf("%+.3f", b[3]), " x log(estabs) ", ind_txt)),
      tags$br(), tags$small(paste0("[Industry] = 1 if the county-industry is in that sector, 0 otherwise; ", base_industry, " is the baseline.")),
      style = "background: #eff6ff; padding: 10px; border-radius: 6px;")
  })
  
  # ---- Goodness-of-fit KPIs ----
  output$kpi_r2 <- renderValueBox({
    valueBox(paste0(round(wage_glance$r.squared, 3), " / ", round(wage_glance$adj.r.squared, 3)),
             "R² / Adjusted R² (share of wage variation explained)", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(wage_glance$nobs), "Model sample size (N county-industry rows)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(paste0("F = ", comma(round(wage_glance$statistic))),
             paste0("p-value ", format.pval(wage_glance$p.value, digits = 3, eps = 0.001),
                    " | Residual SE = ", round(wage_glance$sigma, 3), " (log units)"),
             color = "green", width = NULL)
  })
  
  # ---- Coefficient table with plain-English meanings ----
  output$lm_coef_table <- renderTable({
    wage_tidy |>
      mutate(
        Meaning = case_when(
          term == "(Intercept)" ~
            paste0("Baseline log wage for ", base_industry, " when both size measures equal 1 (starting point only)"),
          term == "log(workers_per_estab)" ~
            paste0("Doubling average workplace size -> wages about ", round(100 * (2^estimate - 1), 1), "% higher, holding the rest constant"),
          term == "log(annual_avg_estabs)" ~
            paste0("Doubling the number of businesses -> wages about ", round(100 * (2^estimate - 1), 1), "% higher, holding the rest constant"),
          str_detect(term, "industry_clean") ~
            paste0(str_remove(term, "industry_clean"), " pays about ", abs(round(100 * (exp(estimate) - 1), 1)),
                   if_else(estimate >= 0, "% more", "% less"), " than ", base_industry, " in a same-sized county")
        ),
        term      = str_replace(term, "industry_clean", "Industry: "),
        estimate  = sprintf("%.4f", estimate),
        std.error = sprintf("%.4f", std.error),
        statistic = sprintf("%.1f", statistic),
        p.value   = format.pval(p.value, digits = 3, eps = 0.001)
      ) |>
      rename(Term = term, Estimate = estimate, `Std. Error` = std.error,
             `t-statistic` = statistic, `p-value` = p.value, `Plain-English Meaning` = Meaning)
  }, striped = TRUE, width = "100%")
  
  # ---- Live prediction (the ONLY reactive part of the model) ----
  pred_ci <- reactive({
    req(input$pred_industry, input$pred_estabs, input$pred_wpe)
    user_row <- tibble(
      workers_per_estab = input$pred_wpe,
      annual_avg_estabs = max(input$pred_estabs, 1),
      industry_clean    = input$pred_industry
    )
    # Model is in log dollars -> exp() converts the fit and 95% CI back to $/week
    exp(predict(wage_lm, newdata = user_row, interval = "confidence"))
  })
  
  # Benchmark: actual median wage of real counties in the chosen industry
  bench_median <- reactive({
    median(model_df$annual_avg_wkly_wage[model_df$industry_clean == input$pred_industry])
  })
  
  output$pred_table <- renderTable({
    ci  <- pred_ci()
    gap <- ci[1, "fit"] / bench_median() - 1
    tibble(
      Metric = c("Predicted weekly wage", "95% confidence interval",
                 paste0("Benchmark: median ", input$pred_industry, " county"), "Prediction vs. benchmark"),
      Value  = c(dollar(ci[1, "fit"], accuracy = 1),
                 paste0(dollar(ci[1, "lwr"], accuracy = 1), " to ", dollar(ci[1, "upr"], accuracy = 1)),
                 dollar(bench_median(), accuracy = 1),
                 paste0(percent(abs(gap), accuracy = 0.1), if_else(gap >= 0, " above", " below"), " the typical county"))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    ci  <- pred_ci()
    ind <- model_df |> filter(industry_clean == input$pred_industry)
    ggplot(ind, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = "#cbd5e1", color = "white") +
      annotate("rect", xmin = ci[1, "lwr"], xmax = ci[1, "upr"], ymin = -Inf, ymax = Inf,
               fill = "#2563eb", alpha = 0.2) +
      geom_vline(xintercept = ci[1, "fit"], color = "#2563eb", linewidth = 1.2) +
      geom_vline(xintercept = bench_median(), color = "#e11d48", linetype = "dashed", linewidth = 0.9) +
      scale_x_log10(labels = label_dollar(accuracy = 1)) +
      labs(title = "Your prediction vs. real counties",
           subtitle = paste0(input$pred_industry, "\nBlue = prediction (shaded = 95% CI) | Red dashed = median county"),
           x = "Average weekly wage (log scale)", y = "Number of counties",
           caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
      theme_bls()
  }, res = 96)
  
  # ---- Linear trend plot ----
  output$lm_trend_plot <- renderPlot({
    ggplot(model_df, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.12, size = 0.7) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 1.1) +
      scale_x_log10(labels = label_comma()) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      scale_color_manual(values = c("#0f766e", "#7c3aed", "#ea580c", "#475569", "#b45309", "#be185d"),
                         labels = function(x) str_replace_all(x, c(" Social Assistance" = "", " Tech Media" = ""))) +
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 2), nrow = 1)) +
      labs(title = "More businesses, higher pay",
           subtitle = "Dots = county-industries; lines = linear fit (log scales)",
           x = "Number of establishments (log scale)", y = "Avg. weekly wage (log scale)",
           color = NULL, caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
      theme_bls()
  }, res = 96)
  
  # ---- Residuals vs. fitted ----
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.18, size = 0.7) +
      geom_hline(yintercept = 0, color = "#e11d48", linetype = "dashed") +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#2563eb") +
      labs(title = "Residuals vs. Fitted",
           subtitle = "Blue curve = average residual; flat at 0 = good linear fit",
           x = "Fitted log(weekly wage)", y = "Residual (actual - fitted, log units)",
           caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024") +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
