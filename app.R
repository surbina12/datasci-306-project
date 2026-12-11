# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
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
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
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
 
# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
#filter_choices <- c("TODO: Load your data in STEP 1")
 filter_choices <- sort(unique(qcew_clean$industry_clean))
# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------


# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "BLS Final Project", titleWidth = 260),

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
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50)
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
          min-width: 480px;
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
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("TODO: Your Project Title Here (BLS Labor Market Data Story)", style = "margin-top: 0; font-weight: 600;"),
            p("TODO: Briefly state your Task 1 Focus Area (e.g., Wages/Inflation/Turnover, Industry Spotlight, Geographic Divide, or Career Earnings) and which 2+ BLS datasets you are analyzing.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("TODO: Research Question 1..."),
              tags$li("TODO: Research Question 2..."),
              tags$li("TODO: Research Question 3...")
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
            status = "warning", solidHeader = TRUE, width = 6,
            p("TODO: Summarize how you handled missing values (e.g., 2025-10-01 NAs or OEWS suppression), non-county 000/999 rows, territories, and o_group filtering."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("TODO: List the derived features you created (e.g., Real_Wage, workers_per_estab, spread_ratio, Metro Pay Premium)."),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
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
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): e.g., Violin + Boxplot + Weighted Mean",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "TODO: Explain what Chart 1 reveals and note your BLS US000 verification check.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: TODO (e.g., Indexed Line or Histogram + Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 2.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: TODO (e.g., Calendar Heatmap or Faceted Small Multiples)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 3.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: TODO (e.g., Dumbbell Range Plot or Horizontal Bar Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 4.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: TODO (e.g., Scatter / Bubble Plot or State Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 5.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: TODO (e.g., Choropleth Map, Treemap, or Beeswarm Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 6.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("TODO: State your H0 and H1 in plain English, show your test result, and explain what it means in everyday terms."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("TODO: Explain why lm() is appropriate for your chosen variables and write your fitted equation here.", style = "color: #4a5568;")
          )
        ),

        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),

        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            numericInput("pred_estabs", "Number of Establishments", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 250, value = 25)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),

        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "TODO: Interpret the direction and strength of your linear relationship.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "TODO: Comment on linearity, spread, outliers, and omitted variables.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    # TODO: Replace with a real dataset count (e.g., comma(nrow(qcew_clean)))
    valueBox("TODO", "Dataset 1 Clean Rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    # TODO: Replace with a second dataset count (e.g., comma(nrow(ts_wide)))
    valueBox("TODO", "Dataset 2 Clean Rows", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    # TODO: Replace with a third high-level KPI (e.g., number of industries, metros, or years)
    valueBox("TODO", "Groups / Time Span", color = "purple", width = NULL)
  })

  output$audit_table <- renderTable({
    # TODO (Task 2): Build a summary tibble of your real audit counts (raw vs. dropped vs. clean)
    tibble(
      `Audit Check` = c("TODO: Missing values / 2025-10-01 NAs", "TODO: Non-county / territory / o_group filter"),
      Result        = c("Add your counts here", "Add your counts here")
    )
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    # TODO (Task 2): List the derived features you engineered and what each measures
    tibble(
      Feature = c("TODO: Feature 1", "TODO: Feature 2"),
      Meaning = c("Explain what Feature 1 measures", "Explain what Feature 2 measures")
    )
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # filtered_data <- reactive({ ... })

  bls_caption <- "Source: U.S. Bureau of Labor Statistics"
  
  # ---- Task 3: typical county (unweighted median) vs. typical worker (weighted avg) ----
  # Official BLS QCEW US000 private-sector average weekly wages (own_code 5), used to
  # verify our county-summed weighted averages
  bls_us000 <- tibble(
    industry_label = c("Information_Tech_Media", "Retail_Trade", "Healthcare_Social_Assistance"),
    bls_official   = c(3355, 809, 1243)
  )
  
  task3 <- qcew_clean |>
    group_by(industry_label, industry_clean) |>
    summarise(
      n_counties        = n(),
      total_emp         = sum(annual_avg_emplvl),
      unweighted_median = median(annual_avg_wkly_wage),                              # typical county
      weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),   # typical worker
      .groups = "drop"
    ) |>
    mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1)) |>
    left_join(bls_us000, by = "industry_label") |>
    mutate(diff_vs_bls_pct = 100 * (weighted_avg / bls_official - 1)) |>
    arrange(desc(gap_pct))
  
  # Chart 1 (Task 3): violin + boxplot of counties, red dot = weighted average
  make_task3_violin <- function(selected, min_emp = 0) {
    df <- qcew_clean |>
      filter(annual_avg_emplvl >= min_emp) |>
      mutate(highlight = industry_clean == selected)
    
    ggplot(df, aes(industry_clean, annual_avg_wkly_wage)) +
      geom_violin(aes(fill = highlight), color = NA, show.legend = FALSE) +
      geom_boxplot(width = 0.12, outlier.shape = NA) +
      geom_point(data = task3, aes(y = weighted_avg), color = "red", size = 3.5) +
      scale_fill_manual(values = c(`TRUE` = "#9ecae1", `FALSE` = "grey85")) +
      scale_x_discrete(labels = label_wrap(15)) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      labs(title = "Typical County vs. Typical Worker: Weekly Wages by Industry",
           subtitle = paste0("Violin/box = ",
                             if (min_emp > 0) paste0("counties with at least ", comma(min_emp), " workers") else "all counties",
                             " (box line = unweighted median); blue = selected industry\n",
                             "Red dot = employment-weighted average across all counties (typical worker)"),
           x = NULL, y = "Average weekly wage (USD, log scale)",
           caption = paste0(bls_caption, ", QCEW 2024")) +
      theme_minimal(base_size = 13)
  }
  
  # ---- Chart 2: Ridgeline (QCEW) ----
  # Question: How do county wage distributions compare across states for one industry?
  state_choices <- sort(unique(qcew_clean$state_abbr))
  
  make_ridgeline <- function(ind, states) {
    qcew_clean |>
      filter(industry_clean == ind, state_abbr %in% states) |>
      ggplot(aes(annual_avg_wkly_wage,
                 fct_reorder(state_abbr, annual_avg_wkly_wage, median))) +
      geom_density_ridges(fill = "steelblue", alpha = 0.7, scale = 0.95,
                          quantile_lines = TRUE, quantiles = 2) +
      scale_x_log10(labels = label_dollar(accuracy = 1),
                    breaks = c(300, 400, 500, 700, 1000, 1500, 2000, 3000, 5000)) +
      labs(title = paste("County Weekly Wage Distributions:", ind),
           subtitle = "Each ridge = one state's counties; line = state median",
           x = "Average weekly wage (USD, log scale)", y = NULL,
           caption = paste0(bls_caption, ", QCEW 2024")) +
      theme_minimal(base_size = 13)
  }
  
  # ---- Chart 3: Choropleth map (QCEW) ----
  # Question: Where are high- and low-wage counties clustered for a given industry?
  make_map <- function(ind) {
    df <- qcew_clean |>
      filter(industry_clean == ind) |>
      transmute(fips = area_fips, wage = annual_avg_wkly_wage)
    lims <- quantile(df$wage, c(0.02, 0.98), na.rm = TRUE)   # trims extreme outliers from the color range
    
    plot_usmap(regions = "counties", data = df, values = "wage", color = NA) +
      scale_fill_viridis_c(name = "Weekly wage", labels = label_dollar(accuracy = 1),
                           transform = "log10", limits = lims, oob = scales::squish,
                           na.value = "grey90") +
      labs(title = paste("Where", ind, "Pays the Most"),
           subtitle = "County average weekly wage; colors capped at 2nd/98th percentile; grey = suppressed or no data",
           caption = paste0(bls_caption, ", QCEW 2024")) +
      theme(legend.position = "right",
            plot.title = element_text(size = 16),
            plot.subtitle = element_text(size = 11))
  }
  
  # ---- Occupation family lookup (used by Charts 4 and 7) ----
  soc_families <- tibble(
    family = c("11","13","15","17","29","35","41","43","47","51","53"),
    family_name = c("Management","Business & Finance","Computer & Math","Engineering",
                    "Healthcare Practitioners","Food Prep & Serving","Sales",
                    "Office & Admin","Construction","Production","Transportation"))
  family_choices <- setNames(soc_families$family, soc_families$family_name)
  
  # ---- Chart 4: Dumbbell (OEWS national) ----
  # Question: Which occupations have the widest gap between entry-level and senior pay?
  make_dumbbell <- function(family, n = 10) {
    fam_name <- soc_families$family_name[soc_families$family == family]
    
    oews_nat |>
      filter(o_group == "detailed", str_sub(occ_code, 1, 2) == family,
             !is.na(a_pct10), !is.na(a_pct90),                 # drops top-coded jobs
             !str_detect(occ_title, "All Other")) |>           # drop catch-all categories
      mutate(gap = a_pct90 - a_pct10) |>
      slice_max(gap, n = n) |>
      mutate(job = fct_reorder(str_wrap(occ_title, 40), gap)) |>
      ggplot(aes(y = job)) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, yend = job),
                   color = "grey70", linewidth = 1.5) +
      geom_point(aes(x = a_pct10), color = "#1b9e77", size = 3) +
      geom_point(aes(x = a_pct90), color = "#d95f02", size = 3) +
      scale_x_continuous(labels = label_dollar(accuracy = 1)) +
      labs(title = paste("Entry-Level vs. Senior Pay:", fam_name),
           subtitle = paste("Top", n, "occupations by pay gap; green = 10th percentile, orange = 90th percentile"),
           x = "Annual wage (USD)", y = NULL,
           caption = paste0(bls_caption, ", OEWS 2024")) +
      theme_minimal(base_size = 13)
  }
  
  # ---- Chart 5: Bubble scatter (OEWS MSA) ----
  # Question: Do metros where an occupation is more concentrated pay more for it?
  bubble_occ_choices <- oews_msa |>
    filter(o_group == "detailed", !is.na(loc_quotient), tot_emp >= 500) |>
    count(occ_title) |>
    filter(n >= 20) |>                  # only occupations found in 20+ metros
    pull(occ_title) |>
    sort()
  
  make_bubble <- function(occ, min_emp = 1000) {
    df <- oews_msa |>
      filter(o_group == "detailed", occ_title == occ, tot_emp >= min_emp,
             !is.na(loc_quotient), !is.na(a_median),
             !str_detect(area_title, ", PR$")) |>              # drop Puerto Rico, matching QCEW territory filter
      mutate(metro = str_remove(area_title, "-.*(?=,)"))      # "San Jose-Sunnyvale-..., CA" -> "San Jose, CA"
    validate(need(nrow(df) >= 3, "Too few metros meet this employment floor. Lower the slider."))
    
    nat_median <- oews_nat |> filter(o_group == "detailed", occ_title == occ) |> pull(a_median) |> first()
    
    ggplot(df, aes(loc_quotient, a_median)) +
      geom_hline(yintercept = nat_median, linetype = "dashed", color = "grey50") +
      geom_vline(xintercept = 1, linetype = "dotted", color = "grey50") +
      geom_point(aes(size = tot_emp), alpha = 0.5, color = "steelblue") +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#d95f02", linewidth = 0.8) +
      geom_text_repel(data = slice_max(df, a_median, n = 5),
                      aes(label = metro), size = 3.5, min.segment.length = 0,
                      bg.color = "white", bg.r = 0.15, box.padding = 0.5) +
      scale_y_continuous(labels = label_dollar(accuracy = 1)) +
      scale_size_area(name = "Employment", labels = label_comma(), max_size = 12) +
      labs(title = paste0(occ, ": Does Concentration Mean Higher Pay?"),
           subtitle = paste0("Each bubble = one metro with at least ", comma(min_emp),
                             " workers\nDashed = U.S. median; dotted = U.S.-average concentration; orange = linear trend"),
           x = "Location quotient (1 = U.S. average concentration)",
           y = "Median annual wage (USD)",
           caption = paste0(bls_caption, ", OEWS 2024")) +
      theme_minimal(base_size = 13)
  }
  
  # ---- Chart 6: Horizontal bar (OEWS national) ----
  # Question: Which occupations pay the highest and lowest median wages?
  make_bar <- function(which = "Highest", n = 15) {
    df <- oews_nat |>
      filter(o_group == "detailed", !is.na(a_median),
             !str_detect(occ_title, "All Other"))
    df <- if (which == "Highest") slice_max(df, a_median, n = n) else slice_min(df, a_median, n = n)
    
    ggplot(df, aes(a_median, fct_reorder(str_wrap(occ_title, 45), a_median,
                                         .desc = (which == "Lowest")))) +
      geom_col(fill = if (which == "Highest") "#2c7fb8" else "#de2d26", width = 0.7) +
      geom_text(aes(label = label_dollar(scale = 1e-3, suffix = "K", accuracy = 1)(a_median)),
                hjust = -0.15, size = 3.5) +
      scale_x_continuous(labels = label_dollar(accuracy = 1),
                         expand = expansion(mult = c(0, 0.12))) +
      labs(title = paste(which, "Paying Occupations in the U.S."),
           subtitle = paste0(if (which == "Highest") "Top " else "Bottom ", n,
                             " by median annual wage",
                             if (which == "Highest") "; top-coded jobs (e.g., surgeons) not shown" else ""),
           x = "Median annual wage (USD)", y = NULL,
           caption = paste0(bls_caption, ", OEWS 2024")) +
      theme_minimal(base_size = 13) +
      theme(panel.grid.major.y = element_blank())
  }
  
  # ---- Chart 7: Jittered strip plot (OEWS national) ----
  # Question: How spread out is pay within each occupation family, and how big is each family?
  make_strip <- function(families, measure = "a_median") {
    measure_label <- c(a_pct10 = "10th percentile (entry-level)",
                       a_median = "median",
                       a_pct90 = "90th percentile (senior)")[[measure]]
    
    df <- oews_nat |>
      filter(o_group == "detailed", !str_detect(occ_title, "All Other")) |>
      mutate(family = str_sub(occ_code, 1, 2), wage = .data[[measure]]) |>
      filter(!is.na(wage), !is.na(tot_emp), family %in% families) |>
      inner_join(soc_families, by = "family")
    
    ggplot(df, aes(wage, fct_reorder(family_name, wage, median))) +
      geom_point(aes(size = tot_emp), alpha = 0.4, color = "steelblue",
                 position = position_jitter(height = 0.2, width = 0, seed = 1)) +
      stat_summary(fun = median, geom = "point", orientation = "y",
                   shape = 124, size = 10, color = "#d95f02") +
      scale_x_continuous(labels = label_dollar(accuracy = 1)) +
      scale_size_area(name = "Employment", labels = label_comma(), max_size = 10) +
      labs(title = "Pay Spread Within Occupation Families",
           subtitle = paste0("Each dot = one occupation's ", measure_label,
                             " annual wage (size = workers)\nOrange line = family median",
                             if (measure == "a_pct90") "; top-coded jobs (e.g., CEOs, surgeons) not shown" else ""),
           x = "Annual wage (USD)", y = NULL,
           caption = paste0(bls_caption, ", OEWS 2024")) +
      theme_minimal(base_size = 13)
  }

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    # TODO: Replace with your real t.test(), aov(), chisq.test(), or cor.test() results
    tibble(
      Test = "TODO: Your Module 18 Test",
      `H0 vs. H1` = "TODO: State H0 and H1 in plain English",
      `Statistic & p-value` = "TODO",
      `Plain-English Conclusion` = "TODO: Explain what the p-value means in everyday terms"
    )
  }, striped = TRUE, width = "100%")

  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------


  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2    <- renderValueBox({ valueBox("TODO", "Adjusted R² (from broom::glance)", color = "light-blue", width = NULL) })
  output$kpi_n     <- renderValueBox({ valueBox("TODO", "Model Sample Size (N)", color = "teal", width = NULL) })
  output$kpi_fstat <- renderValueBox({ valueBox("TODO", "F-Statistic & p-value", color = "green", width = NULL) })

  output$lm_coef_table <- renderTable({
    # TODO: Return broom::tidy(my_lm) with plain-English slope interpretations
    tibble(Term = "TODO", Estimate = "-", `p-value` = "-", `Plain-English Meaning` = "Run broom::tidy(my_lm) here")
  }, striped = TRUE, width = "100%")

  output$pred_table <- renderTable({
    # TODO: Build a 1-row newdata tibble from input$pred_* and call predict(my_lm, newdata, interval = "confidence")
    tibble(Metric = c("Predicted Wage", "95% Confidence Interval", "Benchmark Comparison"),
           Value  = c("TODO: call predict(my_lm, newdata)", "TODO", "TODO"))
  }, striped = TRUE, width = "100%")

  output$pred_plot     <- renderPlot({ placeholder_plot("TODO: Plot industry distribution with vertical line at predicted wage") }, res = 96)
  output$lm_trend_plot <- renderPlot({ placeholder_plot("TODO: Add scatter + geom_smooth(method = 'lm')") }, res = 96)
  output$lm_resid_plot <- renderPlot({ placeholder_plot("TODO: Add Residuals vs. Fitted diagnostic plot (broom::augment)") }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
 