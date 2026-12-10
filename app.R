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
library(ggridges)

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
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) 
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

ts_wide <- ts_raw |>
  mutate(date = as.Date(date)) |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  complete(date = seq(min(date), max(date), by = "month")) |>
  arrange(date)

cpi_base_date <- ts_wide |> filter(!is.na(CPI_All_Items)) |> slice_max(date) |> pull(date)
cpi_base      <- ts_wide |> filter(date == cpi_base_date) |> pull(CPI_All_Items)

ts_wide <- ts_wide |>
  mutate(
    Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items),
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
    wage_yoy_pct     = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1),
    cpi_yoy_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    cpi_mom_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 1) - 1)
  )

# ----- PERSON A: audit + feature tables for Tab 1 (time series) ---------------
a_na_rows <- ts_raw |> filter(is.na(value))

a_audit <- tibble(
  `Audit Check` = c(
    "Time series: rows loaded (long format)",
    "Time series: missing values",
    "Time series: months covered",
    "How the 2025-10-01 gap was handled"
  ),
  Result = c(
    comma(nrow(ts_raw)),
    paste0(nrow(a_na_rows), " missing rows (months: ",
           paste(unique(format(a_na_rows$date, "%b %Y")), collapse = ", "), ")"),
    paste0(format(min(ts_wide$date), "%b %Y"), " to ", format(max(ts_wide$date), "%b %Y"),
           " (", nrow(ts_wide), " months)"),
    "Kept the NA month so lag(x, 12) stays aligned; NAs dropped only after the YoY math; gap shown blank on charts"
  )
)

a_features <- tibble(
  Feature = c("Real_Wage", "quits_to_layoffs", "wage_yoy_pct", "cpi_yoy_pct", "cpi_mom_pct"),
  Meaning = c(
    "Average hourly earnings adjusted for inflation, in constant dollars of the latest CPI month",
    "JOLTS quits divided by layoffs; above 1 means workers quit faster than they are laid off",
    "Hourly earnings growth vs. the same month one year earlier (%)",
    "Overall price (CPI) growth vs. the same month one year earlier (%)",
    "Overall price (CPI) change vs. the previous month (%)"
  )
)
# ----- END PERSON A tables -----------------------------------------------------

# qcew_raw <- read_csv(
#   "data/bls_qcew_county.csv",
#   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# oews_msa <- read_csv(
#   "data/bls_oews_msa.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )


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


# --- END STEP 1b -------------------------------------------------------------

# ===== PERSON B: QCEW county cleaning, Task 3 table and lm() =================
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(),
                   industry_code = col_character(),
                   .default = col_guess()),
  show_col_types = FALSE
)

qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    industry_label != "Total_All_Industries",
    annual_avg_wkly_wage > 0,
    annual_avg_estabs > 0,
    annual_avg_emplvl > 0
  ) |>
  mutate(
    state_fips = str_sub(area_fips, 1, 2),
    industry_clean = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

filter_choices <- sort(unique(qcew_clean$industry_clean))

# Task 3: Weighted vs Unweighted Table
wtd_table <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    n_counties        = n(),
    unweighted_median = median(annual_avg_wkly_wage, na.rm = TRUE),
    weighted_avg      = sum(total_annual_wages, na.rm = TRUE) /
      (52 * sum(annual_avg_emplvl, na.rm = TRUE)),
    gap_pct           = 100 * (weighted_avg / unweighted_median - 1),
    .groups = "drop"
  ) |>
  arrange(desc(gap_pct))

# Model building (runs once, outside any reactive)
wage_lm     <- lm(annual_avg_wkly_wage ~ annual_avg_estabs +
                    workers_per_estab + industry_clean,
                  data = qcew_clean)
wage_tidy   <- broom::tidy(wage_lm)
wage_glance <- broom::glance(wage_lm)

# Audit + feature rows for Tab 1 (QCEW)  [added during merge - Person B please review]
b_audit <- tibble(
  `Audit Check` = c(
    "QCEW: county-industry rows loaded",
    "QCEW: rows removed (000/999 county codes, territories, all-industries total, non-positive wage/establishments/employment)",
    "QCEW: clean rows used",
    "QCEW: coverage after cleaning"
  ),
  Result = c(
    comma(nrow(qcew_raw)),
    comma(nrow(qcew_raw) - nrow(qcew_clean)),
    comma(nrow(qcew_clean)),
    paste0(comma(n_distinct(qcew_clean$area_fips)), " counties, ",
           n_distinct(qcew_clean$industry_clean), " industries")
  )
)

b_features <- tibble(
  Feature = c("workers_per_estab", "industry_clean", "weighted_avg", "gap_pct"),
  Meaning = c(
    "Average employees per business location (employment / establishments)",
    "Readable industry label (underscores removed)",
    "Employment-weighted average weekly wage = total annual wages / (52 x total employment); the typical worker",
    "Gap (%) between the weighted average and the unweighted median county; how much pay is concentrated in big hubs"
  )
)
# ===== END PERSON B top section ================================================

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
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test)

rw_pre  <- ts_wide |> filter(year(date) %in% 2015:2019, !is.na(Real_Wage)) |> pull(Real_Wage)
rw_post <- ts_wide |> filter(year(date) %in% 2021:2025, !is.na(Real_Wage)) |> pull(Real_Wage)

my_test         <- t.test(rw_post, rw_pre)
my_test_summary <- broom::tidy(my_test)

a_p_txt    <- if (my_test_summary$p.value < 0.001) "< 0.001" else sprintf("= %.3f", my_test_summary$p.value)
a_decision <- if (my_test_summary$p.value < 0.05) "Reject H0" else "Fail to reject H0"
a_diff     <- my_test_summary$estimate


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
        selectInput("b_industry", "Industries (Chart 1 violin)",
                    choices = filter_choices, selected = filter_choices[1:3], multiple = TRUE),
        selectInput("b_industry_scatter", "Industry (Chart 5 scatter)",
                    choices = filter_choices, selected = filter_choices[1]),
        sliderInput("b_min_emp", "Min county employment (Chart 5)",
                    min = 0, max = 50000, value = 1000, step = 500),
        selectInput("b_state", "States (Chart 6 ridgeline)",
                    choices = sort(unique(qcew_clean$state_abbr)),
                    selected = c("CA", "TX", "NY", "FL", "OH"), multiple = TRUE),
        sliderInput("a_date_range", "Time window (Chart 2)",
                    min = min(ts_wide$date), max = max(ts_wide$date),
                    value = c(as.Date("2019-01-01"), max(ts_wide$date)),
                    timeFormat = "%b %Y"),
        checkboxGroupInput("a_series", "Series to compare (Chart 2)",
                           choices = c("Avg hourly earnings" = "Avg_Hourly_Earnings_Private",
                                       "CPI Shelter"         = "CPI_Shelter",
                                       "CPI Food"            = "CPI_Food",
                                       "CPI Energy"          = "CPI_Energy",
                                       "CPI All Items"       = "CPI_All_Items"),
                           selected = c("Avg_Hourly_Earnings_Private", "CPI_Shelter", "CPI_Food", "CPI_Energy")),
        selectInput("a_heat_metric", "Heatmap metric (Chart 3)",
                    choices = c("Unemployment rate (%)"           = "Unemployment_Rate_Pct",
                                "CPI month-over-month change (%)" = "cpi_mom_pct")),
        sliderInput("a_year_range", "Years for JOLTS bars (Chart 4)",
                     min = 2015, max = 2025, value = c(2018, 2025), step = 1, sep = "")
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
            h3("Where Work Pays: Are Paychecks Keeping Up With Prices? (BLS Labor Market Data Story)", style = "margin-top: 0; font-weight: 600;"),
            p("Focus area: Wages, Inflation & Job Turnover. We use two BLS datasets. The first is a monthly time series (2015-2025) of average hourly earnings, consumer prices (CPI), unemployment and JOLTS job openings, hires, quits and layoffs. The second is QCEW county-level wage data (2024 annual averages) for Retail Trade, Information/Tech/Media and Healthcare.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Have private-sector hourly earnings kept pace with inflation (overall, shelter, food and energy prices) since 2015?"),
              tags$li("Was real (inflation-adjusted) hourly pay significantly higher in 2021-2025 than in 2015-2019?"),
              tags$li("How did job quits, hires and layoffs change over time, and did workers gain bargaining power?"),
              tags$li("How does pay differ between the typical county and the typical worker across industries?"),
              tags$li("Which county characteristics (number of businesses, workplace size, industry) predict weekly wages?")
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
            p("Time series: October 2025 is missing (BLS did not publish several series during the federal funding lapse). We kept that month as a blank row so year-over-year calculations stay aligned. QCEW: we dropped state-total and unknown-county rows (codes ending in 000/999), territories, the all-industries total, and rows with non-positive wages, establishments or employment."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Time series: real wage (inflation-adjusted pay), quits-to-layoffs ratio, and year-over-year and month-over-month changes. QCEW: workers per establishment, employment-weighted average wage, and the weighted-vs-unweighted gap."),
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
            title = "Chart 1 (Task 3): County weekly wages by industry (Violin + boxplot)",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), textOutput("b_insight_1", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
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
            title = "Chart 2: Are paychecks keeping pace with prices? (Indexed line chart)",            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), textOutput("a_insight_2", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")          ),
          box(
            title = "Chart 3: Seasonality and shocks by month and year (Calendar heatmap)",            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), textOutput("a_insight_3", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Hires, quits and layoffs by year (Grouped bar chart)",            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), textOutput("a_insight_4", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")          ),
          box(
            title = "Chart 5: Businesses vs. weekly wage by county (Scatter / bubble)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 420),
            p(tags$b("Insight: "), textOutput("b_insight_5", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Wage distributions across states (Ridgeline)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), textOutput("b_insight_6", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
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
            tagList(
              p(tags$b("H0 (null): "), "Average real hourly pay (in constant dollars) was the same in 2021-2025 as in 2015-2019."),
              p(tags$b("H1 (alternative): "), "Average real hourly pay was different in 2021-2025 than in 2015-2019."),
              p("Decision rule: reject H0 if p < 0.05. Caution: monthly values are not fully independent because pay trends over time, so treat the p-value as a rough guide.",
                style = "color: #4a5568;")
            ),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            tagList(
              p("Target: average weekly wage (US$) for a county and industry. Predictors: number of business locations, workers per business, and industry (Healthcare is the baseline). lm() is appropriate because the target is a number, all three predictors are available for every county, and we want simple, readable estimates of how each driver moves wages.", style = "color: #4a5568;"),
              p(tags$b("Fitted equation: "), textOutput("b_equation", inline = TRUE), style = "color: #4a5568;")
            )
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
            p(tags$b("Insight: "), "The fitted trend rises with the number of establishments on the log-log scale, so counties with more businesses also tend to pay higher weekly wages. The relationship is positive but noisy: a single predictor cannot capture the industry mix, cost of living and workforce composition that also drive local pay.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "The points fan out (heteroscedasticity) as fitted values grow, so the model is less accurate for high-wage counties and its confidence intervals are only rough. A few extreme counties pull the fit. The model is descriptive, not causal: omitted variables include local cost of living and workforce education.", style = "margin-top: 8px; color: #4a5568;")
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
    valueBox(comma(nrow(ts_wide)), "Months of Time-Series Data", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({   # added during merge - Person B please review
    valueBox(comma(nrow(qcew_clean)), "Clean County-Industry Rows (QCEW)", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(dollar(last(na.omit(ts_wide$Real_Wage)), accuracy = 0.01),
             paste0("Latest Real Hourly Wage (", format(cpi_base_date, "%b %Y"), " $)"),
             color = "purple", width = NULL)
  })

  output$audit_table    <- renderTable({ bind_rows(a_audit, b_audit) }, striped = TRUE, width = "100%")
  output$features_table <- renderTable({ bind_rows(a_features, b_features) }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------

  # Task 3 KPI cards: follow the industries selected in the sidebar (Chart 1)
  b_sel <- reactive({
    req(input$b_industry)
    qcew_clean |> filter(industry_clean %in% input$b_industry)
  })
  
  output$kpi_total_emp <- renderValueBox({
    valueBox(comma(sum(b_sel()$annual_avg_emplvl)),
             "Total Jobs (selected industries)", color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    d <- b_sel()
    valueBox(dollar(sum(d$total_annual_wages) / (52 * sum(d$annual_avg_emplvl)), accuracy = 1),
             "Typical WORKER: employment-weighted avg weekly wage", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    valueBox(dollar(median(b_sel()$annual_avg_wkly_wage), accuracy = 1),
             "Typical COUNTY: unweighted median weekly wage", color = "purple", width = NULL)
  })

  # --- PERSON B: Task 3 table and Chart 1 --------------------------------------
  output$task3_table <- renderTable({
    wtd_table |>
      mutate(across(c(unweighted_median, weighted_avg), ~ scales::dollar(.x, accuracy = 1)),
             gap_pct = paste0(round(gap_pct, 1), "%"))
  }, striped = TRUE, width = "100%")

  output$chart_1 <- renderPlot({
    req(input$b_industry)
    qcew_clean |>
      filter(industry_clean %in% input$b_industry) |>
      ggplot(aes(x = industry_clean, y = annual_avg_wkly_wage, fill = industry_clean)) +
      geom_violin(alpha = 0.6) +
      geom_boxplot(width = 0.12, alpha = 0.4) +
      scale_x_discrete(labels = scales::label_wrap(14)) +
      scale_y_log10(labels = scales::dollar_format(accuracy = 1)) +
      labs(title = "County weekly wages by industry",
           subtitle = "Each county counts once; log scale; box = median, middle 50%",
           x = NULL, y = "Average weekly wage (US$, log scale)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual averages)") +
      theme_bls() + theme(legend.position = "none")
  }, res = 96)

  a_idx_data <- reactive({
    req(input$a_series, input$a_date_range)
    ts_wide |>
      filter(date >= input$a_date_range[1], date <= input$a_date_range[2]) |>
      select(date, all_of(input$a_series)) |>
      pivot_longer(-date, names_to = "series", values_to = "value") |>
      group_by(series) |>
      arrange(date, .by_group = TRUE) |>
      mutate(index = 100 * value / first(value[!is.na(value)])) |>
      ungroup() |>
      mutate(series_lbl = str_replace_all(series, "_", " "))
  })
  
  output$chart_2 <- renderPlot({
    d <- a_idx_data()
    ggplot(d, aes(date, index, color = series_lbl)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
      geom_line(linewidth = 1, na.rm = TRUE) +
      scale_x_date(date_labels = "%b %Y") +
      labs(
        title    = "Are paychecks keeping pace with prices?",
        subtitle = paste0("Each series indexed to 100 in ", format(input$a_date_range[1], "%b %Y")),
        x = NULL, y = "Index (start of window = 100)", color = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics. Gap in lines = Oct 2025 (no data collected, federal funding lapse)."
      ) +
      theme_bls() +
      theme(legend.position = "bottom")
  }, res = 96)
  output$a_insight_2 <- renderText({
    d <- a_idx_data()
    ends <- d |> group_by(series_lbl) |>
      summarise(end = last(index[!is.na(index)]), .groups = "drop")
    txt <- paste0(ends$series_lbl, " rose ", sprintf("%.1f", ends$end - 100), "%", collapse = "; ")
    paste0("Over the selected window: ", txt, ". ",
           "A line that finishes above the Avg Hourly Earnings line rose faster than paychecks, ",
           "so that cost squeezed workers; a line below it rose more slowly than pay.")
  })
  a_heat_data <- reactive({
    req(input$a_heat_metric)
    ts_wide |>
      transmute(year = year(date),
                month = month(date, label = TRUE, abbr = TRUE),
                value = .data[[input$a_heat_metric]])
  })
  
  output$chart_3 <- renderPlot({
    d <- a_heat_data()
    lbl <- if (input$a_heat_metric == "Unemployment_Rate_Pct") "Unemployment rate (%)" else "CPI change from prior month (%)"
    ggplot(d, aes(month, year, fill = value)) +
      geom_tile(color = "white") +
      geom_text(data = filter(d, is.na(value)), aes(month, year, label = "NA"),
                inherit.aes = FALSE, size = 3, color = "grey30") +
      scale_fill_viridis_c(na.value = "grey85", name = lbl) +
      scale_y_continuous(breaks = sort(unique(d$year))) +
      labs(title = paste0(lbl, " by month and year"),
           subtitle = "Grey 'NA' cells = no data published (Oct 2025 funding lapse; later months may lag)",
           x = NULL, y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics") +
      theme_bls() +
      theme(legend.position = "bottom")
  }, res = 96)
  
  output$a_insight_3 <- renderText({
    d <- a_heat_data() |> filter(!is.na(value))
    top <- d |> slice_max(value, n = 1, with_ties = FALSE)
    low <- d |> slice_min(value, n = 1, with_ties = FALSE)
    paste0("The highest value was ", sprintf("%.2f", top$value), " in ", top$month, " ", top$year,
           " and the lowest was ", sprintf("%.2f", low$value), " in ", low$month, " ", low$year,
           ". Bright colors show shocks, such as the 2020 pandemic spike or the 2021-2022 price surge. ",
           "Grey NA cells are months BLS did not publish.")
  })
  a_jolts_data <- reactive({
    req(input$a_year_range)
    ts_wide |>
      mutate(year = year(date)) |>
      filter(year >= input$a_year_range[1], year <= input$a_year_range[2]) |>
      select(year, JOLTS_Hires_k, JOLTS_Quits_k, JOLTS_Layoffs_Discharges_k) |>
      pivot_longer(-year, names_to = "metric", values_to = "value") |>
      group_by(year, metric) |>
      summarise(avg_monthly_k = mean(value, na.rm = TRUE), .groups = "drop") |>
      mutate(metric_lbl = recode(metric,
                                 JOLTS_Hires_k = "Hires",
                                 JOLTS_Quits_k = "Quits",
                                 JOLTS_Layoffs_Discharges_k = "Layoffs & discharges"))
  })
  
  output$chart_4 <- renderPlot({
    d <- a_jolts_data()
    ggplot(d, aes(factor(year), avg_monthly_k, fill = metric_lbl)) +
      geom_col(position = "dodge") +
      scale_y_continuous(labels = comma) +
      labs(title = "Hiring, quitting and layoffs by year",
           subtitle = "Average monthly level; partial years use the months available",
           x = NULL, y = "Average per month (thousands of workers)", fill = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)") +
      theme_bls() +
      theme(legend.position = "bottom")
  }, res = 96)
  
  output$a_insight_4 <- renderText({
    d <- a_jolts_data()
    y <- max(d$year)
    q <- d$avg_monthly_k[d$year == y & d$metric == "JOLTS_Quits_k"]
    l <- d$avg_monthly_k[d$year == y & d$metric == "JOLTS_Layoffs_Discharges_k"]
    paste0("In ", y, ", an average of ", comma(round(q)), " thousand workers quit each month versus ",
           comma(round(l)), " thousand laid off, a quits-to-layoffs ratio of about ", sprintf("%.1f", q / l),
           ". A ratio above 1 means workers leave jobs voluntarily faster than employers cut them, ",
           "a sign of worker confidence and bargaining power.")
  })  
  # --- PERSON B: Charts 5 and 6 --------------------------------------------------
  output$chart_5 <- renderPlot({
    req(input$b_industry_scatter)
    qcew_clean |>
      filter(industry_clean == input$b_industry_scatter, annual_avg_emplvl >= input$b_min_emp) |>
      ggplot(aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = region, size = annual_avg_emplvl)) +
      geom_point(alpha = 0.5) +
      scale_x_log10(labels = scales::comma) +
      scale_y_log10(labels = scales::dollar_format(accuracy = 1)) +
      scale_size_continuous(labels = scales::comma, name = "Employment", range = c(1, 6)) +
      labs(title = "Do more businesses mean higher pay?",
           subtitle = "Each dot is a county; size = employment; log scales",
           x = "Business locations (log scale)",
           y = "Weekly wage (US$, log scale)", color = "Region",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual averages)") +
      theme_bls() +
      theme(legend.position = "bottom", legend.box = "vertical", legend.title = element_text(size = 9), legend.text = element_text(size = 8))
  }, res = 96)

  output$chart_6 <- renderPlot({
    req(input$b_state)
    qcew_clean |>
      filter(state_abbr %in% input$b_state) |>
      ggplot(aes(x = annual_avg_wkly_wage, y = state_abbr, fill = state_abbr)) +
      ggridges::geom_density_ridges(alpha = 0.7, scale = 1.2) +
      scale_x_log10(labels = scales::dollar_format(accuracy = 1)) +
      labs(title = "How do county wages differ across states?",
           subtitle = "Each ridge shows how county weekly wages are spread out within a state; log scale",
           x = "Average weekly wage (US$, log scale)", y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual averages)") +
      theme_bls() + theme(legend.position = "none")
  }, res = 96)

  
    # --- Insights for Charts 1, 5 and 6 (built from the data) --------------------
  output$b_insight_1 <- renderText({
    d  <- b_sel()
    by <- d |>
      group_by(industry_clean) |>
      summarise(med = median(annual_avg_wkly_wage),
                wtd = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
                .groups = "drop") |>
      mutate(gap = 100 * (wtd / med - 1))
    top <- by |> slice_max(gap, n = 1, with_ties = FALSE)
    paste0("Each violin shows how county wages are spread out within an industry; a long upper tail means a few very high-paying counties. ",
           "The largest gap between the typical worker and the typical county is in ", top$industry_clean,
           ": the employment-weighted average is ", dollar(top$wtd, accuracy = 1), " a week versus a median county of ",
           dollar(top$med, accuracy = 1), " (", sprintf("%+.0f", top$gap), "%). ",
           "A positive gap means jobs are concentrated in larger, higher-paying counties. ", "BLS check (US000, private Information, 2024): the official national average is $3,355 a week, and our county-based figure is $3,394, about 1.2% higher. The small gap likely comes from counties BLS suppresses for privacy.")
  })
  
  output$b_insight_5 <- renderText({
    req(input$b_industry_scatter)
    d <- qcew_clean |>
      filter(industry_clean == input$b_industry_scatter, annual_avg_emplvl >= input$b_min_emp)
    req(nrow(d) > 2)
    r <- cor(log(d$annual_avg_estabs), log(d$annual_avg_wkly_wage))
    strength <- if (abs(r) >= 0.5) "fairly strong" else if (abs(r) >= 0.3) "moderate" else "weak"
    dir <- if (r >= 0) "counties with more businesses tend to pay more" else "counties with more businesses tend to pay less"
    paste0("For ", input$b_industry_scatter, " (", comma(nrow(d)), " counties with at least ", comma(input$b_min_emp),
           " jobs), the correlation between the number of businesses and the weekly wage, both on a log scale, is ",
           sprintf("%.2f", r), ". That is a ", strength, " ", ifelse(r >= 0, "positive", "negative"),
           " relationship: ", dir, ". Correlation is not causation, because larger counties differ in many other ways.")
  })
  
  output$b_insight_6 <- renderText({
    req(input$b_state)
    m <- qcew_clean |>
      filter(state_abbr %in% input$b_state) |>
      group_by(state_abbr) |>
      summarise(med = median(annual_avg_wkly_wage), .groups = "drop")
    hi <- m |> slice_max(med, n = 1, with_ties = FALSE)
    lo <- m |> slice_min(med, n = 1, with_ties = FALSE)
    paste0(if (nrow(m) > 1)
      paste0("Among the selected states, the typical county pays the most in ", hi$state_abbr,
             " (median ", dollar(hi$med, accuracy = 1), " a week) and the least in ", lo$state_abbr,
             " (", dollar(lo$med, accuracy = 1), "). ")
      else paste0("In ", hi$state_abbr, " the typical county pays a median of ", dollar(hi$med, accuracy = 1), " a week. "),
      "Ridges with two humps likely reflect that all three industries are pooled together, mixing lower-paying retail counties with higher-paying tech and healthcare counties.")
  })

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    s <- my_test_summary
    tibble(
      Test = paste0("Welch two-sample t-test on monthly Real_Wage (2021-2025 vs. 2015-2019); n = ",
                    length(rw_post), " vs. ", length(rw_pre), " months"),
      `H0 vs. H1` = "H0: mean real pay is equal in both periods. H1: mean real pay differs.",
      `Statistic & p-value` = sprintf("t = %.2f, df = %.1f, p %s; 95%% CI of difference: [%.2f, %.2f]",
                                      s$statistic, s$parameter, a_p_txt, s$conf.low, s$conf.high),
      `Decision (alpha = 0.05)` = a_decision,
      `Plain-English Conclusion` = paste0(
        "After adjusting for inflation into ", format(cpi_base_date, "%b %Y"),
        " dollars, average hourly pay in 2021-2025 was ",
        dollar(abs(a_diff), accuracy = 0.01), " per hour ", ifelse(a_diff >= 0, "higher", "lower"),
        " than in 2015-2019 (", dollar(mean(rw_post), accuracy = 0.01), " vs. ",
        dollar(mean(rw_pre), accuracy = 0.01), "). ",
        if (s$p.value < 0.05) paste0("That gap is too large to be explained by random chance (p ", a_p_txt, ").")
        else paste0("That gap is small enough that it could be due to random chance (p ", a_p_txt, ")."))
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

  # --- PERSON B: model outputs (lm fitted once at the top of the file) ---------
  output$kpi_r2    <- renderValueBox({ valueBox(sprintf("%.3f", wage_glance$adj.r.squared), "Adjusted R²", color = "light-blue", width = NULL) })
  output$kpi_n     <- renderValueBox({ valueBox(comma(wage_glance$nobs), "Sample Size (N)", color = "teal", width = NULL) })
  output$kpi_fstat <- renderValueBox({ valueBox(sprintf("F = %.1f", wage_glance$statistic), paste0("F-Statistic (p ", ifelse(wage_glance$p.value < 0.001, "< 0.001", sprintf("= %.3f", wage_glance$p.value)), ")"), color = "green", width = NULL) })

  pred_ci <- reactive({
    req(input$pred_industry, input$pred_estabs, input$pred_wpe)
    predict(wage_lm,
            newdata = tibble(
              annual_avg_estabs = input$pred_estabs,
              workers_per_estab = input$pred_wpe,
              industry_clean    = input$pred_industry
            ),
            interval = "confidence")
  })

  output$pred_table <- renderTable({
    ci  <- pred_ci()
    med <- median(qcew_clean$annual_avg_wkly_wage[qcew_clean$industry_clean == input$pred_industry])
    tibble(Metric = c("Predicted weekly wage", "Lower 95%", "Upper 95%",
                      paste0("Benchmark: median county in ", input$pred_industry), "Prediction vs. benchmark"),
           Value  = c(dollar(ci[1, "fit"], accuracy = 1), dollar(ci[1, "lwr"], accuracy = 1),
                      dollar(ci[1, "upr"], accuracy = 1), dollar(med, accuracy = 1),
                      sprintf("%+.0f%%", 100 * (ci[1, "fit"] / med - 1))))
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    ci <- pred_ci()
    qcew_clean |>
      filter(industry_clean == input$pred_industry) |>
      ggplot(aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = "#93c5fd", color = "white") +
      geom_vline(xintercept = ci[1, "fit"], color = "red", linewidth = 1.1) +
      labs(title = paste("Prediction for", input$pred_industry),
           subtitle = "Red line = predicted weekly wage; bars = actual counties",
           x = "Weekly wage (US$)", y = "Number of counties",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual averages)") +
      theme_bls()
  }, res = 96)

  output$lm_coef_table <- renderTable({
    wage_tidy |>
      mutate(
        Meaning = case_when(
          term == "(Intercept)"       ~ "Starting point: predicted weekly wage for a Healthcare county with 0 businesses and 0 workers per business (not a real county)",
          term == "annual_avg_estabs" ~ "Change in weekly wage for each extra business location, holding the others fixed",
          term == "workers_per_estab" ~ "Change in weekly wage for each extra worker per business, holding the others fixed",
          str_detect(term, "Information") ~ "Information pays this much more per week than Healthcare",
          str_detect(term, "Retail")      ~ "Retail pays this much less per week than Healthcare",
          TRUE ~ ""),
        pv = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
      ) |>
      transmute(Term = term,
                Estimate = sprintf("%.3f", estimate),
                `Std. Error` = sprintf("%.3f", std.error),
                `t value` = sprintf("%.1f", statistic),
                `p value` = pv,
                `What it means` = Meaning)
  }, striped = TRUE, width = "100%")

  output$b_equation <- renderText({
    b <- coef(wage_lm)
    paste0("Weekly wage = ", sprintf("%.0f", b["(Intercept)"]),
           " + ", sprintf("%.3f", b["annual_avg_estabs"]), " x businesses",
           " + ", sprintf("%.1f", b["workers_per_estab"]), " x workers per business",
           " ", sprintf("%+.0f", b[grep("Information", names(b))]), " (if Information)",
           " ", sprintf("%+.0f", b[grep("Retail", names(b))]), " (if Retail)")
  })

  output$lm_trend_plot <- renderPlot({
    qcew_clean |>
      ggplot(aes(x = annual_avg_estabs, y = annual_avg_wkly_wage)) +
      geom_point(alpha = 0.1) +
      geom_smooth(method = "lm", color = "red") +
      scale_x_log10(labels = scales::comma) +
      scale_y_log10(labels = scales::dollar_format(accuracy = 1)) +
      labs(title = "Business count vs. weekly wage",
           subtitle = "Each dot is a county and industry; red line = linear fit; log scales",
           x = "Business locations (log scale)", y = "Weekly wage (US$, log scale)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual averages)") +
      theme_bls()
  }, res = 96)

  output$lm_resid_plot <- renderPlot({
    tibble(fitted = fitted(wage_lm), resid = residuals(wage_lm)) |>
      ggplot(aes(x = fitted, y = resid)) +
      geom_point(alpha = 0.1) +
      geom_hline(yintercept = 0, color = "red") +
      scale_x_continuous(labels = scales::dollar_format(accuracy = 1)) +
      scale_y_continuous(labels = scales::dollar_format(accuracy = 1)) +
      labs(title = "Residuals vs. fitted values",
           subtitle = "Points should scatter evenly around the red zero line",
           x = "Fitted weekly wage (US$)", y = "Residual (actual minus fitted, US$)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual averages)") +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
