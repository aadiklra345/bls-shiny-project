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
# Audit missing values before cleaning.
qcew_missing <- colSums(is.na(qcew_raw))
oews_missing <- colSums(is.na(oews_nat))

# Keep valid county-level private industry records.
qcew_clean <- qcew_raw |>
  filter(
    industry_label != "Total_All_Industries",
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    annual_avg_emplvl > 0,
    annual_avg_estabs > 0,
    annual_avg_wkly_wage > 0,
    total_annual_wages > 0
  ) |>
  mutate(
    industry_clean = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  )

# Keep detailed occupations only to prevent double-counting.
# Keep missing percentiles as NA and exclude them from spread calculations.
oews_clean <- oews_nat |>
  filter(o_group == "detailed", tot_emp > 0, a_median > 0) |>
  mutate(soc_group = str_sub(occ_code, 1, 2))

oews_spread <- oews_clean |>
  filter(a_pct10 > 0, a_pct90 > 0) |>
  mutate(spread_ratio = a_pct90 / a_pct10)

# Audit retained rows, county coverage and small-area observations.
qcew_dropped <- nrow(qcew_raw) - nrow(qcew_clean)
oews_dropped <- nrow(oews_nat) - nrow(oews_clean)
county_counts <- qcew_clean |>
  count(industry_clean)
qcew_small <- qcew_clean |>
  filter(annual_avg_emplvl < 50)
qcew_analysis <- qcew_clean |>
  filter(annual_avg_emplvl >= 50)


# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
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
# H0: Mean county weekly wages are equal across industries.
# H1: At least one industry has a different mean county weekly wage.
# Exclude counties with fewer than 50 employees to reduce small-area noise.
my_test <- aov(annual_avg_wkly_wage ~ industry_clean,
               data = qcew_analysis)
my_test_summary <- broom::tidy(my_test)
test_n <- nrow(qcew_analysis)
test_p <- my_test_summary$p.value[1]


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
        selectInput("selected_industry", "Industry (KPIs, Charts 3 and 5)", choices = filter_choices),
        selectInput("occ_group", "Occupation family (Charts 4 and 6)", choices = c("All five families" = "All", "Business / Finance" = "13", "Computer / Math" = "15", "Healthcare" = "29", "Sales" = "41", "Production" = "51")),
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
            h3("Wages and Employment Across U.S. Industries", style = "margin-top: 0; font-weight: 600;"),
            p("This Industry Spotlight uses 2024 BLS QCEW county data and May 2024 national OEWS occupation data to compare wages and employment across finance, information, manufacturing, healthcare, and retail.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Which industries have the highest average weekly wages?"),
              tags$li("How do wage distributions and workplace size differ across industries?"),
              tags$li("How does the typical county wage compare with the employment-weighted wage?"),
              tags$li("Which occupational groups have the widest earnings gaps?"),
              tags$li("Can industry and workplace size predict weekly wages?")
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
            p("We excluded totals, non-county codes (000/999), territories, and invalid wage or employment values. OEWS keeps detailed occupations only; missing wage percentiles are excluded from spread calculations. Some high-paying occupations have missing wage percentiles because their wages exceed the BLS reporting limit. Excluding these missing values avoids inaccurate wage spread comparisons. The ANOVA uses county-industry rows with at least 50 workers. County coverage varies by sector because some records are suppressed."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("We created two numeric features and cleaned category labels to compare workplace size and earnings gaps."),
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
            title = "Chart 1: Violin plot - weighted vs. unweighted",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "In the full sample, information has the largest gap: the weighted wage is about 174% above the county median. This suggests that higher-paying jobs are concentrated in larger employment centers.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table"),
            h4("BLS US000 verification (all counties)"),
            tableOutput("benchmark_table"),
            p("Official national wages include suppressed county records and use BLS aggregation. Our county estimates are close but not identical. The national check does not use the slider.")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Bar chart - mean county wages",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "In the full sample, finance has the highest mean county wage ($1,456), while retail has the lowest ($650). The employment slider changes which counties contribute.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: Histogram - wage frequency",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "The histogram shows how many counties fall into each wage range. Comparing industries reveals differences in the spread and high-wage tails.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Dumbbell plot - occupational wage ranges",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "Longer lines show larger dollar differences between 10th and 90th percentile wages. The eight occupations are ranked by the ratio, not the dollar difference.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: Scatter plot - workplace size and wages",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "Counties with similar workplace sizes can still pay very different wages. Workplace size alone does not explain all wage variation.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Boxplot - occupational wage inequality",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "Sales has the highest median wage ratio of these five families (3.07), while production has the lowest (1.89). Each observation is a detailed occupation, not an individual worker.", style = "margin-top: 8px; color: #4a5568;")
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
            p("One-way ANOVA tests whether mean county weekly wages differ across the five industries (minimum 50 workers per county-industry row). Results assume independent observations and similar within-group variances; the same county may appear in multiple industries, so interpret the test cautiously."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("Linear regression estimates a continuous outcome: county-industry average weekly wage. Using 11,286 county-industry rows with at least 50 workers, the fitted equation is Wage = 1452.48 + 0.01286 x establishments + 4.27 x workers per establishment + industry adjustment. Finance is the reference; adjustments are Healthcare -487.28, Information +10.01, Manufacturing -342.01, and Retail -855.45 dollars. R-squared is about 0.384. These are associations, not causal effects.", style = "color: #4a5568;")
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
            selectInput("pred_industry", "Industry", choices = filter_choices),
            numericInput("pred_estabs", "County establishments", value = 200, min = 25, max = 5000),
            sliderInput("pred_wpe", "Workers per establishment", min = 2, max = 40, value = 25)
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
            p(tags$b("Insight: "), "The selected industry scatter and fitted line show the unadjusted relationship. In the multiple regression, one additional worker per establishment is associated with about $4.27 higher weekly wages, holding industry and establishment count constant.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "Residuals should be randomly scattered around zero. Large positive outliers and uneven spread suggest that the model does not fully capture wage variation. Location, education and cost of living are omitted; repeated counties may also violate independence. Use predictions cautiously.", style = "margin-top: 8px; color: #4a5568;")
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
    valueBox(comma(nrow(qcew_clean)), "QCEW county-industry rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    # TODO: Replace with a second dataset count (e.g., comma(nrow(ts_wide)))
    valueBox(comma(nrow(oews_clean)), "OEWS detailed occupations", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    # TODO: Replace with a third high-level KPI (e.g., number of industries, metros, or years)
    valueBox(length(filter_choices), "Industries studied", color = "purple", width = NULL)
  })

  output$audit_table <- renderTable({
    # TODO (Task 2): Build a summary tibble of your real audit counts (raw vs. dropped vs. clean)
    tibble(
      `Audit Check` = c("QCEW rows before cleaning", "QCEW missing cells", "QCEW rows removed", "QCEW rows retained", "QCEW rows below 50 employees", "OEWS rows before cleaning", "OEWS missing annual medians", "OEWS missing 90th percentiles", "OEWS rows removed", "OEWS detailed rows retained", "OEWS rows with valid wage spread"),
      Result = c(nrow(qcew_raw), sum(qcew_missing), qcew_dropped, nrow(qcew_clean), nrow(qcew_small), nrow(oews_nat), oews_missing["a_median"], oews_missing["a_pct90"], oews_dropped, nrow(oews_clean), nrow(oews_spread))
    )
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    # TODO (Task 2): List the derived features you engineered and what each measures
    tibble(
      Feature = c("Workers per establishment", "Wage spread ratio", "Industry label", "SOC group"),
      Meaning = c("Annual average employment divided by establishments: average workplace size.", "90th percentile annual wage divided by 10th percentile annual wage: earnings disparity.", "Industry names with underscores removed for readability.", "First two digits of the occupation code: broad occupational family.")
    )
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # Filter county observations by minimum employment and selected industry.
  county_filtered <- reactive({
    qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
  })
  filtered_data <- reactive({
    county_filtered() |> filter(industry_clean == input$selected_industry)
  })
  occupation_filtered <- reactive({
    oews_spread |>
      filter(soc_group %in% c("13", "15", "29", "41", "51")) |>
      filter(input$occ_group == "All" | soc_group == input$occ_group)
  })
  wage_summary <- reactive({
    county_filtered() |>
      group_by(industry_clean) |>
      summarize(county_median = median(annual_avg_wkly_wage),
                county_mean = mean(annual_avg_wkly_wage),
                weighted_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
                .groups = "drop") |>
      mutate(gap_pct = 100 * (weighted_avg / county_median - 1))
  })

  output$kpi_total_emp <- renderValueBox({
    valueBox(comma(sum(filtered_data()$annual_avg_emplvl)), "Selected industry employment", color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    valueBox(dollar(sum(filtered_data()$total_annual_wages) / (52 * sum(filtered_data()$annual_avg_emplvl)), accuracy = 1), "Weighted weekly wage", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    valueBox(dollar(median(filtered_data()$annual_avg_wkly_wage), accuracy = 1), "Median county weekly wage", color = "purple", width = NULL)
  })
  output$task3_table <- renderTable({
    wage_summary() |>
      select(Industry = industry_clean, Median = county_median, Weighted = weighted_avg, Gap = gap_pct) |>
      mutate(Median = dollar(Median, accuracy = 1), Weighted = dollar(Weighted, accuracy = 1), Gap = paste0(round(Gap, 1), "%"))
  }, striped = TRUE, width = "100%")

  output$benchmark_table <- renderTable({
    qcew_benchmark <- read_csv("data/bls_qcew_benchmark.csv", col_types = cols(industry_code = col_character()), show_col_types = FALSE)
    qcew_clean |>
      group_by(industry_code, industry_clean) |>
      summarize(County = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), .groups = "drop") |>
      left_join(qcew_benchmark, by = "industry_code") |>
      select(Industry = industry_clean, County, US000 = annual_avg_wkly_wage) |>
      mutate(County = dollar(County, accuracy = 1), US000 = dollar(US000, accuracy = 1))
  }, striped = TRUE, width = "100%")

  output$chart_1 <- renderPlot({
    ggplot(county_filtered(), aes(x = industry_clean, y = annual_avg_wkly_wage)) +
      geom_violin(fill = "lightblue", color = "steelblue") +
      geom_point(data = wage_summary(), aes(x = industry_clean, y = county_median, color = "County median"), size = 3) +
      geom_point(data = wage_summary(), aes(x = industry_clean, y = weighted_avg, color = "Weighted mean"), size = 3) +
      scale_y_log10(labels = dollar) + coord_flip() +
      labs(title = "County wage distributions", subtitle = "County median vs. employment-weighted mean", x = NULL, y = "Weekly wage ($, log scale)", color = NULL, caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$chart_2 <- renderPlot({
    ggplot(wage_summary(), aes(x = reorder(industry_clean, county_mean), y = county_mean)) +
      geom_col(fill = "steelblue") + coord_flip() +
      labs(title = "Mean county weekly wage", subtitle = "Each county is weighted equally", x = NULL, y = "Mean weekly wage ($)", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$chart_3 <- renderPlot({
    ggplot(filtered_data(), aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 30, fill = "steelblue", color = "white") +
      labs(title = "Weekly wage frequency", subtitle = input$selected_industry, x = "Weekly wage ($)", y = "Number of counties", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$chart_4 <- renderPlot({
    top_spreads <- occupation_filtered() |>
      arrange(desc(spread_ratio)) |>
      slice_head(n = 8) |>
      mutate(occupation = reorder(paste0(str_sub(occ_title, 1, 22), " [", occ_code, "]"), spread_ratio))
    ggplot(top_spreads, aes(y = occupation)) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, yend = occupation), color = "gray60", linewidth = 1) +
      geom_point(aes(x = a_pct10, color = "10th percentile"), size = 3) +
      geom_point(aes(x = a_pct90, color = "90th percentile"), size = 3) +
      labs(title = "Largest wage ratios", subtitle = "Top eight occupations by 90th / 10th percentile ratio", x = "Annual wage ($)", y = NULL, color = NULL, caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$chart_5 <- renderPlot({
    ggplot(filtered_data(), aes(x = workers_per_estab, y = annual_avg_wkly_wage)) +
      geom_point(color = "steelblue", alpha = 0.4) + scale_x_log10() +
      labs(title = "Workplace size and wages", subtitle = input$selected_industry, x = "Workers per establishment (log scale)", y = "Weekly wage ($)", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$chart_6 <- renderPlot({
    ggplot(occupation_filtered(), aes(x = soc_group, y = spread_ratio)) +
      geom_boxplot(fill = "lightblue", color = "steelblue") +
      scale_x_discrete(labels = c("13" = "Business / Finance", "15" = "Computer / Math", "29" = "Healthcare", "41" = "Sales", "51" = "Production")) +
      labs(title = "Wage spread ratios by occupational family", subtitle = "Distribution of earnings gaps across detailed occupations", x = "Occupational family", y = "90th / 10th percentile wage ratio", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    p_label <- if (test_p < 0.001) "p < 0.001" else paste("p =", round(test_p, 4))
    decision <- if (test_p < 0.05) "Reject H0" else "Fail to reject H0"
    conclusion <- if (test_p < 0.05) "At least one industry's mean county weekly wage differs." else "There is not enough evidence of a difference in mean county weekly wages."
    tibble(
      Test = paste("One-way ANOVA; N =", test_n),
      `H0 vs. H1` = "H0: All industry means are equal. H1: At least one differs.",
      `Statistic & p-value` = paste("F =", round(my_test_summary$statistic[1], 2), ";", p_label),
      `Plain-English Conclusion` = paste(decision, "at alpha = 0.05.", conclusion)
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
  my_lm <- lm(annual_avg_wkly_wage ~ annual_avg_estabs + workers_per_estab + industry_clean,
              data = qcew_analysis)
  my_lm_glance <- broom::glance(my_lm)
  my_lm_tidy <- broom::tidy(my_lm)
  my_lm_aug <- broom::augment(my_lm, data = qcew_analysis)

  prediction <- reactive({
    newdata <- tibble(annual_avg_estabs = input$pred_estabs,
                      workers_per_estab = input$pred_wpe,
                      industry_clean = input$pred_industry)
    predict(my_lm, newdata = newdata, interval = "confidence", level = 0.95)
  })
  industry_data <- reactive({
    qcew_analysis |> filter(industry_clean == input$pred_industry)
  })
  industry_benchmark <- reactive({
    median(industry_data()$annual_avg_wkly_wage)
  })


  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2 <- renderValueBox({
    valueBox(round(my_lm_glance$adj.r.squared, 3), "Adjusted R-squared", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(my_lm_glance$nobs), "Model Sample Size (N)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    p_label <- if (my_lm_glance$p.value < 0.001) "p < 0.001" else paste("p =", round(my_lm_glance$p.value, 3))
    valueBox(round(my_lm_glance$statistic, 2), paste("F-statistic;", p_label), color = "green", width = NULL)
  })

  output$lm_coef_table <- renderTable({
    my_lm_tidy |>
      mutate(Meaning = c("Baseline finance wage at zero predictors (not a realistic county).",
                         "Change in weekly wage per additional establishment, holding other predictors fixed.",
                         "Change in weekly wage per additional worker per establishment, holding other predictors fixed.",
                         "Healthcare vs. finance, holding other predictors fixed.",
                         "Information vs. finance, holding other predictors fixed.",
                         "Manufacturing vs. finance, holding other predictors fixed.",
                         "Retail vs. finance, holding other predictors fixed."),
             p.value = ifelse(p.value < 0.001, "< 0.001", as.character(round(p.value, 3)))) |>
      select(Term = term, Estimate = estimate, `Std. Error` = std.error, `t-statistic` = statistic, `p-value` = p.value, `Plain-English Meaning` = Meaning)
  }, striped = TRUE, width = "100%", digits = 4)

  output$pred_table <- renderTable({
    result <- prediction()
    benchmark <- industry_benchmark()
    tibble(Metric = c("Predicted mean weekly wage", "95% confidence interval for mean wage", "Selected industry county median", "Difference from median"),
           Value = c(dollar(result[1, "fit"], accuracy = 1),
                     paste(dollar(result[1, "lwr"], accuracy = 1), "to", dollar(result[1, "upr"], accuracy = 1)),
                     dollar(benchmark, accuracy = 1),
                     dollar(result[1, "fit"] - benchmark, accuracy = 1)))
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    ggplot(industry_data(), aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 30, fill = "lightblue", color = "white") +
      geom_vline(xintercept = prediction()[1, "fit"], color = "darkorange", linewidth = 1) +
      geom_vline(xintercept = industry_benchmark(), color = "steelblue", linewidth = 1) +
      labs(title = "Predicted wage vs. county distribution", subtitle = "Orange: predicted mean; blue: county median", x = "Weekly wage ($)", y = "Number of counties", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$lm_trend_plot <- renderPlot({
    ggplot(industry_data(), aes(x = workers_per_estab, y = annual_avg_wkly_wage)) +
      geom_point(color = "steelblue", alpha = 0.35) +
      geom_smooth(method = "lm", color = "darkorange") +
      labs(title = "Workplace size and wages", subtitle = input$pred_industry, x = "Workers per establishment", y = "Weekly wage ($)", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)

  output$lm_resid_plot <- renderPlot({
    ggplot(my_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(color = "steelblue", alpha = 0.3) +
      geom_hline(yintercept = 0, color = "darkorange") +
      labs(title = "Residuals vs. fitted wages", subtitle = "All industries; horizontal line marks zero error", x = "Fitted weekly wage ($)", y = "Residual ($)", caption = "Source: U.S. Bureau of Labor Statistics") + theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
