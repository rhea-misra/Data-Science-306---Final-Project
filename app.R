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
# One colorblind-safe color per sector (Okabe-Ito palette), shared by every
# chart that colors by sector (Charts 4, 5 and the Task 5 residual plot), so a
# sector always has the same color everywhere in the app.
sector_colors <- c(
  "Professional Scientific Tech Services" = "#CC79A7",  # pink
  "Information Tech Media"                = "#E69F00",  # orange
  "Healthcare Social Assistance"          = "#0072B2",  # blue
  "Retail Trade"                          = "#009E73",  # green
  "Arts Entertainment Recreation"         = "#D55E00"   # red-orange
)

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
#audit NAs 
oews_na <- oews_nat |>
   summarise(across(everything(), ~sum(is.na(.)))) |>
   pivot_longer(
     cols = everything(),
     names_to = "Variable",
     values_to = "Missing_Count"
   ) |>
   filter(Missing_Count > 0) |>
   arrange(desc(Missing_Count)) 

qcew_na <- qcew_raw |>
  summarise(across(everything(), ~sum(is.na(.)))) |>
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Missing_Count"
  ) |>
  filter(Missing_Count > 0) |>
  arrange(desc(Missing_Count))

qcew_na_rows <- sum(!complete.cases(qcew_raw))

oews_na_rows <- sum(!complete.cases(oews_nat))

#cleaning qcew 
qcew_clean <- qcew_raw |> 
  #filter statewide and unassigned county 
   filter(!str_detect(area_fips, "(000|999)$"),
          #keept 50 states and DC
          str_sub(area_fips, 1, 2) <= "56", 
          #remove total industry to focus on individual industries
          industry_code != "10") |>
  #calculate engineered feature: workers per establishment
  mutate(
    workers_per_estab = if_else(
      annual_avg_estabs > 0,
      annual_avg_emplvl / annual_avg_estabs,
      NA_real_
    )
  )

#create industry labels 
qcew_clean <- qcew_clean |>
  mutate(
    industry_clean = if ("industry_label" %in% names(qcew_clean)) {
      str_replace_all(industry_label, "_", " ")
    } else {
      industry_code
    }
  )

#cleaning oews_nat 
oews_nat_clean <- oews_nat |>
   #filter for specific occupations 
   filter(o_group == "detailed") |>
   #creating broader occupational families 
   mutate(
     soc_prefix = str_sub(occ_code, 1, 2),
     
     occupation_family = case_when(
       soc_prefix == "15" ~ "Tech/Math",
       soc_prefix == "29" ~ "Healthcare",
       soc_prefix == "51" ~ "Production",
       soc_prefix == "41" ~ "Sales",
       soc_prefix == "35" ~ "Food Preparation",
       TRUE ~ "Other"
     )
   )

#audit table
audit_table <- tibble(
  `Audit Check` = c(
    "Original QCEW rows",
    "QCEW NA rows", 
    "QCEW Non-county / statewide / unassigned rows",
    "QCEW Territory rows",
    "QCEW Total-industry rows",
    "Remaining QCEW county-industry rows", 
    "Original OEWS rows", 
    "OEWS NA rows", 
    "OEWS Not Individual Occupations rows", 
    "Remaining OEWS rows"
  ),
  Count = c(
    nrow(qcew_raw),
    qcew_na_rows, 
    sum(str_detect(qcew_raw$area_fips, "(000|999)$")),
    sum(str_sub(qcew_raw$area_fips, 1, 2) > "56"),
    sum(qcew_raw$industry_code == "10", na.rm = TRUE),
    nrow(qcew_clean), 
    nrow(oews_nat), 
    oews_na_rows, 
    sum(oews_nat$o_group != "detailed", na.rm = TRUE), 
    nrow(oews_nat_clean)
  )
)

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- sort(unique(qcew_clean$industry_clean))

#Task 3: Weighted vs. Unweighted 
task3_summary <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    # Typical county
    unweighted_median = median(
      annual_avg_wkly_wage,
      na.rm = TRUE),
    # Typical worker
    weighted_avg = weighted.mean(
      annual_avg_wkly_wage,
      w = annual_avg_emplvl,
      na.rm = TRUE),
    # Total employment
    total_employment = sum(
      annual_avg_emplvl,
      na.rm = TRUE),
    number_of_counties = n_distinct(area_fips),
    .groups = "drop") |>
  mutate(
    gap_percent = ((weighted_avg - unweighted_median) /
        unweighted_median) * 100) |>
  arrange(desc(gap_percent))

task3_overall <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    industry_label == "Total_All_Industries", 
    !is.na(annual_avg_wkly_wage),
    annual_avg_wkly_wage > 0,
    !is.na(annual_avg_emplvl),
    annual_avg_emplvl > 0) |>
  summarise(
    industry_clean = "All Industries",
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg = weighted.mean(
      annual_avg_wkly_wage,
      w = annual_avg_emplvl),
    total_employment = sum(annual_avg_emplvl),
    number_of_counties = n_distinct(area_fips)) |>
  mutate(
    gap_percent = (
      (weighted_avg - unweighted_median) /
        unweighted_median
    ) * 100)

task3_summary <- bind_rows(
  task3_summary,
  task3_overall)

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
# Task 5 uses one shared modeling dataset for BOTH the hypothesis test
# and the lm() model, so the two parts always look at the exact same counties.
# We drop any row where wage, jobs, or business count is 0 or missing
# (BLS writes 0 when a number is hidden for privacy), because a "$0 wage"
# is not a real wage and would pull every average down.
model_data <- qcew_clean |>
  filter(
    !is.na(annual_avg_wkly_wage), annual_avg_wkly_wage > 0,
    !is.na(annual_avg_emplvl),    annual_avg_emplvl > 0,
    !is.na(annual_avg_estabs),    annual_avg_estabs > 0,
    !is.na(workers_per_estab)
  ) |>
  mutate(industry_clean = factor(industry_clean))

# Research Question 1: Does the average weekly wage differ across sectors?
# We compare 1 number (weekly wage) across 3+ groups (sectors), so the right
# Module 18 test is a ONE-WAY ANOVA, run with aov().
wage_anova      <- aov(annual_avg_wkly_wage ~ industry_clean, data = model_data)
wage_anova_tidy <- broom::tidy(wage_anova)   # row 1 = sector, row 2 = residuals

anova_f  <- wage_anova_tidy$statistic[1]
anova_p  <- wage_anova_tidy$p.value[1]
anova_df <- wage_anova_tidy$df            # c(groups - 1, N - groups)

# Average wage in each sector (used in the conclusion + a small summary table)
sector_means <- model_data |>
  group_by(industry_clean) |>
  summarise(
    counties    = n(),
    mean_wage   = mean(annual_avg_wkly_wage),
    median_wage = median(annual_avg_wkly_wage),
    .groups = "drop"
  ) |>
  arrange(desc(mean_wage))

top_sector    <- sector_means |> slice_head(n = 1)
bottom_sector <- sector_means |> slice_tail(n = 1)
sector_gap    <- top_sector$mean_wage - bottom_sector$mean_wage

# run the non-parametric Kruskal-Wallis test, which
# compares ranks instead of means. 
wage_kruskal <- kruskal.test(annual_avg_wkly_wage ~ industry_clean, data = model_data)

# Helper to print p-values
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3))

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
        selectInput("selected_industry", "Industry Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50)
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Top: ANOVA test of whether wages differ by sector (RQ1). Below: lm() predicting weekly wage from sector + workplace size (RQ4), with diagnostics and a live predictor.",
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
            h3("BLS Industry Spotlight", style = "margin-top: 0; font-weight: 600;"),
            p("Our project focuses on comparisons across industries and sectors in the US. We will be comparing different industries on wages, total jobs, and workplace size. We used the Quarterly Census of Employment and Wages (QCEW) - County and the Occupational Employment and Wage Statistics (OEWS) - National datasets for this project.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("RQ1: Does the average wage differ across sectors? If so, which sector pays the highest average wage and how big is the gap between the highest- and lowest-paying sector?"),
              tags$li("RQ2: Which sector has the biggest spread in wages?"),
              tags$li("RQ3: Which sectors have the largest workplaces, and do bigger workplaces pay more?"),
              tags$li("RQ4: Can workplace size and sector predict a county’s average wage? Which is the stronger predictor?")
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
            title = "Data Cleaning & Audit Summary",
            status = "warning", solidHeader = TRUE, width = 6,
            p("To clean the QCEW data, we first filtered out rows with non-county, state, and 999 area fips. Next, we removed rows from US territories, keeping the 50 states and DC. Lastly, we filtered out total industry rows to focus on specific industries. For the OEWS data, we filtered for individual occupations to allow for grouping into different sectors. Rows with NAs were kept in the data, specific NA values were removed during calculations and analyses (e.g., na.rm())."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary",
            status = "success", solidHeader = TRUE, width = 6,
            p("The derived feature we created was workers per establishment. It was created by dividing the average number of business from the average employment in each county."),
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
            title = "Chart 1 (Boxplot + Violin): Weighted vs. Unweighted Weekly Wage Across Industries",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "Across industries, the weighted average county wage is consistently higher than the unweighted median county wage. This indicates that counties with greater employment contribute disproportionately to the overall wage average. The greatest difference between weighted and unweighted wages occurs in the Information Technology and Media industry. This can suggest that employment in the Information Technology and Media industry is more heavily concentrated in counties with higher wages compared to the other two industries. Use the sidebar filter to see the boxplot and violin plot for a selected industry.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Summary Table: Typical County vs. Typical Worker Across Industries",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table"), 
            p(tags$b("Note:"), "The calculated average wage of $1426 is approximately 2.26% below the official BLS national average wage of $1459. The calculated average is pretty close to the national average but does not perfectly match. This is possibly due to missing or suppressed county-level observations that are excluded from the dataset but included in the BLS official aggregates.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2 (Histogram + Density): What is the Distribution of Wage Across Industries?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "The distributions of county-level average weekly wages vary across industries. The Information Technology and Media Industry exhibits a particularly pronounced right skew, indicating that a relatively small number of counties have substantially higher average wages than the majority. The distribution of average wage in the Healthcare Social Assistance Industry appears more symmetric by comparison, while the distribution of average wage in the Retail Trade industry also exhibits a right-skewed distribution. These patterns suggest that there are a small number of high-wage counties in all three industries.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3 (Bar Chart): Which Industry has the Largest Average Workplace?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "Comparing the median workplace size across industries, the Healthcare Social Assistance industry has the largest median workplace size, followed by the Retail Trade industry. This suggests that the typical workplace in the Healthcare Social Assistance industry employ more workers than those in the other industries. Interestingly, the Information Tech and Media industry has the lowest median workplace size despite having higher wages than the other industries.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4 (Dumbbell Range): How Spread Out Is Pay Within Each Sector?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 450),
            p(tags$b("Insight: "), "Healthcare jobs have by far the biggest spread in pay: from about $35K a year (physical therapist aides) to $238K (family medicine physicians), a $204K gap. Arts jobs have the smallest gap (about $75K). For a typical worker (white dot), Information/Tech jobs pay the most (about $109K) and Retail/Sales jobs the least (about $47K), a gap of roughly $62K a year. OEWS groups jobs by occupation, so each sector is matched to its most typical occupation groups (see the caption).", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5 (Scatter + lm Lines): Do Bigger Workplaces Pay More?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 450),
            p(tags$b("Insight: "), "In all five sectors the line slopes upward, so counties with bigger workplaces tend to pay more. The link is strongest in Retail Trade (correlation about 0.51) and weakest in Information/Tech (about 0.13). The Professional/Scientific/Tech line is the steepest, so size matters most there. The lines also sit at very different heights: Professional/Scientific/Tech and Information/Tech pay more than Retail and Arts at almost every workplace size. Use the sidebar to highlight one sector.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6 (Heatmap): Median Weekly Wage by Sector and Workplace Size",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 460),
            p(tags$b("Insight: "), "Reading across each row, pay mostly rises as workplaces get bigger (Retail goes from $488 a week under 5 workers to $781 at 25+, and Professional/Scientific/Tech from $1,318 to $2,380 at 15 to 25). But the jumps between rows (sectors) are much larger than the jumps across columns (sizes), so sector looks like a stronger predictor of wage than workplace size. We test this with lm() in Task 5. Healthcare has the largest typical workplaces (median about 14 workers per establishment) and Professional/Scientific/Tech the smallest (about 4), which is why it has no 25+ cell. Numbers shown are at the default filter of 50+ employees.", style = "margin-top: 8px; color: #4a5568;")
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
            title = "Task 5A: Hypothesis Test (One-Way ANOVA): Does Average Wage Differ Across Sectors?",
            status = "warning", solidHeader = TRUE, width = 7,
            tableOutput("hypothesis_test_table")
          ),
          box(
            title = "Average Weekly Wage by Sector (the groups being compared)",
            status = "warning", solidHeader = TRUE, width = 5,
            tableOutput("sector_means_table"),
            uiOutput("hypothesis_conclusion")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            uiOutput("lm_rationale")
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
            # One input for each predictor in our lm(): sector + workers_per_estab
            selectInput("pred_industry", "Sector", choices = filter_choices),
            sliderInput("pred_wpe", "Workers per Establishment (workplace size)", min = 1, max = 50, value = 10, step = 1),
            p("Pick a sector and a typical workplace size. The model predicts the average weekly wage for a county like that.",
              style = "font-size: 12px; color: #64748b;")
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
            p(tags$b("Insight: "), "In every sector the orange line slopes up, so counties with bigger workplaces tend to pay more. But the lines start at very different heights: Professional/Scientific/Tech and Information/Tech sit far above Retail and Arts at every workplace size. That is why sector does most of the work in the model, and workplace size adds a smaller boost (about $18.70 more per week for each extra worker per establishment). Notice the lines are steeper in the two tech sectors than in Retail or Arts, but our model uses one shared slope for all sectors, which is a simplification.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "Linearity: for most counties the dark trend line stays close to $0, so a straight line fits reasonably well. It curves upward at the far right, meaning the model under-predicts the few tech counties with very large workplaces (their real slope is steeper than the shared one). Spread: the dots are tight for Arts and Retail but spread much wider for the two tech sectors, so predictions are less precise for high-wage sectors. Outliers: some counties earn $2,000+ a week more than predicted (for example, big tech or consulting hubs). Limitations: the model explains about 46% of wage differences; it leaves out things like cost of living, urban vs. rural, education, and state. It shows a link, not cause and effect. Taking log(wage) would reduce the fanning and the outliers.", style = "margin-top: 8px; color: #4a5568;")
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
    valueBox(comma(nrow(qcew_clean)), "QCEW Clean Rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    # TODO: Replace with a second dataset count (e.g., comma(nrow(ts_wide)))
    valueBox(comma(nrow(oews_nat_clean)), "OEWS National Clean Rows", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    # TODO: Replace with a third high-level KPI (e.g., number of industries, metros, or years)
    valueBox(comma(n_distinct(qcew_clean$industry_clean)), "Industries (from QCEW)", color = "purple", width = NULL)
  })

  output$audit_table <- renderTable({
    # TODO (Task 2): Build a summary tibble of your real audit counts (raw vs. dropped vs. clean)
    audit_table}, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    # TODO (Task 2): List the derived features you engineered and what each measures
    tibble(
      Feature = c("workers_per_estab"),
      Meaning = c("The average workplace size in a county and sector/industry.")
    )
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
   filtered_data <- reactive({ qcew_clean |>
       filter(
         industry_clean == input$selected_industry,
         annual_avg_emplvl >= input$min_emp
       ) })

  output$kpi_total_emp <- renderValueBox({
    # TODO: Compute a dynamic summary KPI from your reactive filtered dataset
    data <- filtered_data()
    valueBox(comma(sum(data$annual_avg_emplvl, na.rm = TRUE)),
             "Total County Employment", color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    # TODO (Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
    data <- filtered_data()
    valueBox(dollar(
      weighted.mean(
        data$annual_avg_wkly_wage,
        data$annual_avg_emplvl,
        na.rm = TRUE
      ),
      accuracy = 0.01
    ), "Weighted Average", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    # TODO (Task 3): Compute your unweighted geographic median here
    data <- filtered_data()
    valueBox(dollar(
      median(data$annual_avg_wkly_wage, na.rm = TRUE),
      accuracy = 0.01
    ), "Unweighted Median", color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    # TODO (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    task3_summary |>
      transmute(
        Industry = industry_clean,
        `Number of Counties` = number_of_counties,
        `Unweighted Median ($)` = round(unweighted_median, 2),
        `Weighted Average ($)` = round(weighted_avg, 2),
        `Gap (%)` = round(gap_percent, 2)
      )
  }, striped = TRUE, width = "100%")

  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({ 
    #Filter the county data based on the sidebar selections
    chart_data <- qcew_clean |>
      filter(
        industry_clean == input$selected_industry,
        annual_avg_emplvl >= input$min_emp,
        !is.na(annual_avg_wkly_wage),
        annual_avg_wkly_wage > 0,
        !is.na(annual_avg_emplvl),
        annual_avg_emplvl > 0)
    
    #Calculate the employment-weighted average wage
    weighted_avg <- weighted.mean(
      chart_data$annual_avg_wkly_wage,
      w = chart_data$annual_avg_emplvl)
    
    #Calculate the unweighted county median
    county_median <- median(
      chart_data$annual_avg_wkly_wage)
    
    #Violin + boxplot + weighted mean visualization
    ggplot(
      chart_data,
      aes(x = industry_clean, y = annual_avg_wkly_wage)) +
      #Distribution of county wages
      geom_violin(
        fill = "#90B4D4",
        alpha = 0.6,
        color = "#35658A") +
      #Median and interquartile range across counties
      geom_boxplot(
        width = 0.12,
        fill = "white",
        outlier.shape = NA,
        alpha = 0.8) +
      #Employment-weighted average wage
      geom_point(
        aes(x = industry_clean, y = weighted_avg),
        color = "#D95F02",
        size = 4,
        shape = 18) +
      labs(
        title = "County Wage Distribution vs. Worker-Weighted Average",
        subtitle = paste0(
          "County median: $", round(county_median, 2),
          " | Employment-weighted average: $",
          round(weighted_avg, 2)),
        x = NULL,
        y = "Average Weekly Wage (USD)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)") +
      scale_y_continuous(
        labels = label_dollar()) +
      theme_bls() +
      theme(
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank()
      )}, res = 96)
  
  output$chart_2 <- renderPlot({ 
    #Filter data based on selected industry
    chart_data <- qcew_clean |>
      filter(
        industry_clean == input$selected_industry,
        annual_avg_emplvl >= input$min_emp,
        !is.na(annual_avg_wkly_wage),
        annual_avg_wkly_wage > 0
      )
    
    ggplot(chart_data, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(
        aes(y = after_stat(density)),
        bins = 25,
        fill = "#90B4D4",
        color = "white",
        alpha = 0.8) +
      geom_density(
        color = "#D95F02",
        linewidth = 1.2) +
      labs(
        title = "Distribution of County Average Weekly Wages",
        subtitle = paste("Industry:", input$selected_industry),
        x = "Average Weekly Wage (USD)",
        y = "Density",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)") +
      scale_x_continuous(labels = label_dollar()) +
      theme_bls()
  }, res = 96)
  
  output$chart_3 <- renderPlot({ 
    #Filter data based on selected industry 
    chart_data <- qcew_clean |>
      filter(
        annual_avg_emplvl >= input$min_emp,
        !is.na(workers_per_estab),
        workers_per_estab > 0) |>
      group_by(industry_clean) |>
      summarise(
        median_size = median(workers_per_estab),
        .groups = "drop")
    
    ggplot(chart_data,
           aes(
             x = median_size,
             y = reorder(industry_clean, median_size))) +
      geom_col(fill = "#90B4D4") +
      geom_text(
        aes(label = round(median_size, 1)),
        hjust = -0.3,
        size = 3.5) +
      labs(
        title = "Median Workplace Size Across Industries",
        x = "Median Workers per Establishment",
        y = "Industry", 
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)") +
      scale_y_discrete(
        labels = \(x) stringr::str_wrap(x, width = 20)) + 
      scale_x_continuous(
        expand = expansion(mult = c(0, 0.15))) +
      theme_bls()}, res = 96)
  # ==========================================================================
  # CHARTS 4, 5, 6 (Rhea) - Industry Spotlight
  # ==========================================================================
  
  # sector_colors (one color per sector) is defined once at the top of app.R.
  
  # All 5 sectors, filtered only by the "Minimum County Employment" slider
  # (Charts 5 and 6 compare sectors, so they keep every sector on screen)
  all_sectors_data <- reactive({
    qcew_clean |>
      filter(
        annual_avg_emplvl >= input$min_emp,
        !is.na(workers_per_estab),
        annual_avg_wkly_wage > 0
      )
  })
  
  # ---------------------------------------------------------------------------
  # CHART 4: Dumbbell range plot (OEWS national) -> RQ1 + RQ2
  # OEWS national is organised by OCCUPATION, not industry, so we match each of
  # our 5 sectors to the occupation group(s) most typical of it (by SOC code):
  #   Professional Scientific Tech Services = 17 Architecture & Engineering + 19 Life, Physical & Social Science
  #   Information Tech Media                = 15 Computer & Mathematical
  #   Healthcare Social Assistance          = 29 Healthcare Practitioners + 31 Healthcare Support + 21 Community & Social Service
  #   Retail Trade                          = 41 Sales
  #   Arts Entertainment Recreation         = 27 Arts, Design, Entertainment, Sports & Media
  # Each line runs from the LOWEST-paid to the HIGHEST-paid job in that group
  # (job = one detailed occupation's median annual wage). The orange dot is the
  # employment-weighted average wage. Longer line = bigger spread.
  # ---------------------------------------------------------------------------
  output$chart_4 <- renderPlot({
    chart4_data <- oews_nat_clean |>
      mutate(sector_match = case_when(
        soc_prefix %in% c("17", "19")       ~ "Professional Scientific Tech Services",
        soc_prefix == "15"                  ~ "Information Tech Media",
        soc_prefix %in% c("29", "31", "21") ~ "Healthcare Social Assistance",
        soc_prefix == "41"                  ~ "Retail Trade",
        soc_prefix == "27"                  ~ "Arts Entertainment Recreation",
        TRUE ~ NA_character_
      )) |>
      filter(!is.na(sector_match), !is.na(a_median)) |>   # NA a_median = top-coded or suppressed
      group_by(sector_match) |>
      summarise(
        lowest_job   = min(a_median),
        highest_job  = max(a_median),
        weighted_avg = weighted.mean(a_median, w = tot_emp, na.rm = TRUE),
        n_jobs       = n(),
        .groups = "drop"
      ) |>
      mutate(
        spread = highest_job - lowest_job,
        sector_match = fct_reorder(sector_match, spread)
      )
    
    ggplot(chart4_data, aes(y = sector_match)) +
      geom_segment(aes(x = lowest_job, xend = highest_job, yend = sector_match, color = sector_match),
                   linewidth = 3, alpha = 0.35, lineend = "round", show.legend = FALSE) +
      geom_point(aes(x = lowest_job,  color = sector_match), size = 4, show.legend = FALSE) +
      geom_point(aes(x = highest_job, color = sector_match), size = 4, show.legend = FALSE) +
      geom_point(aes(x = weighted_avg), size = 4.5, shape = 21,
                 fill = "white", color = "#1E293B", stroke = 1.4) +
      geom_text(aes(x = highest_job, label = paste0("gap ", dollar(spread, scale = 1e-3, suffix = "K", accuracy = 1))),
                hjust = -0.2, size = 3.2, color = "#334155") +
      scale_color_manual(values = sector_colors) +
      scale_y_discrete(labels = \(x) str_wrap(x, width = 18)) +
      scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "K"),
                         expand = expansion(mult = c(0.05, 0.28))) +
      labs(
        title    = str_wrap("Healthcare jobs have the widest pay gap", width = 45),
        subtitle = "Left dot = lowest-paid job, right dot = highest-paid job,\nwhite dot = average for a typical worker (employment-weighted)",
        x = "Median annual wage of each occupation", y = NULL,
        caption  = str_wrap("Source: BLS OEWS national, detailed occupations, matched to each sector by SOC group. Top-coded wages (some physicians) are excluded.", width = 70)
      ) +
      theme_bls(base_size = 11)
  }, res = 96)
  
  # ---------------------------------------------------------------------------
  # CHART 5: Scatter plot with lm trend lines (QCEW county) -> RQ3 + RQ4
  # One point = one county-sector. x = workplace size (log scale), y = weekly wage.
  # Every sector keeps its own color. The sector chosen in the sidebar is
  # highlighted with brighter, bigger dots and a thicker line.
  # ---------------------------------------------------------------------------
  output$chart_5 <- renderPlot({
    chart5_data <- all_sectors_data() |>
      mutate(is_selected = industry_clean == input$selected_industry) |>
      arrange(is_selected)   # draw the highlighted sector last so it sits on top
    
    ggplot(chart5_data, aes(x = workers_per_estab, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(aes(alpha = is_selected, size = is_selected)) +
      geom_smooth(aes(linewidth = is_selected), method = "lm", formula = y ~ x, se = FALSE) +
      scale_alpha_manual(values = c(`TRUE` = 0.6, `FALSE` = 0.15), guide = "none") +
      scale_size_manual(values = c(`TRUE` = 1.6, `FALSE` = 0.9), guide = "none") +
      scale_linewidth_manual(values = c(`TRUE` = 2.2, `FALSE` = 1), guide = "none") +
      scale_color_manual(values = sector_colors) +
      scale_x_log10(labels = label_number(accuracy = 1)) +
      scale_y_continuous(labels = dollar) +
      coord_cartesian(ylim = c(0, 3000)) +   # zoom in; a few extreme counties sit above $3,000
      labs(
        title    = "Bigger workplaces tend to pay more\nwithin each sector",
        subtitle = str_wrap(paste0("Each dot is a county. Highlighted: ", input$selected_industry), width = 55),
        x = "Workers per establishment (log scale)", y = "Average weekly wage",
        color = NULL,
        caption = "Source: BLS QCEW 2024. Lines = lm() fit per sector. Zoomed to $0-$3,000."
      ) +
      theme_bls(base_size = 11) +
      theme(legend.position = "bottom", legend.text = element_text(size = 9)) +
      guides(color = guide_legend(ncol = 2, override.aes = list(alpha = 1, size = 3, linewidth = 1.2)))
  }, res = 96)
  
  # ---------------------------------------------------------------------------
  # CHART 6: Heatmap (QCEW county) -> RQ3 + RQ4
  # Rows = sector, columns = workplace-size group, color = median weekly wage.
  # Reading across a row shows if bigger workplaces pay more in that sector;
  # reading down a column compares sectors at the SAME workplace size.
  # ---------------------------------------------------------------------------
  output$chart_6 <- renderPlot({
    chart6_data <- all_sectors_data() |>
      mutate(
        size_group = cut(
          workers_per_estab,
          breaks = c(0, 5, 10, 15, 25, Inf),
          labels = c("Under 5", "5 to 10", "10 to 15", "15 to 25", "25+"),
          right  = FALSE
        )
      ) |>
      group_by(industry_clean, size_group) |>
      summarise(
        median_wage = median(annual_avg_wkly_wage, na.rm = TRUE),
        n_counties  = n(),
        .groups = "drop"
      ) |>
      filter(n_counties >= 5) |>   # hide cells with too few counties to trust
      mutate(industry_clean = fct_reorder(industry_clean, median_wage))  # highest-paying sector on top
    
    ggplot(chart6_data, aes(x = size_group, y = industry_clean, fill = median_wage)) +
      geom_tile(color = "white", linewidth = 1.5) +
      geom_text(aes(label = paste0(dollar(median_wage, accuracy = 1), "\n", comma(n_counties), " counties"),
                    color = median_wage > 1150),
                size = 3.2, lineheight = 1, show.legend = FALSE) +
      scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#1E293B")) +
      scale_fill_gradient(low = "#EFF6FF", high = "#1E3A5F", labels = dollar) +
      scale_y_discrete(labels = \(x) str_wrap(x, width = 22)) +
      labs(
        title    = "Median weekly wage by sector and workplace size",
        subtitle = "Darker = higher pay. Each cell is the median across counties in that group.",
        x = "Workers per establishment (workplace size)", y = NULL,
        fill = "Median\nweekly wage",
        caption = "Source: BLS QCEW 2024 county data. Blank cell = fewer than 5 counties (hidden)."
      ) +
      theme_bls() +
      theme(panel.grid = element_blank(), legend.position = "right",
            legend.key.height = unit(1.2, "cm"))

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    decision <- if_else(anova_p < 0.05, "Reject H0", "Fail to reject H0")
    tibble(
      Item = c("Research question", "Test", "Variables / groups compared",
               "Sample size", "Null hypothesis (H0)", "Alternative hypothesis (H1)",
               "Test statistic", "p-value", "Decision at α = 0.05",
               "Robustness check (Kruskal-Wallis)"),
      Result = c(
        "RQ1: Does the average county weekly wage differ across sectors?",
        "One-way ANOVA: aov(annual_avg_wkly_wage ~ industry_clean)",
        paste0("Average weekly wage (numeric) across ", nrow(sector_means), " sectors: ",
               paste(sector_means$industry_clean, collapse = ", ")),
        paste0("N = ", comma(nrow(model_data)), " county-sector rows (",
               paste0(sector_means$industry_clean, " = ", comma(sector_means$counties), collapse = "; "), ")"),
        "All sectors have the same average weekly wage. Any differences we see are just random chance.",
        "At least one sector has a different average weekly wage from the others.",
        paste0("F(", anova_df[1], ", ", comma(anova_df[2]), ") = ", comma(anova_f, accuracy = 0.1)),
        fmt_p(anova_p),
        decision,
        paste0("Chi-squared = ", comma(wage_kruskal$statistic, accuracy = 0.1),
               ", p ", if_else(wage_kruskal$p.value < 0.001, "< 0.001", paste("=", fmt_p(wage_kruskal$p.value))),
               ". It agrees with the ANOVA, so the skewed wages do not change the result.")
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$sector_means_table <- renderTable({
    sector_means |>
      transmute(
        Sector = industry_clean,
        Counties = comma(counties),
        `Mean Weekly Wage` = dollar(mean_wage, accuracy = 1),
        `Median Weekly Wage` = dollar(median_wage, accuracy = 1)
      )
  }, striped = TRUE, width = "100%")
  
  output$hypothesis_conclusion <- renderUI({
    p(tags$b("Plain-English conclusion: "),
      paste0(
        "Sector makes a real difference to pay. ", top_sector$industry_clean,
        " counties pay the most on average (", dollar(top_sector$mean_wage, accuracy = 1),
        " a week) and ", bottom_sector$industry_clean, " counties pay the least (",
        dollar(bottom_sector$mean_wage, accuracy = 1), " a week). That is a gap of about ",
        dollar(sector_gap, accuracy = 1), " a week, or roughly ", dollar(sector_gap * 52, accuracy = 1),
        " a year. With a p-value ", if_else(anova_p < 0.001, "below 0.001", paste("of", fmt_p(anova_p))),
        ", a gap this large is far too big to be explained by random chance, so we ",
        if_else(anova_p < 0.05, "reject", "fail to reject"),
        " H0. Note: ANOVA tells us the sectors are not all equal; the table above shows which ones are higher or lower."
      ),
      style = "margin-top: 8px; color: #4a5568;")
  })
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
  # Research Question 4: Can workplace size and sector predict a county's
  # average weekly wage, and which one is the stronger predictor?
  #
  #   annual_avg_wkly_wage = b0 + b1 * workers_per_estab + (sector bump)
  #
  # The sector "bump" is measured against the baseline sector (the first one
  # alphabetically, Arts Entertainment Recreation). Fit ONCE here, outside
  # any reactive(), so moving a slider never refits the model.
  wage_lm        <- lm(annual_avg_wkly_wage ~ workers_per_estab + industry_clean,
                       data = model_data)
  wage_lm_glance <- broom::glance(wage_lm)
  wage_lm_tidy   <- broom::tidy(wage_lm)
  wage_lm_aug    <- broom::augment(wage_lm, data = model_data)
  
  # To answer "which predictor is stronger?", fit each predictor on its own
  # and compare how much of the wage variation (R²) each one explains.
  r2_size_only   <- summary(lm(annual_avg_wkly_wage ~ workers_per_estab, data = model_data))$r.squared
  r2_sector_only <- summary(lm(annual_avg_wkly_wage ~ industry_clean,    data = model_data))$r.squared
  
  baseline_sector <- levels(model_data$industry_clean)[1]
  size_slope      <- coef(wage_lm)[["workers_per_estab"]]
  # --- END STEP 7 -------------------------------------------------------------
  
  # --- Task 5B: model rationale + fitted equation (text card) ----------------
  output$lm_rationale <- renderUI({
    sector_terms <- wage_lm_tidy |> filter(str_detect(term, "^industry_clean"))
    sector_txt <- paste0(
      dollar(sector_terms$estimate, accuracy = 1), " x [",
      str_remove(sector_terms$term, "^industry_clean"), "]",
      collapse = " + "
    )
    div(
      p(tags$b("Target (y): "), "a county's average weekly wage in one sector (annual_avg_wkly_wage, QCEW 2024)."),
      p(tags$b("Predictors (x): "), "workplace size (workers_per_estab = jobs / establishments) and sector (industry_clean, 5 categories)."),
      p(tags$b("Why lm()? "), paste0("Our outcome is a continuous dollar amount, and Chart 5 showed that within each sector wage rises in a roughly straight line as workplace size grows, while Chart 6 showed the sectors sit at very different wage levels. A linear model with one numeric predictor plus a sector category captures both patterns, and each coefficient reads as a simple dollar amount. We used ",
                                     comma(nrow(model_data)), " county-sector rows (rows with a $0 or missing wage, job count, or business count were removed first).")),
      p(tags$b("Fitted equation: "),
        tags$code(paste0("Predicted weekly wage = ", dollar(coef(wage_lm)[[1]], accuracy = 1),
                         " + ", dollar(size_slope, accuracy = 0.01), " x workers_per_estab + ", sector_txt))),
      p(tags$b("Which predictor is stronger? "),
        paste0("On its own, sector explains ", percent(r2_sector_only, accuracy = 0.1),
               " of the differences in county wages, while workplace size on its own explains only ",
               percent(r2_size_only, accuracy = 0.1), ". Together they explain ",
               percent(wage_lm_glance$r.squared, accuracy = 0.1),
               ". So sector is by far the stronger predictor, and workplace size adds a smaller but real boost once we compare counties within the same sector."),
        style = "margin-bottom: 0;"),
      style = "color: #4a5568;"
    )
  })
  
  # --- Goodness-of-fit KPI cards ---------------------------------------------
  output$kpi_r2 <- renderValueBox({
    valueBox(paste0(number(wage_lm_glance$r.squared, accuracy = 0.001), " / ",
                    number(wage_lm_glance$adj.r.squared, accuracy = 0.001)),
             "R² / Adjusted R²", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(nobs(wage_lm)), "Model Sample Size (N county-sector rows)",
             color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(paste0("F = ", comma(wage_lm_glance$statistic, accuracy = 0.1)),
             paste0("Overall model p-value ", fmt_p(wage_lm_glance$p.value),
                    " · Residual SE = ", dollar(wage_lm_glance$sigma, accuracy = 1), "/wk"),
             color = "green", width = NULL)
  })
  
  # --- Coefficient table with plain-English meaning --------------------------
  output$lm_coef_table <- renderTable({
    wage_lm_tidy |>
      mutate(
        Meaning = case_when(
          term == "(Intercept)" ~ paste0(
            "Starting point: the model's weekly wage in the baseline sector (", baseline_sector,
            ") with (in theory) 0 workers per establishment. Not meaningful alone; it anchors the line."),
          term == "workers_per_estab" ~ paste0(
            "Holding sector fixed, each extra worker per establishment is linked to about ",
            dollar(estimate, accuracy = 0.01), " more per week (about ",
            dollar(estimate * 52, accuracy = 1), " per year). Bigger workplaces pay a bit more."),
          TRUE ~ paste0(
            "At the same workplace size, ", str_remove(term, "^industry_clean"),
            " counties pay about ", dollar(abs(estimate), accuracy = 1), " per week ",
            if_else(estimate >= 0, "more", "less"), " than ", baseline_sector, ".")
        ),
        term = str_replace(term, "^industry_clean", "Sector: ")
      ) |>
      transmute(
        Term          = term,
        Estimate      = number(estimate, accuracy = 0.01, big.mark = ","),
        `Std. Error`  = number(std.error, accuracy = 0.01),
        `t-statistic` = number(statistic, accuracy = 0.01),
        `p-value`     = fmt_p(p.value),
        `Plain-English Meaning` = Meaning
      )
  }, striped = TRUE, width = "100%")
  
  # --- Live prediction: predict() runs inside reactive(), the model does not -
  pred_ci <- reactive({
    req(input$pred_industry, input$pred_wpe)
    user_row <- tibble(
      workers_per_estab = input$pred_wpe,
      industry_clean    = factor(input$pred_industry, levels = levels(model_data$industry_clean))
    )
    ci <- predict(wage_lm, newdata = user_row, interval = "confidence", level = 0.95)
    pi <- predict(wage_lm, newdata = user_row, interval = "prediction", level = 0.95)
    list(fit = ci[1, "fit"], ci_lo = ci[1, "lwr"], ci_hi = ci[1, "upr"],
         pi_lo = pi[1, "lwr"], pi_hi = pi[1, "upr"])
  })
  
  output$pred_table <- renderTable({
    p <- pred_ci()
    sector_med <- sector_means |>
      filter(industry_clean == input$pred_industry) |>
      pull(median_wage)
    diff <- p$fit - sector_med
    tibble(
      Metric = c("Predicted weekly wage",
                 "Same thing per year (x 52)",
                 "95% confidence interval (average county like this)",
                 "95% prediction interval (one single county like this)",
                 "Benchmark: actual median county in this sector"),
      Value = c(dollar(p$fit, accuracy = 1),
                dollar(p$fit * 52, accuracy = 1),
                paste0(dollar(p$ci_lo, accuracy = 1), " to ", dollar(p$ci_hi, accuracy = 1)),
                paste0(dollar(max(p$pi_lo, 0), accuracy = 1), " to ", dollar(p$pi_hi, accuracy = 1)),
                paste0(dollar(sector_med, accuracy = 1), " (prediction is ",
                       dollar(abs(diff), accuracy = 1), if_else(diff >= 0, " above)", " below)")))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    p <- pred_ci()
    sector_rows <- model_data |> filter(industry_clean == input$pred_industry)
    ggplot(sector_rows, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(binwidth = 50, fill = "#CBD5E1", color = "white") +
      annotate("rect", xmin = p$ci_lo, xmax = p$ci_hi, ymin = -Inf, ymax = Inf,
               fill = "#F97316", alpha = 0.2) +
      geom_vline(xintercept = p$fit, color = "#F97316", linewidth = 1.2) +
      annotate("label", x = p$fit, y = Inf, vjust = 1.3, size = 3.5,
               label = paste0("Prediction: ", dollar(p$fit, accuracy = 1), "/wk")) +
      scale_x_continuous(labels = dollar) +
      coord_cartesian(xlim = c(0, quantile(model_data$annual_avg_wkly_wage, 0.99))) +
      labs(
        title    = "Where your prediction falls among real counties",
        subtitle = str_wrap(paste0("Gray bars = actual ", input$pred_industry,
                                   " county wages. Orange line = predicted wage (shaded = 95% confidence interval)."), 80),
        x = "Average weekly wage", y = "Number of counties",
        caption = "Source: BLS QCEW 2024. x-axis zoomed to the 99th percentile of all wages."
      ) +
      theme_bls()
  }, res = 96)
  
  # --- Diagnostic 1: linear trend plot (scatter + geom_smooth(method = "lm")) -
  output$lm_trend_plot <- renderPlot({
    ggplot(model_data, aes(x = workers_per_estab, y = annual_avg_wkly_wage)) +
      geom_point(alpha = 0.15, size = 0.8, color = "#64748B") +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "#F97316", linewidth = 1) +
      facet_wrap(~ industry_clean, ncol = 3, labeller = label_wrap_gen(22)) +
      scale_y_continuous(labels = dollar) +
      coord_cartesian(xlim = c(0, 50), ylim = c(0, 3000)) +
      labs(
        title = "Weekly wage vs. workplace size, one panel per sector",
        x = "Workers per establishment", y = "Avg weekly wage",
        caption = "Each dot = one county. Orange = lm() line. Zoomed to 0-50 workers and $0-$3,000."
      ) +
      theme_bls(base_size = 10)
  }, res = 96)
  
  # --- Diagnostic 2: residuals vs. fitted -------------------------------------
 
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(aes(color = industry_clean), alpha = 0.25, size = 0.8) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#1E293B") +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#1E293B", linewidth = 0.9) +
      scale_color_manual(values = sector_colors) +
      scale_x_continuous(labels = dollar) +
      scale_y_continuous(labels = dollar) +
      coord_cartesian(ylim = c(-1500, 3000)) +
      labs(
        title = "Residuals vs. fitted values",
        x = "Fitted (predicted) weekly wage", y = "Residual (actual - predicted)",
        color = NULL,
        caption = "Dashed line = 0 (perfect prediction). Solid dark line = smoothed trend of residuals.\ny-axis zoomed to -$1,500 to $3,000; a few counties sit higher."
      ) +
      guides(color = guide_legend(override.aes = list(alpha = 1, size = 2), ncol = 2)) +
      theme_bls(base_size = 10) +
      theme(legend.position = "bottom", legend.text = element_text(size = 7))
  }, res = 96)
  }
# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
