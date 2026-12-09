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
            p(tags$b("Insight: "), "Across industries, the weighted average county wage is consistently higher than the unweighted median county wage. This indicates that counties with greater employment contribute disproportionately to the overall wage average. The greatest difference between weighted and unweighted wages occurs in the Information Technology and Media industry, followed by the Arts Entertainment Recreation industry. This can suggest that employment in these two industries are more heavily concentrated in counties with higher wages compared to the other industries. Use the sidebar filter to see the boxplot and violin plot for a selected industry.", style = "margin-top: 8px; color: #4a5568;")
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
            p(tags$b("Insight: "), "The distributions of county-level average weekly wages vary across industries. The Information Technology and Media industry and the Arts Entertainment Recreation industry exhibit particularly pronounced right skew in their distributions, indicating that a relatively small number of counties have substantially higher average wages than the typical county. The distribution of average wage in the Healthcare Social Assistance Industry appears more symmetric by comparison, while the distributions of average wage in the Retail Trade industry and the Professional Scientific Tech Services industry also exhibit a right-skewed pattern. Use the sidebar filter to see the distribution of average weekly wage for the selected industry.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3 (Bar Chart): Which Industry has the Largest Average Workplace?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "Comparing the median workplace size across industries, the Healthcare Social Assistance industry has the largest median workplace size, followed by the Retail Trade industry. This suggests that the typical workplace in the Healthcare Social Assistance industry employ more workers than those in the other industries. Interestingly, the Professional Scientific Tech Services industry and the Information Tech and Media industry have the lowest median workplace sizes despite having higher wages than the other industries.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4 (Dumbbell Range): How Spread Out Is Pay Within Each Sector?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "Healthcare has by far the biggest spread in pay: its jobs range from about $37K to $238K a year, a $201K gap. Food Preparation has the smallest gap (about $31K). For a typical worker (orange dot), Tech/Math pays the most (about $109K) and Food Preparation the least (about $34K), a gap of roughly $74K a year.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5 (Scatter + lm Lines): Do Bigger Workplaces Pay More?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "In all three sectors the line slopes upward, so counties with bigger workplaces tend to pay more. The link is strongest in Retail Trade (correlation about 0.51) and weakest in Information/Tech (about 0.13). But the lines sit at very different heights: Information/Tech pays more than Retail at almost every workplace size. Use the sidebar to highlight one sector.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6 (Heatmap): Median Weekly Wage by Sector and Workplace Size",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "Reading across each row, pay mostly rises as workplaces get bigger (Retail goes from $488 a week under 5 workers to $781 at 25+). But the jumps between rows (sectors) are much larger than the jumps across columns (sizes), so sector looks like a stronger predictor of wage than workplace size. We test this with lm() in Task 5. Healthcare has the largest typical workplaces (median about 14 workers per establishment) and Information/Tech the smallest (about 7). Numbers shown are at the default filter of 50+ employees.", style = "margin-top: 8px; color: #4a5568;")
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
  
  # Colorblind-safe colors, one per QCEW sector (used in Charts 5 and 6)
  sector_colors <- c(
    "Healthcare Social Assistance" = "#0072B2",
    "Information Tech Media"       = "#E69F00",
    "Retail Trade"                 = "#009E73"
  )
  
  # All 3 sectors, filtered only by the "Minimum County Employment" slider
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
  # Each line runs from the LOWEST-paid to the HIGHEST-paid job in a sector
  # (job = one detailed occupation's median annual wage). The dot in the middle
  # is the sector's employment-weighted average wage. Longer line = bigger spread.
  # ---------------------------------------------------------------------------
  output$chart_4 <- renderPlot({
    chart4_data <- oews_nat_clean |>
      filter(occupation_family != "Other") |>
      group_by(occupation_family) |>
      summarise(
        lowest_job   = min(a_median, na.rm = TRUE),
        highest_job  = max(a_median, na.rm = TRUE),
        weighted_avg = weighted.mean(a_median, w = tot_emp, na.rm = TRUE),
        n_jobs       = n(),
        .groups = "drop"
      ) |>
      mutate(
        spread = highest_job - lowest_job,
        occupation_family = fct_reorder(occupation_family, spread)
      )
    
    ggplot(chart4_data, aes(y = occupation_family)) +
      geom_segment(aes(x = lowest_job, xend = highest_job, yend = occupation_family),
                   linewidth = 3, color = "#CBD5E1", lineend = "round") +
      geom_point(aes(x = lowest_job),  size = 4, color = "#94A3B8") +
      geom_point(aes(x = highest_job), size = 4, color = "#1E3A5F") +
      geom_point(aes(x = weighted_avg), size = 4.5, shape = 21,
                 fill = "#E69F00", color = "white", stroke = 1.2) +
      geom_text(aes(x = highest_job, label = paste0("gap ", dollar(spread, scale = 1e-3, suffix = "K", accuracy = 1))),
                hjust = -0.15, size = 3.3, color = "#334155") +
      scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "K"),
                         expand = expansion(mult = c(0.05, 0.25))) +
      labs(
        title    = str_wrap("Healthcare has the widest pay gap between its jobs", width = 45),
        subtitle = "Grey = lowest-paid job, navy = highest-paid job,\norange = average for a typical worker (employment-weighted)",
        x = "Median annual wage of each occupation", y = NULL,
        caption  = "Source: BLS OEWS national, detailed occupations.\nTop-coded wages (some physicians) are excluded."
      ) +
      theme_bls()
  }, res = 96)
  
  # ---------------------------------------------------------------------------
  # CHART 5: Scatter plot with lm trend lines (QCEW county) -> RQ3 + RQ4
  # One point = one county-sector. x = workplace size (log scale), y = weekly wage.
  # The sector chosen in the sidebar is highlighted; the others fade.
  # ---------------------------------------------------------------------------
  output$chart_5 <- renderPlot({
    chart5_data <- all_sectors_data() |>
      mutate(is_selected = industry_clean == input$selected_industry)
    
    ggplot(chart5_data, aes(x = workers_per_estab, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(aes(alpha = is_selected), size = 1.3) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.3) +
      scale_alpha_manual(values = c(`TRUE` = 0.55, `FALSE` = 0.08), guide = "none") +
      scale_color_manual(values = sector_colors) +
      scale_x_log10(labels = label_number(accuracy = 1)) +
      scale_y_continuous(labels = dollar) +
      coord_cartesian(ylim = c(0, 3000)) +   # zoom in; a few extreme counties sit above $3,000
      labs(
        title    = "Bigger workplaces tend to pay more within each sector",
        subtitle = paste0("Each dot is a county; highlighted: ", input$selected_industry),
        x = "Workers per establishment (log scale)", y = "Average weekly wage",
        color = NULL,
        caption = "Source: BLS QCEW 2024. Lines = lm() fit per sector. Zoomed to $0-$3,000."
      ) +
      theme_bls() +
      guides(color = guide_legend(override.aes = list(alpha = 1, size = 3)))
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
      geom_text(aes(label = paste0(dollar(median_wage, accuracy = 1), "\n(", n_counties, " counties)"),
                    color = median_wage > 1150),
                size = 3.3, lineheight = 0.9, show.legend = FALSE) +
      scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#1E293B")) +
      scale_fill_gradient(low = "#EFF6FF", high = "#1E3A5F", labels = dollar) +
      labs(
        title    = "Median weekly wage by sector and workplace size",
        subtitle = "Darker = higher pay. Each cell is the median across counties in that group.",
        x = "Workers per establishment (workplace size)", y = NULL,
        fill = "Median weekly wage",
        caption = "Source: BLS QCEW 2024 county data. Cells with fewer than 5 counties are hidden."
      ) +
      theme_bls() +
      theme(panel.grid = element_blank(), legend.key.width = unit(1.6, "cm"))
  }, res = 96)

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
