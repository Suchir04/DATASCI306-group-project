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
# STEP 1: LOAD, AUDIT, AND CLEAN THE BLS DATA AT STARTUP
# ==============================================================================
# The healthcare analysis uses QCEW counties and the two OEWS files.
# The monthly series is used for the data-quality and units audit.
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(),
                   qtr = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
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
ts_raw <- read_csv(
  "data/bls_timeseries.csv",
  col_types = cols(date = col_date(), value = col_double(), footnotes = col_character(),
                   .default = col_guess()),
  show_col_types = FALSE
)

industry_choices <- c(
  "Health Care and Social Assistance" = "62",
  "Retail Trade" = "44-45",
  "Manufacturing" = "31-33"
)
occupation_choices <- c(
  "Registered Nurses" = "29-1141",
  "Nursing Assistants" = "31-1131",
  "Home Health and Personal Care Aides" = "31-1120"
)

# Preserve missing monthly observations as NA. The complete calendar also
# exposes omitted rows and keeps lag(value, 12) aligned within each series.
calendar_months <- seq(min(ts_raw$date), max(ts_raw$date), by = "month")
ts_clean <- ts_raw |>
  select(series_id, metric, date, value, footnotes) |>
  group_by(series_id, metric) |>
  complete(date = calendar_months) |>
  ungroup() |>
  arrange(series_id, date) |>
  mutate(year = year(date), month = month(date),
         month_label = month(date, label = TRUE, abbr = TRUE))

october_gaps <- ts_clean |>
  filter(date == as.Date("2025-10-01"), is.na(value)) |>
  transmute(
    Series = str_replace_all(metric, "_", " "),
    `BLS footnote` = coalesce(footnotes, "No footnote in the downloaded file")
  )

# Index each series to its first positive reported observation. Preserve gaps
# and keep the baseline date so changes can be interpreted in context.
ts_indexed <- ts_clean |>
  group_by(series_id) |>
  mutate(
    base_value = first(value[is.finite(value) & value > 0]),
    base_date = first(date[is.finite(value) & value > 0]),
    index_100 = 100 * value / base_value
  ) |>
  ungroup()

# Pivot the four series used for derived monthly measures so each input comes
# from the same month. The October CPI gap carries through to real wages.
real_wage_base <- as.Date("2025-12-01")
ts_wide <- ts_clean |>
  filter(metric %in% c("Avg_Hourly_Earnings_Private", "CPI_All_Items",
                       "JOLTS_Quits_k", "JOLTS_Layoffs_Discharges_k")) |>
  select(date, year, month, month_label, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)
cpi_base <- ts_wide |>
  filter(date == real_wage_base, is.finite(CPI_All_Items), CPI_All_Items > 0) |>
  pull(CPI_All_Items) |>
  first()
ts_wide <- ts_wide |>
  mutate(
    Real_Wage = if_else(CPI_All_Items > 0, Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items), NA_real_),
    quits_to_layoffs = if_else(JOLTS_Layoffs_Discharges_k > 0,
                              JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k, NA_real_)
  )

# OEWS markers were turned into NA during download. Their original codes are
# unavailable here, so report missing counts without assigning a cause.
oews_audit <- bind_rows(
  summarise(oews_msa, across(c(h_mean, h_median, a_mean, a_median, a_pct90, tot_emp, loc_quotient),
                            ~ sum(is.na(.x)))) |>
    mutate(Dataset = "Metro"),
  summarise(oews_nat, across(c(h_mean, h_median, a_mean, a_median, a_pct90, tot_emp),
                            ~ sum(is.na(.x)))) |>
    mutate(Dataset = "National")
) |>
  select(Dataset, `Hourly mean` = h_mean, `Hourly median` = h_median,
         `Annual mean` = a_mean, `Annual median` = a_median, `Annual 90th pct.` = a_pct90,
         Employment = tot_emp, `Location quotient` = loc_quotient)

# OEWS levels overlap. Compare the raw row counts for the audit, then use
# detailed occupations for wage analyses and the total row for the U.S. total.
oews_hierarchy_audit <- bind_rows(
  count(oews_msa, o_group, name = "rows") |> mutate(dataset = "Metro rows"),
  count(oews_nat, o_group, name = "rows") |> mutate(dataset = "National rows")
) |>
  pivot_wider(names_from = dataset, values_from = rows) |>
  mutate(o_group = factor(o_group, levels = c("detailed", "broad", "minor", "major", "total"))) |>
  arrange(o_group) |>
  rename(`SOC level` = o_group)

oews_national_total <- oews_nat |>
  filter(o_group == "total", occ_code == "00-0000") |>
  pull(tot_emp)
oews_stacked_sum <- sum(oews_nat$tot_emp, na.rm = TRUE)

# Wage comparisons only need an annual median. Require employment and location
# quotient separately for analyses that need them, such as the nurse model.
oews_msa_clean <- oews_msa |>
  filter(area_type == 4, o_group == "detailed", occ_code %in% occupation_choices,
         is.finite(a_median), a_median > 0) |>
  mutate(metro_label = str_wrap(str_squish(area_title), width = 32))
oews_nat_clean <- oews_nat |>
  filter(o_group == "detailed", occ_code %in% occupation_choices,
         is.finite(a_median), a_median > 0) |>
  mutate(
    occupation_label = str_replace(str_squish(occ_title), ", All Other$", " (other)"),
    spread_ratio = if_else(is.finite(a_pct10) & a_pct10 > 0 & is.finite(a_pct90),
                           a_pct90 / a_pct10, NA_real_),
    pay_skew = (a_mean - a_median) / a_median
  )

# Check that the lookup has one row per occupation before joining by SOC code.
oews_benchmarks <- oews_nat_clean |>
  select(occ_code, occupation_label, national_median = a_median)
stopifnot(!anyDuplicated(oews_benchmarks$occ_code))

oews_msa_clean <- oews_msa_clean |>
  left_join(oews_benchmarks, by = "occ_code") |>
  mutate(
    occupation_label = coalesce(occupation_label,
                                str_replace(str_squish(occ_title), ", All Other$", " (other)")),
    metro_pay_premium_pct = 100 * (a_median - national_median) / national_median
  )
oews_msa_with_concentration <- oews_msa_clean |>
  filter(is.finite(tot_emp), tot_emp > 0, is.finite(loc_quotient), loc_quotient >= 0)
metro_min_employment <- 500
oews_msa_scatter <- oews_msa_with_concentration |>
  filter(tot_emp >= metro_min_employment)
nurse_metros <- oews_msa_scatter |>
  filter(occ_code == occupation_choices[["Registered Nurses"]])

# Repeat the same filter and grouped summary for each employment cutoff.
metro_cutoff_audit <- tibble()
for (minimum_jobs in c(0, metro_min_employment, 1000)) {
  cutoff_summary <- oews_msa_with_concentration |>
    filter(tot_emp >= minimum_jobs) |>
    group_by(Occupation = occ_title) |>
    summarise(Metros = n_distinct(area), `Max location quotient` = max(loc_quotient),
              .groups = "drop") |>
    mutate(`Employment cutoff` = minimum_jobs)
  metro_cutoff_audit <- bind_rows(metro_cutoff_audit, cutoff_summary)
}
metro_cutoff_audit <- metro_cutoff_audit |>
  select(Occupation, `Employment cutoff`, Metros, `Max location quotient`) |>
  arrange(Occupation, `Employment cutoff`)

# Classify geography before filtering so exclusions can be counted. Use the
# state lookup as an allowlist for the 50 states and D.C. and for region labels.
qcew_geography <- qcew_raw |>
  mutate(
    state_fips = str_sub(area_fips, 1, 2),
    geography = case_when(
      is.na(area_fips) | !str_detect(area_fips, "^[0-9]{5}$") ~ "Other non-county or invalid code",
      str_detect(area_fips, "000$") ~ "Aggregate ending in 000",
      str_detect(area_fips, "999$") ~ "Unassigned ending in 999",
      !state_fips %in% state_lookup$state_fips ~ "Outside the 50 states and D.C.",
      TRUE ~ "Eligible county"
    )
  )

qcew_selected <- qcew_geography |>
  filter(geography == "Eligible county", own_code == 5, agglvl_code == 74,
         industry_code %in% industry_choices)
qcew_clean <- qcew_selected |>
  filter(is.finite(annual_avg_wkly_wage), annual_avg_wkly_wage > 0,
         is.finite(annual_avg_emplvl), annual_avg_emplvl > 0) |>
  mutate(
    annual_avg_estabs = if_else(is.finite(annual_avg_estabs) & annual_avg_estabs > 0,
                               annual_avg_estabs, NA_real_),
    industry_display = names(industry_choices)[match(industry_code, industry_choices)],
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

qcew_geography_audit <- qcew_geography |>
  count(Geography = geography, name = "Rows")
qcew_county_coverage <- qcew_clean |>
  group_by(Industry = industry_display) |>
  summarise(Counties = n_distinct(area_fips), .groups = "drop") |>
  arrange(desc(Counties))

# Flag unusually high weekly wages within each industry using the outer
# Tukey fence (Q3 + 3 IQR). Keep the rows for later distribution plots.
qcew_clean <- qcew_clean |>
  group_by(industry_code) |>
  mutate(high_wage_outlier = annual_avg_wkly_wage >
           quantile(annual_avg_wkly_wage, 0.75) + 3 * IQR(annual_avg_wkly_wage)) |>
  ungroup()

qcew_outlier_audit <- qcew_clean |>
  group_by(industry_code) |>
  mutate(`Counties flagged` = sum(high_wage_outlier)) |>
  slice_max(annual_avg_wkly_wage, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(
    Industry = industry_display,
    `Counties flagged`,
    `Highest-wage county FIPS` = area_fips,
    `Weekly wage ($)` = dollar(annual_avg_wkly_wage, accuracy = 1),
    Jobs = comma(annual_avg_emplvl),
    Establishments = comma(annual_avg_estabs)
  )

feature_summary <- tribble(
  ~Feature, ~Source, ~Calculation, ~Meaning,
  "Metro pay premium (%)", "Metro + national OEWS",
  "100 × (metro median − national median) / national median",
  "How far a metro's median annual pay is above or below the U.S. median for the same occupation.",
  "Workers per establishment", "County QCEW",
  "Annual average employment / annual average establishments",
  "Average jobs per business location in a county and industry.",
  "Spread ratio", "National OEWS", "90th-percentile pay / 10th-percentile pay",
  "How many times as high annual pay is at the 90th percentile as at the 10th percentile.",
  "Pay skew", "National OEWS", "(Annual mean − annual median) / annual median",
  "The gap between mean and median annual pay as a share of the median.",
  "Real hourly wage", "Monthly BLS audit data", "Hourly earnings × (Dec 2025 CPI / monthly CPI)",
  "Private-sector hourly earnings in December 2025 dollars.",
  "Quits-to-layoffs ratio", "Monthly BLS audit data", "Quits / layoffs and discharges",
  "Voluntary quits per layoff or discharge that month."
)

# Group the counties before calling this summary, depending on the comparison.
summarise_county_wages <- function(counties) {
  counties |>
    summarise(
      county_count = n_distinct(area_fips),
      jobs = sum(annual_avg_emplvl),
      county_median = median(annual_avg_wkly_wage),
      county_mean = mean(annual_avg_wkly_wage),
      worker_average = sum(annual_avg_wkly_wage * annual_avg_emplvl) / sum(annual_avg_emplvl),
      .groups = "drop"
    ) |>
    mutate(gap = worker_average - county_median)
}

# Match official national benchmarks to the unfiltered 2024 private-sector
# county averages. The national rows never enter a county calculation.
benchmark_path <- "data/bls_qcew_us_benchmarks.csv"
qcew_us_benchmarks <- tibble(industry_code = character(), bls_weekly_wage = double())
if (file.exists(benchmark_path)) {
  qcew_us_benchmarks <- read_csv(
    benchmark_path,
    col_types = cols(area_fips = col_character(), industry_code = col_character(),
                     qtr = col_character(), .default = col_guess()),
    show_col_types = FALSE
  ) |>
    filter(area_fips == "US000", agglvl_code == 14, own_code == 5, year == 2024,
           str_to_upper(qtr) == "A", industry_code %in% industry_choices,
           annual_avg_wkly_wage > 0) |>
    transmute(industry_code, bls_weekly_wage = annual_avg_wkly_wage)
}
stopifnot(!anyDuplicated(qcew_us_benchmarks$industry_code))

qcew_benchmark_comparison <- qcew_clean |>
  filter(year == 2024, str_to_upper(qtr) == "A") |>
  group_by(industry_code, industry_display) |>
  summarise_county_wages() |>
  left_join(qcew_us_benchmarks, by = "industry_code") |>
  mutate(benchmark_gap = worker_average - bls_weekly_wage)

# ==============================================================================
# STEP 2: TEST THE CORRELATION BETWEEN NURSE CONCENTRATION AND PAY (TASK 5A)
# ==============================================================================
# Each eligible metro contributes one pair of values. The test treats these
# pairs as independent and measures the unadjusted linear association.
nurse_test <- cor.test(nurse_metros$loc_quotient, nurse_metros$a_median,
                       method = "pearson", alternative = "two.sided")
nurse_alpha <- 0.05
if (nurse_test$p.value < nurse_alpha) {
  nurse_decision <- "Reject H0"
  nurse_direction <- if (nurse_test$estimate < 0) "lower" else "higher"
  nurse_conclusion <- paste(
    "Among eligible metros, a higher concentration of registered nurses was associated with",
    nurse_direction, "median annual pay for registered nurses."
  )
} else {
  nurse_decision <- "Fail to reject H0"
  nurse_conclusion <- paste(
    "The data provide insufficient evidence of a linear association between",
    "registered nurse concentration and median annual pay across eligible metros."
  )
}


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  title = "Do Healthcare Hubs Pay a Premium?",

  dashboardHeader(title = "Healthcare Pay", titleWidth = 260),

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
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "County Industry", choices = industry_choices),
        selectInput("selected_region", "County Region", choices = c("All regions", sort(unique(qcew_clean$region)))),
        selectInput("selected_occupation", "Metro Occupation", choices = occupation_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 0, step = 50)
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
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Do Healthcare Hubs Pay a Premium?", style = "margin-top: 0; font-weight: 600;"),
            p("We use three U.S. Bureau of Labor Statistics datasets to study geographic differences in healthcare pay. The 2024 QCEW county data show average weekly wages in private Health Care and Social Assistance, Retail Trade, and Manufacturing. May 2024 OEWS metro data show median annual pay and local job concentration for registered nurses, nursing assistants, and home health and personal care aides. May 2024 OEWS national data provide the median pay benchmark for each occupation.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("How do private healthcare wages vary across U.S. regions, and how do they compare with Retail Trade and Manufacturing?"),
              tags$li("How different is the median county healthcare wage from the employment-weighted average, and which regions have the largest gaps?"),
              tags$li("Which of the three care occupations shows the most variation in metro pay relative to its own national median?"),
              tags$li("Do metros with a higher concentration of registered nurses pay them more after accounting for the number of nurses employed there?")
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
            title = "October 2025 Time-Series Gaps",
            status = "warning", solidHeader = TRUE, width = 12,
            p(textOutput("timeseries_audit_summary", inline = TRUE)),
            p("Missing monthly values stay blank. The monthly series is included for the audit."),
            tableOutput("october_gaps"),
            plotOutput("timeseries_index_plot", height = 285)
          )
        ),
        fluidRow(
          box(
            title = "Missing Values in the OEWS Downloads",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Wage comparisons use reported annual medians. The nurse model sample also requires a reported location quotient and at least 500 registered nurses. Location quotients are used for metros, so the national column entry is shown as a dash."),
            tableOutput("oews_audit"),
            h4("Occupational Classification Levels"),
            p(textOutput("oews_hierarchy_summary", inline = TRUE)),
            tableOutput("oews_hierarchy_audit")
          )
        ),
        fluidRow(
          box(
            title = "Small-Area Checks",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Metro scatterplots use at least 500 workers in the selected occupation. The table shows how larger employment cutoffs change metro coverage and the maximum location quotient."),
            tableOutput("metro_cutoff_audit"),
            p("County wage flags mark observations above the industry’s 75th percentile plus three interquartile ranges. The flagged observations remain in the wage data."),
            tableOutput("qcew_outlier_audit")
          )
        ),
        fluidRow(
          box(
            title = "QCEW County Geography and Coverage",
            status = "warning", solidHeader = TRUE, width = 12,
            p("County FIPS codes are read as text. Counts below reflect the downloadable county data after BLS disclosure suppressions were removed by the fetch script. Coverage can differ across industries."),
            p("The QCEW period code stays as text. A means annual average. Monthly dates use ordered January to December labels."),
            tableOutput("qcew_geography_audit"),
            p(textOutput("qcew_cleaning_summary", inline = TRUE)),
            tableOutput("qcew_county_coverage")
          )
        ),
        fluidRow(
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", width = 12,
            p("The metro pay premium compares pay for the same detailed occupation. A positive value means the metro pays above the national median."),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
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
            title = "County Weekly Wage Distributions",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_1", height = 340),
            p(textOutput("task3_industry_insight", inline = TRUE))
          )
        ),
        fluidRow(
          box(
            title = "Typical County and Typical Worker by Industry",
            status = "info", solidHeader = TRUE, width = 6,
            p("The median gives each county equal weight. The weighted average gives counties with more jobs greater weight."),
            tableOutput("task3_table")
          ),
          box(
            title = "Official 2024 BLS National Benchmark",
            status = "info", solidHeader = TRUE, width = 6,
            p("The county estimate uses all eligible counties in the 50 states and D.C. regardless of the sidebar filters. Disclosure suppression, geographic coverage, and rounding can contribute to differences."),
            p(textOutput("benchmark_status", inline = TRUE)),
            tableOutput("task3_benchmark_table"),
            tags$a("BLS QCEW 2024 annual averages", target = "_blank",
                   href = "https://www.bls.gov/cew/publications/employment-and-wages-annual-averages/2024/home.htm")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Median County Wage vs. Employment-Weighted Wage by Region",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(textOutput("task3_region_insight", inline = TRUE))
          ),
          box(
            title = "Weekly Wages by Industry and Region",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(textOutput("heatmap_insight", inline = TRUE))
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Metro Wages Above and Below the National Benchmark",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 425),
            p(textOutput("premium_bar_insight", inline = TRUE)),
            p("The OEWS metro charts include Puerto Rico.")
          ),
          box(
            title = "Metro Occupational Concentration and Annual Pay",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 425),
            p(textOutput("metro_scatter_insight", inline = TRUE))
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Metro Pay Premium Distribution by Occupation",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(textOutput("premium_histogram_insight", inline = TRUE))
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Correlation Between Nurse Concentration and Pay",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Each metro contributes its registered nurse location quotient and its median annual nurse pay. A location quotient above 1 means nursing accounts for a larger share of local jobs than it does nationally."),
            p(tags$strong("H0 (null) "), "The linear correlation between nurse concentration and median annual nurse pay across metros is zero."),
            p(tags$strong("H1 (alternative) "), "The linear correlation differs from zero."),
            tableOutput("hypothesis_test_table"),
            p(tags$strong("Conclusion "), nurse_conclusion),
            p("This comparison gives each metro equal weight and assumes independent metro observations. It describes the unadjusted relationship, before accounting for employment or regional cost-of-living differences."),
            p("Source: U.S. Bureau of Labor Statistics, May 2024 OEWS.")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Registered Nurse Pay Model", style = "margin-top: 0; font-weight: 600;"),
            p("OLS models the metro median annual nurse wage as a function of location quotient and the natural log of registered nurse employment. Pay is a continuous dollar outcome, and logging employment makes proportional changes in employment comparable across small and large metros."),
            p(tags$strong("Fitted equation "), textOutput("nurse_equation", inline = TRUE)),
            p(textOutput("nurse_model_fit", inline = TRUE))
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
            title = "Choose a Metro Scenario",
            status = "primary", solidHeader = TRUE, width = 4,
            numericInput("pred_lq", "Registered Nurse Location Quotient", value = 1,
                         min = min(nurse_metros$loc_quotient), max = max(nurse_metros$loc_quotient), step = 0.01),
            numericInput("pred_emp", "Registered Nurses Employed in Metro", value = 1000,
                         min = min(nurse_metros$tot_emp), max = max(nurse_metros$tot_emp), step = 10),
            p("Inputs are limited to the observed range of each predictor.")
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table"),
            p("The 95% confidence interval describes uncertainty in the model’s mean response for metros with these inputs. The national benchmark is the BLS median for registered nurses.")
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
            title = "Unadjusted Trend in Nurse Concentration and Pay",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p("The straight line shows the relationship examined in Part A. For the relationship holding employment fixed, see the location quotient coefficient above.")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(textOutput("nurse_residual_insight", inline = TRUE)),
            p("The model leaves out local cost of living and the mix of healthcare employers. Interpret the slopes as associations across metros.")
          )
        )
      )
    )
  )
)

# ==============================================================================
# SERVER LOGIC: AUDIT, CHARTS, HYPOTHESIS TEST, MODEL, AND PREDICTIONS
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(n_distinct(qcew_clean$area_fips)), "Counties in Wage Comparisons",
             color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(n_distinct(oews_msa_clean$area)), "Metros in Wage Comparisons",
             color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(comma(n_distinct(nurse_metros$area)), "Metros in the Nurse Model Sample",
             color = "purple", width = NULL)
  })

  output$timeseries_audit_summary <- renderText({
    paste0(nrow(october_gaps), " series with missing values in October 2025. ",
           "Missing values across the full monthly calendar: ", sum(is.na(ts_clean$value)), ".")
  })
  output$october_gaps <- renderTable(october_gaps, striped = TRUE, width = "100%")
  output$timeseries_index_plot <- renderPlot({
    ts_indexed |>
      filter(metric %in% c("Avg_Hourly_Earnings_Private", "CPI_All_Items", "Unemployment_Rate_Pct")) |>
      mutate(series_label = recode(metric,
        Avg_Hourly_Earnings_Private = "Hourly earnings",
        CPI_All_Items = "CPI (all items)",
        Unemployment_Rate_Pct = "Unemployment rate"
      )) |>
      ggplot(aes(date, index_100, colour = series_label)) +
      geom_hline(yintercept = 100, colour = "grey65") +
      geom_line(linewidth = 0.75) +
      labs(title = "Comparing monthly series on a common scale",
           subtitle = paste("Each series starts at 100 in its first reported month.",
                            "Missing observations leave gaps."),
           x = NULL, y = "Index", colour = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics") +
      theme_bls()
  })
  output$oews_audit <- renderTable(oews_audit, striped = TRUE, width = "100%", na = "—")
  output$oews_hierarchy_summary <- renderText({
    paste0("Summing every national classification level gives ",
           comma(oews_stacked_sum), " jobs because the levels overlap. The official ",
           "All Occupations row reports ", comma(oews_national_total),
           " jobs. The healthcare analysis uses detailed occupations.")
  })
  output$oews_hierarchy_audit <- renderTable(oews_hierarchy_audit, striped = TRUE, width = "100%", na = "—")
  output$metro_cutoff_audit <- renderTable(metro_cutoff_audit, striped = TRUE, width = "100%", digits = 2)
  output$qcew_outlier_audit <- renderTable(qcew_outlier_audit, striped = TRUE, width = "100%")
  output$qcew_geography_audit <- renderTable(qcew_geography_audit, striped = TRUE, width = "100%")
  output$qcew_cleaning_summary <- renderText({
    paste0(comma(nrow(qcew_selected) - nrow(qcew_clean)),
           " rows in the selected private industries were excluded for missing or nonpositive wages or employment.")
  })
  output$qcew_county_coverage <- renderTable(qcew_county_coverage, striped = TRUE, width = "100%")

  output$features_table <- renderTable(feature_summary, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  county_employment_filter <- reactive({
    req(input$min_emp)
    filter(qcew_clean, annual_avg_emplvl >= input$min_emp)
  })
  county_comparison_data <- reactive({
    req(input$selected_region)
    filter(county_employment_filter(), input$selected_region == "All regions" |
             region == input$selected_region)
  })
  industry_wages <- reactive({
    county_comparison_data() |>
      group_by(industry_code, industry_display) |>
      summarise_county_wages()
  })
  selected_industry_wages <- reactive({
    req(input$selected_industry)
    filter(industry_wages(), industry_code == input$selected_industry)
  })
  regional_wages <- reactive({
    req(input$selected_industry)
    county_employment_filter() |>
      filter(industry_code == input$selected_industry) |>
      group_by(region) |>
      summarise_county_wages()
  })

  output$kpi_total_emp <- renderValueBox({
    row <- selected_industry_wages()
    valueBox(if (nrow(row)) comma(row$jobs) else "—", "Jobs in Selected Industry",
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    row <- selected_industry_wages()
    valueBox(if (nrow(row)) dollar(row$worker_average) else "—", "Worker-Weighted Weekly Wage",
             color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    row <- selected_industry_wages()
    valueBox(if (nrow(row)) dollar(row$county_median) else "—", "Median County Weekly Wage",
             color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    wages <- industry_wages()
    validate(need(nrow(wages) > 0, "No counties meet the current filters."))
    wages |>
      arrange(desc(abs(gap))) |>
      transmute(Industry = industry_display, Counties = county_count,
                `County median` = dollar(county_median),
                `Worker average` = dollar(worker_average),
                `Gap ($)` = dollar(gap),
                `Gap (%)` = percent(gap / county_median, accuracy = 0.1))
  }, striped = TRUE, width = "100%")

  output$task3_industry_insight <- renderText({
    wages <- industry_wages()
    validate(need(nrow(wages) > 0, "No counties meet the current filters."))
    largest <- slice_max(wages, abs(gap), n = 1, with_ties = FALSE)
    weighting_gap <- largest$worker_average - largest$county_mean
    weighting_note <- if (weighting_gap > 0.005) {
      "Relative to the simple county mean, employment weighting raises the average, indicating that jobs are concentrated in higher-paying counties."
    } else if (weighting_gap < -0.005) {
      "Relative to the simple county mean, employment weighting lowers the average, indicating that jobs are concentrated in lower-paying counties."
    } else {
      "Employment weighting has little effect relative to the simple county mean."
    }
    paste0(largest$industry_display, " has the largest absolute gap (",
           dollar(largest$gap), " per week, worker average minus county median). ", weighting_note)
  })
  output$task3_region_insight <- renderText({
    wages <- regional_wages()
    validate(need(nrow(wages) > 0, "No counties meet the current filters."))
    largest <- slice_max(wages, abs(gap), n = 1, with_ties = FALSE)
    label <- names(industry_choices)[match(input$selected_industry, industry_choices)]
    paste0("For ", label, ", the ", largest$region, " has the largest absolute regional gap (",
           dollar(largest$gap), " per week, worker average minus county median).")
  })
  output$benchmark_status <- renderText({
    if (anyNA(qcew_benchmark_comparison$bls_weekly_wage)) {
      "A dash marks a missing US000 value. Run fetch_bls_data.R to download the official benchmark rows, then restart the app."
    } else {
      "US000 is the published U.S. total for each private industry. The gap is the county estimate minus the official BLS wage."
    }
  })
  output$task3_benchmark_table <- renderTable({
    qcew_benchmark_comparison |>
      transmute(Industry = industry_display,
                `County estimate` = dollar(worker_average),
                `BLS US000` = dollar(bls_weekly_wage),
                `Gap ($)` = dollar(benchmark_gap))
  }, striped = TRUE, width = "100%", na = "—")

  wage_colors <- c("County median" = "#25486f", "Worker average" = "#a24621")
  output$chart_1 <- renderPlot({
    counties <- county_comparison_data()
    validate(need(nrow(counties) > 0, "No counties meet the current filters."))
    violin_counties <- counties |>
      group_by(industry_display) |>
      filter(n() >= 2) |>
      ungroup()
    ggplot(counties, aes(annual_avg_wkly_wage, industry_display)) +
      geom_violin(data = violin_counties, orientation = "y", fill = "#dce7f1", colour = "#8194a8") +
      geom_boxplot(orientation = "y", width = 0.16, outlier.alpha = 0.35) +
      geom_point(data = industry_wages(),
                 aes(worker_average, industry_display, colour = "Worker average"), size = 3) +
      scale_colour_manual(values = wage_colors) +
      scale_x_continuous(labels = label_dollar()) +
      scale_y_discrete(labels = label_wrap(23)) +
      labs(subtitle = paste(input$selected_region, "· Boxplot center line shows the county median"),
           x = "County average weekly wage", y = NULL, colour = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW") +
      theme_bls()
  }, res = 96)

  output$chart_2 <- renderPlot({
    wages <- regional_wages()
    validate(need(nrow(wages) > 0, "No counties meet the current filters."))
    points <- wages |>
      pivot_longer(c(county_median, worker_average), names_to = "statistic", values_to = "wage") |>
      mutate(statistic = recode(statistic, county_median = "County median", worker_average = "Worker average"))
    label <- names(industry_choices)[match(input$selected_industry, industry_choices)]
    ggplot(wages, aes(y = region)) +
      geom_segment(aes(x = county_median, xend = worker_average, yend = region),
                   linewidth = 1, colour = "#aebac5") +
      geom_point(data = points, aes(x = wage, colour = statistic), size = 3) +
      scale_colour_manual(values = wage_colors) +
      scale_x_continuous(labels = label_dollar()) +
      labs(subtitle = label, x = "Average weekly wage", y = NULL, colour = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW") +
      theme_bls()
  }, res = 96)

  # Chart 3: Compare industries across all four regions at the selected
  # county employment cutoff.
  industry_region_wages <- reactive({
    county_employment_filter() |>
      group_by(region, industry_display) |>
      summarise_county_wages()
  })
  output$chart_3 <- renderPlot({
    wages <- industry_region_wages()
    validate(need(nrow(wages) > 0, "No counties meet the employment cutoff."))
    ggplot(wages, aes(region, industry_display, fill = worker_average)) +
      geom_tile(colour = "white", linewidth = 0.6) +
      scale_fill_viridis_c(breaks = breaks_extended(n = 3),
                           labels = label_dollar(accuracy = 1),
                           guide = guide_colourbar(barwidth = grid::unit(2.4, "in"))) +
      scale_x_discrete(guide = guide_axis(angle = 30)) +
      scale_y_discrete(labels = label_wrap(19)) +
      labs(subtitle = str_wrap("County wages weighted by employment across all four regions.", 40),
           x = "U.S. region", y = NULL, fill = "Weekly wage",
           caption = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW") +
      theme_bls() +
      theme(legend.position = "bottom",
            legend.location = "plot",
            legend.title.position = "top",
            plot.title.position = "plot",
            plot.caption.position = "plot")
  }, res = 96)
  output$heatmap_insight <- renderText({
    wages <- industry_region_wages()
    validate(need(nrow(wages) > 0, "No counties meet the employment cutoff."))
    highest <- wages |> arrange(desc(worker_average)) |> slice_head(n = 1)
    paste0(highest$industry_display, " in the ", highest$region,
           " has the highest employment-weighted wage at ", dollar(highest$worker_average),
           " per week at this cutoff.")
  })

  occupation_name <- reactive({
    req(input$selected_occupation)
    names(occupation_choices)[match(input$selected_occupation, occupation_choices)]
  })
  metro_premiums <- reactive({
    req(input$selected_occupation)
    oews_msa_clean |>
      filter(occ_code == input$selected_occupation, is.finite(metro_pay_premium_pct))
  })
  occupation_scatter <- reactive({
    req(input$selected_occupation)
    filter(oews_msa_scatter, occ_code == input$selected_occupation)
  })

  # Chart 4: Show up to four metros above and below the national benchmark.
  output$chart_4 <- renderPlot({
    metros <- metro_premiums()
    validate(need(nrow(metros) > 0, "No metro pay premiums are available."))
    highest <- metros |>
      filter(metro_pay_premium_pct > 0) |>
      arrange(desc(metro_pay_premium_pct)) |>
      slice_head(n = 4)
    lowest <- metros |>
      filter(metro_pay_premium_pct < 0) |>
      arrange(metro_pay_premium_pct) |>
      slice_head(n = 4)
    extremes <- bind_rows(highest, lowest)
    validate(need(nrow(extremes) > 0, "All metro wages match the national benchmark."))
    ggplot(extremes, aes(reorder(metro_label, metro_pay_premium_pct), metro_pay_premium_pct,
                         fill = metro_pay_premium_pct > 0)) +
      geom_col(width = 0.7, show.legend = FALSE) +
      geom_hline(yintercept = 0, colour = "grey35") +
      coord_flip() +
      scale_fill_manual(values = c("FALSE" = "#a24621", "TRUE" = "#25486f")) +
      scale_y_continuous(labels = label_number(suffix = "%")) +
      labs(subtitle = str_wrap(occupation_name(), 38), x = "Metro area",
           y = "Difference from U.S. median pay",
           caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS") +
      theme_bls(11)
  }, res = 96)
  output$premium_bar_insight <- renderText({
    metros <- metro_premiums()
    validate(need(nrow(metros) > 0, "No metro pay premiums are available."))
    highest <- metros |> arrange(desc(metro_pay_premium_pct)) |> slice_head(n = 1)
    lowest <- metros |> arrange(metro_pay_premium_pct) |> slice_head(n = 1)
    paste0("Relative to the national median of ", dollar(highest$national_median, accuracy = 1),
           ", the pay difference ranges from ", lowest$area_title, " (",
           round(lowest$metro_pay_premium_pct, 1), "%) to ", highest$area_title, " (",
           round(highest$metro_pay_premium_pct, 1), "%).")
  })

  # Chart 5: Compare concentration with wage for metros above the audit cutoff.
  output$chart_5 <- renderPlot({
    metros <- occupation_scatter()
    validate(need(nrow(metros) > 0, "No eligible metros are available."))
    ggplot(metros, aes(loc_quotient, a_median, size = tot_emp)) +
      geom_vline(xintercept = 1, linetype = "dashed", colour = "grey45") +
      geom_point(colour = "#25486f", alpha = 0.55) +
      scale_size_continuous(labels = label_comma(), range = c(1.5, 6)) +
      scale_y_continuous(labels = label_dollar()) +
      labs(subtitle = paste0(str_wrap(occupation_name(), 38), "\nMetros with at least ", metro_min_employment, " jobs"),
           x = "Location quotient (U.S. job share = 1)", y = "Median annual pay",
           size = "Jobs in metro",
           caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS") +
      theme_bls()
  }, res = 96)
  output$metro_scatter_insight <- renderText({
    metros <- occupation_scatter()
    validate(need(nrow(metros) > 0, "No eligible metros are available."))
    common <- filter(metros, loc_quotient > 1)
    other <- filter(metros, loc_quotient <= 1)
    if (nrow(common) == 0 || nrow(other) == 0) {
      return(paste(nrow(metros), "metros meet the cutoff and fall on the same side of the comparison."))
    }
    paste0("The median of metro wage estimates is ", dollar(median(common$a_median), accuracy = 1),
           " where the occupation is more concentrated than nationally, versus ",
           dollar(median(other$a_median), accuracy = 1), " in other eligible metros.")
  })

  # Chart 6: Show how common large premiums or discounts are across metros.
  output$chart_6 <- renderPlot({
    metros <- metro_premiums()
    validate(need(nrow(metros) > 0, "No metro pay premiums are available."))
    ggplot(metros, aes(metro_pay_premium_pct)) +
      geom_histogram(binwidth = 5, boundary = 0, fill = "#25486f", colour = "white") +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "#a24621") +
      scale_x_continuous(labels = label_number(suffix = "%")) +
      labs(subtitle = paste(occupation_name(), "· Dashed line marks the U.S. median"),
           x = "Difference from U.S. median pay", y = "Number of metros",
           caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS") +
      theme_bls()
  }, res = 96)
  output$premium_histogram_insight <- renderText({
    metros <- metro_premiums()
    validate(need(nrow(metros) > 0, "No metro pay premiums are available."))
    spreads <- oews_msa_clean |>
      filter(is.finite(metro_pay_premium_pct)) |>
      group_by(occupation_label) |>
      summarise(spread = IQR(metro_pay_premium_pct), .groups = "drop") |>
      arrange(desc(spread))
    paste0(sum(metros$metro_pay_premium_pct > 0), " of ", nrow(metros),
           " metros pay above the U.S. median for the selected occupation. Across the three occupations, ",
           spreads$occupation_label[1], " have the widest middle 50% of metro pay differences (",
           round(spreads$spread[1], 1), " percentage points).")
  })

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    tibble(
      Measure = c("Test", "Variables", "Sample", "Correlation (r)", "95% CI for r",
                  "t-statistic (degrees of freedom)", "p-value", "Decision at α = 0.05"),
      Result = c(
        "Two-sided Pearson correlation test",
        "Location quotient and median annual pay for registered nurses",
        paste(nrow(nurse_metros), "metros with at least", metro_min_employment,
              "registered nurses and reported values for both variables"),
        sprintf("%.3f", nurse_test$estimate),
        sprintf("%.3f to %.3f", nurse_test$conf.int[1], nurse_test$conf.int[2]),
        sprintf("%.3f (%d)", nurse_test$statistic, as.integer(nurse_test$parameter)),
        format.pval(nurse_test$p.value, digits = 3),
        nurse_decision
      )
    )
  }, striped = TRUE, width = "100%")

  # STEP 7: FIT THE NURSE WAGE MODEL ONCE PER SESSION (TASK 5B)
  nurse_lm <- lm(a_median ~ loc_quotient + log(tot_emp), data = nurse_metros)
  nurse_fit <- broom::glance(nurse_lm)
  nurse_coefs <- broom::tidy(nurse_lm)
  nurse_diagnostics <- broom::augment(nurse_lm, data = nurse_metros)
  nurse_benchmark <- oews_nat_clean |>
    filter(occ_code == occupation_choices[["Registered Nurses"]]) |>
    pull(a_median) |>
    first()

  output$nurse_equation <- renderText({
    b <- coef(nurse_lm)
    sprintf("Predicted annual pay ($) = %.0f %+.0f × location quotient %+.0f × log(nurse employment)",
            b[1], b[2], b[3])
  })
  output$nurse_model_fit <- renderText({
    paste0("The predictors explain ", percent(nurse_fit$r.squared, accuracy = 0.1),
           " of the variation in median annual nurse pay across the metros in this sample. ",
           "The residual standard error is ", dollar(nurse_fit$sigma, accuracy = 1), ".")
  })
  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f / %.3f", nurse_fit$r.squared, nurse_fit$adj.r.squared),
             "R² / Adjusted R²", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(nurse_fit$nobs), "Metros in Model", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("%.2f", nurse_fit$statistic),
             paste0("Model F-statistic · p = ", format.pval(nurse_fit$p.value, digits = 3)),
             color = "green", width = NULL)
  })

  output$lm_coef_table <- renderTable({
    nurse_coefs |>
      mutate(
        Interpretation = case_when(
          term == "loc_quotient" ~ paste0(
            "At the same nurse employment, a 1-point increase in location quotient ",
            "is associated with a ", dollar(abs(estimate), accuracy = 1),
            if_else(estimate < 0, " decrease", " increase"), " in predicted annual pay."
          ),
          term == "log(tot_emp)" ~ paste0(
            "At the same location quotient, doubling nurse employment is associated with a ",
            dollar(abs(estimate) * log(2), accuracy = 1),
            if_else(estimate < 0, " decrease", " increase"), " in predicted annual pay."
          ),
          TRUE ~ paste(
            "The fitted constant corresponds to location quotient 0 and one registered nurse.",
            "Those inputs are outside the sample."
          )
        )
      ) |>
      transmute(
        Term = recode(term, "(Intercept)" = "Intercept", loc_quotient = "Location quotient",
                      "log(tot_emp)" = "Log of nurse employment"),
        `Estimate ($)` = round(estimate, 2),
        `Std. error ($)` = round(std.error, 2),
        `t-statistic` = round(statistic, 3),
        `p-value` = format.pval(p.value, digits = 3),
        Interpretation
      )
  }, striped = TRUE, width = "100%", digits = 3)

  # Changing either input recomputes the prediction from the same fitted model.
  nurse_prediction <- reactive({
    req(input$pred_lq, input$pred_emp)
    validate(
      need(is.finite(input$pred_lq) && input$pred_lq >= min(nurse_metros$loc_quotient) &&
             input$pred_lq <= max(nurse_metros$loc_quotient),
           "Enter a location quotient within the observed range."),
      need(is.finite(input$pred_emp) && input$pred_emp >= min(nurse_metros$tot_emp) &&
             input$pred_emp <= max(nurse_metros$tot_emp),
           "Enter a nurse employment count within the observed range.")
    )
    new_metro <- tibble(loc_quotient = input$pred_lq, tot_emp = input$pred_emp)
    predict(nurse_lm, newdata = new_metro, interval = "confidence", level = 0.95)
  })
  output$pred_table <- renderTable({
    predicted <- nurse_prediction()
    tibble(
      Measure = c("Predicted median annual pay", "95% confidence interval for mean response",
                  "Median of the observed metro wage estimates", "BLS national median",
                  "Predicted pay minus national median"),
      Result = c(
        dollar(predicted[1, "fit"], accuracy = 1),
        paste(dollar(predicted[1, "lwr"], accuracy = 1), "to",
              dollar(predicted[1, "upr"], accuracy = 1)),
        dollar(median(nurse_metros$a_median), accuracy = 1),
        dollar(nurse_benchmark, accuracy = 1),
        dollar(predicted[1, "fit"] - nurse_benchmark, accuracy = 1)
      )
    )
  }, striped = TRUE, width = "100%", na = "—")
  output$pred_plot <- renderPlot({
    predicted <- nurse_prediction()
    wage_lines <- tibble(
      Measure = c("Model prediction", "BLS national median"),
      wage = c(predicted[1, "fit"], nurse_benchmark)
    ) |>
      filter(is.finite(wage))
    ggplot(nurse_metros, aes(a_median)) +
      geom_histogram(binwidth = 5000, fill = "#dce7f1", colour = "white") +
      geom_vline(data = wage_lines, aes(xintercept = wage, colour = Measure, linetype = Measure),
                 linewidth = 1) +
      scale_colour_manual(values = c("Model prediction" = "#25486f", "BLS national median" = "#a24621")) +
      scale_x_continuous(labels = label_dollar(scale = 1 / 1000, suffix = "k")) +
      labs(x = "Median annual nurse pay", y = "Number of metros", colour = NULL, linetype = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS") +
      theme_bls()
  }, res = 96)

  output$lm_trend_plot <- renderPlot({
    ggplot(nurse_metros, aes(loc_quotient, a_median)) +
      geom_point(colour = "#25486f", alpha = 0.55) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#a24621") +
      scale_y_continuous(labels = label_dollar(scale = 1 / 1000, suffix = "k")) +
      labs(x = "Nurse location quotient", y = "Median annual nurse pay",
           caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS") +
      theme_bls()
  }, res = 96)
  output$lm_resid_plot <- renderPlot({
    ggplot(nurse_diagnostics, aes(.fitted, .resid)) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "#a24621") +
      geom_point(colour = "#25486f", alpha = 0.55) +
      scale_x_continuous(labels = label_dollar(scale = 1 / 1000, suffix = "k")) +
      scale_y_continuous(labels = label_dollar(scale = 1 / 1000, suffix = "k")) +
      labs(x = "Fitted annual pay", y = "Observed minus fitted pay",
           caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS") +
      theme_bls()
  }, res = 96)
  output$nurse_residual_insight <- renderText({
    residual_spread <- nurse_diagnostics |>
      mutate(fitted_quartile = ntile(.fitted, 4)) |>
      group_by(fitted_quartile) |>
      summarise(spread = sd(.resid), .groups = "drop")
    largest <- nurse_diagnostics |>
      arrange(desc(abs(.resid))) |>
      slice_head(n = 1)
    paste0("Many residuals fall below zero near the upper end of fitted pay, alongside several large positive errors. Their spread grows ",
           "from ", dollar(residual_spread$spread[1], accuracy = 1), " in the lowest fitted quartile to ",
           dollar(residual_spread$spread[4], accuracy = 1), " in the highest (standard deviation). ",
           largest$area_title, " has the largest absolute error at ",
           dollar(abs(largest$.resid), accuracy = 1), ". The unequal spread limits the usual OLS intervals.")
  })
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
