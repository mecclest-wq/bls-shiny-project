#==============================================================================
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
# Time series: force every column type so nothing is mis-guessed
ts_raw <- read_csv(
  "data/bls_timeseries.csv",
  col_types = cols(
    series_id = col_character(),
    metric    = col_character(),
    year      = col_integer(),
    month     = col_integer(),
    date      = col_date(),
    value     = col_double(),
    footnotes = col_character()
  )
)

# OEWS: keep codes as text (so "00-0000" / area codes keep leading zeros),
# guess everything else using ALL rows (guess_max = Inf) so a column that is
# NA in the first 1,000 rows is not wrongly guessed as logical.
oews_numeric_cols <- c(
  "tot_emp", "emp_prse", "jobs_1000", "loc_quotient",
  "h_mean", "a_mean", "mean_prse",
  "h_pct10", "h_pct25", "h_median", "h_pct75", "h_pct90",
  "a_pct10", "a_pct25", "a_median", "a_pct75", "a_pct90"
)

read_oews <- function(path) {
  read_csv(
    path,
    col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
    guess_max = Inf,
    show_col_types = FALSE
  ) |>
    rename_with(str_to_lower) |>
    mutate(across(any_of(oews_numeric_cols), as.numeric))
}

oews_nat <- read_oews("data/bls_oews_national.csv")
oews_msa <- read_oews("data/bls_oews_msa.csv")

# Fail early with a clear message if the wrong sheet was saved by fetch_bls_data.R
needed_oews_cols <- c("area_title", "occ_code", "occ_title", "o_group", "tot_emp", "a_median")
stopifnot(
  "bls_oews_national.csv is missing expected columns - re-run fetch_bls_data.R" =
    all(needed_oews_cols %in% names(oews_nat)),
  "bls_oews_msa.csv is missing expected columns - re-run fetch_bls_data.R" =
    all(needed_oews_cols %in% names(oews_msa))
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

# PART A. TIME SERIES (bls_timeseries.csv)

ts_expected_metrics <- c(
  "CPI_All_Items", "CPI_Core_Ex_Food_Energy", "CPI_Food", "CPI_Shelter", "CPI_Energy",
  "Total_Nonfarm_Payrolls_k", "Avg_Hourly_Earnings_Private", "Unemployment_Rate_Pct",
  "JOLTS_Job_Openings_k", "JOLTS_Hires_k", "JOLTS_Quits_k", "JOLTS_Layoffs_Discharges_k"
)
stopifnot(
  "bls_timeseries.csv is missing one of the 12 starter series" =
    all(ts_expected_metrics %in% unique(ts_raw$metric))
)

# A1. Audit: raw NA counts per column and per metric
ts_na_by_column <- colSums(is.na(ts_raw))            # quick check (print in Console)
ts_n_raw        <- nrow(ts_raw)
ts_n_dupes      <- ts_n_raw - nrow(distinct(ts_raw, metric, date))

# A2. Make every month explicit. If the API skipped a month entirely (instead of
#     sending NA), complete() inserts that row as NA so lag(value, 12) still
#     lines up exactly 12 months back.
all_months <- seq(min(ts_raw$date), max(ts_raw$date), by = "month")

ts_long <- ts_raw |>
  distinct(metric, date, .keep_all = TRUE) |>         # drop any duplicate month
  select(series_id, metric, date, value, footnotes) |>
  complete(metric, date = all_months) |>
  group_by(metric) |>
  fill(series_id, .direction = "downup") |>
  arrange(date, .by_group = TRUE) |>                  # MUST sort before lag()
  mutate(
    year       = year(date),
    month_lbl  = month(date, label = TRUE, abbr = TRUE),  # ordered Jan < ... < Dec
    is_missing = is.na(value),
    # YoY / MoM computed BEFORE dropping NAs, so Nov 2025 still compares to Nov 2024
    yoy_pct = if_else(lag(value, 12) > 0, 100 * (value / lag(value, 12) - 1), NA_real_),
    mom_pct = if_else(lag(value, 1)  > 0, 100 * (value / lag(value, 1)  - 1), NA_real_)
  ) |>
  ungroup()

ts_n_inserted <- nrow(ts_long) - nrow(distinct(ts_raw, metric, date))

# A3. Which months / metrics are missing? (expect 2025-10-01: no CPI or CPS
#     household data were collected during the 2025 lapse in appropriations)
ts_gap_months <- ts_long |>
  filter(is_missing) |>
  count(date, name = "n_series_missing")

ts_missing_oct2025 <- ts_long |>
  filter(date == as.Date("2025-10-01"), is_missing) |>
  pull(metric)

ts_footnotes <- ts_raw |>
  filter(!is.na(footnotes)) |>
  distinct(metric, date, footnotes)

# Unit lookup so charts never put dollars, %, index points, and thousands on one axis
metric_units <- tribble(
  ~metric,                       ~unit,                       ~family,
  "CPI_All_Items",               "Index (1982-84 = 100)",     "Prices",
  "CPI_Core_Ex_Food_Energy",     "Index (1982-84 = 100)",     "Prices",
  "CPI_Food",                    "Index (1982-84 = 100)",     "Prices",
  "CPI_Shelter",                 "Index (1982-84 = 100)",     "Prices",
  "CPI_Energy",                  "Index (1982-84 = 100)",     "Prices",
  "Avg_Hourly_Earnings_Private", "Dollars per hour",          "Wages",
  "Total_Nonfarm_Payrolls_k",    "Thousands of jobs",         "Jobs",
  "Unemployment_Rate_Pct",       "Percent",                   "Jobs",
  "JOLTS_Job_Openings_k",        "Thousands",                 "Turnover",
  "JOLTS_Hires_k",               "Thousands",                 "Turnover",
  "JOLTS_Quits_k",               "Thousands",                 "Turnover",
  "JOLTS_Layoffs_Discharges_k",  "Thousands",                 "Turnover"
)

ts_long <- ts_long |>
  left_join(metric_units, by = "metric") |>
  mutate(metric_clean = str_replace_all(metric, "_", " ") |> str_remove(" k$| Pct$"))

# A4. Pivot wide (one column per series) so we can compute cross-series features
ts_wide <- ts_long |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

# Real-wage reference month = latest month with a CPI value (Dec 2025 if present)
cpi_base_date <- max(ts_wide$date[!is.na(ts_wide$CPI_All_Items)])
cpi_base      <- ts_wide$CPI_All_Items[ts_wide$date == cpi_base_date]
cpi_base_lbl  <- format(cpi_base_date, "%b %Y")

# A5. Feature engineering (time series)
ts_wide <- ts_wide |>
  mutate(
    year      = year(date),
    month_lbl = month(date, label = TRUE, abbr = TRUE),
    era = case_when(
      year <= 2019 ~ "2015-2019 Pre-pandemic",
      year == 2020 ~ "2020 Pandemic shock",
      year <= 2023 ~ "2021-2023 Inflation surge",
      TRUE         ~ "2024-2025 Cooling"
    ) |>
      factor(levels = c("2015-2019 Pre-pandemic", "2020 Pandemic shock",
                        "2021-2023 Inflation surge", "2024-2025 Cooling")),
    
    # Real_Wage: hourly pay in constant reference-month dollars.
    # Oct 2025 stays NA (CPI missing) - we do NOT invent a CPI value.
    Real_Wage = if_else(CPI_All_Items > 0,
                        Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items),
                        NA_real_),
    
    # quits_to_layoffs: worker bargaining power (> 1 = more quitting than firing)
    quits_to_layoffs = if_else(JOLTS_Layoffs_Discharges_k > 0,
                               JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
                               NA_real_),
    
    # openings_per_hire: how hard it is for employers to fill jobs
    openings_per_hire = if_else(JOLTS_Hires_k > 0,
                                JOLTS_Job_Openings_k / JOLTS_Hires_k,
                                NA_real_),
    
    # YoY growth rates (rows are already sorted by date, every month present)
    wage_yoy_pct      = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1),
    cpi_yoy_pct       = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    shelter_yoy_pct   = 100 * (CPI_Shelter   / lag(CPI_Shelter, 12)   - 1),
    food_yoy_pct      = 100 * (CPI_Food      / lag(CPI_Food, 12)      - 1),
    energy_yoy_pct    = 100 * (CPI_Energy    / lag(CPI_Energy, 12)    - 1),
    real_wage_yoy_pct = 100 * (Real_Wage     / lag(Real_Wage, 12)     - 1),
    
    # Positive = paychecks grew faster than prices over the past 12 months
    wage_minus_inflation = wage_yoy_pct - cpi_yoy_pct,
    
    is_gap_month = date %in% ts_gap_months$date
  )

# Rows with every core series present (use for t.test / lm later - drops 2025-10
# and the first 12 months, which have no YoY value)
ts_model_ready <- ts_wide |>
  filter(if_all(c(Real_Wage, wage_yoy_pct, cpi_yoy_pct, Unemployment_Rate_Pct,
                  JOLTS_Job_Openings_k, JOLTS_Quits_k, quits_to_layoffs),
                ~ !is.na(.x)))

# Helper for Index = 100 charts: rebases each series to 100 at the FIRST month
# of whatever window the user picks (call it inside a reactive later).
index_window <- function(df_long, start_date, end_date) {
  df_long |>
    filter(date >= start_date, date <= end_date) |>
    group_by(metric) |>
    arrange(date, .by_group = TRUE) |>
    mutate(
      base_value = first(na.omit(value)),
      index_100  = if_else(base_value > 0, 100 * value / base_value, NA_real_)
    ) |>
    ungroup()
}

# ==============================================================================
# PART B. OEWS NATIONAL (bls_oews_national.csv)
# ==============================================================================

# Keep only cross-industry rows if the file has an industry grouping column
keep_cross_industry <- function(df) {
  if ("i_group" %in% names(df) && any(df$i_group == "cross-industry", na.rm = TRUE)) {
    filter(df, i_group == "cross-industry")
  } else {
    df
  }
}

oews_nat <- oews_nat |>
  keep_cross_industry() |>
  mutate(o_group = str_to_lower(str_trim(o_group)),
         occ_title = str_squish(occ_title))

# B1. Audit the SOC hierarchy double-counting
nat_rows_by_group  <- count(oews_nat, o_group)
nat_emp_all_levels <- sum(oews_nat$tot_emp, na.rm = TRUE)
nat_emp_detailed   <- sum(oews_nat$tot_emp[oews_nat$o_group == "detailed"], na.rm = TRUE)
nat_emp_total_row  <- oews_nat |> filter(occ_code == "00-0000") |> pull(tot_emp) |> first()

# Major-group names (e.g., "15" -> "Computer and Mathematical") for labels
soc_major_lookup <- oews_nat |>
  filter(o_group == "major") |>
  transmute(soc_major   = str_sub(occ_code, 1, 2),
            major_title = str_remove(occ_title, " Occupations$")) |>
  distinct(soc_major, .keep_all = TRUE)

# CPI for May 2024 = OEWS reference month; lets us restate OEWS pay in the same
# constant dollars as Real_Wage (this is the bridge between our two datasets)
cpi_may2024 <- ts_wide$CPI_All_Items[ts_wide$date == as.Date("2024-05-01")]
if (length(cpi_may2024) != 1 || is.na(cpi_may2024)) {
  warning("CPI for May 2024 not found - OEWS real-dollar columns will be NA")
  cpi_may2024 <- NA_real_
}

# B2. Clean: ONE hierarchy level only (detailed), plus feature engineering
oews_nat_clean <- oews_nat |>
  filter(o_group == "detailed") |>
  mutate(soc_major = str_sub(occ_code, 1, 2)) |>
  left_join(soc_major_lookup, by = "soc_major") |>
  mutate(
    focus_group = case_when(
      soc_major == "15"                ~ "Tech (SOC 15)",
      soc_major %in% c("29", "31")     ~ "Healthcare (SOC 29/31)",
      TRUE                             ~ "All other occupations"
    ),
    occ_title_short = occ_title |>
      str_replace(", All Other$", " (other)") |>
      str_trunc(40),
    
    # Missing-value flags (fetch_bls_data.R turned '*', '#', '**' into NA, so we
    # infer the reason from the pattern of what is still present)
    annual_only      = is.na(h_median) & !is.na(a_median),   # teachers, pilots...
    topcoded_p90     = is.na(a_pct90)  & !is.na(a_pct75),    # top earners above BLS ceiling
    topcoded_median  = is.na(a_median) & !is.na(a_pct25),    # e.g., surgeons
    
    # Engineered features (guarded against zero / NA)
    spread_ratio = if_else(a_pct10 > 0, a_pct90 / a_pct10, NA_real_),
    dollar_gap   = a_pct90 - a_pct10,
    pay_skew     = if_else(a_median > 0, (a_mean - a_median) / a_median, NA_real_),
    a_median_real = a_median * (cpi_base / cpi_may2024)      # in cpi_base_lbl dollars
  )

nat_na_counts <- oews_nat_clean |>
  summarise(across(c(tot_emp, h_median, a_median, a_pct10, a_pct90), ~ sum(is.na(.x))))

# Analysis-ready subsets
oews_nat_wages  <- oews_nat_clean |> filter(!is.na(a_median), !is.na(tot_emp))
oews_nat_spread <- oews_nat_clean |> filter(!is.na(spread_ratio))  # drops top-coded p90

# ==============================================================================
# PART C. OEWS METRO AREAS (bls_oews_msa.csv)
# ==============================================================================

msa_emp_floor <- 500   # small-area cutoff for scatter plots / tests / models

oews_msa <- oews_msa |>
  keep_cross_industry() |>
  mutate(o_group = str_to_lower(str_trim(o_group)),
         occ_title = str_squish(occ_title))

# Primary state: use prim_state if BLS provided it, otherwise read it from the
# title (", CA" in "San Jose-Sunnyvale-Santa Clara, CA")
if (!"prim_state" %in% names(oews_msa)) {
  oews_msa <- oews_msa |>
    mutate(prim_state = str_extract(area_title, "(?<=, )[A-Z]{2}"))
}

msa_n_raw         <- nrow(oews_msa)
msa_rows_by_group <- count(oews_msa, o_group)

msa_detailed <- oews_msa |>
  filter(o_group == "detailed") |>
  left_join(select(state_lookup, state_abbr, region),
            by = c("prim_state" = "state_abbr"))

msa_n_territory <- sum(is.na(msa_detailed$region))   # 6 Puerto Rico metros (only territory in our file)

msa_na_counts <- msa_detailed |>
  summarise(across(c(tot_emp, loc_quotient, a_median, a_pct90), ~ sum(is.na(.x))))

nat_medians <- oews_nat_clean |> select(occ_code, a_median_nat = a_median)

oews_msa_clean <- msa_detailed |>
  filter(!is.na(region)) |>                           # 50 states + DC only
  mutate(
    soc_major   = str_sub(occ_code, 1, 2),
    focus_group = case_when(
      soc_major == "15"            ~ "Tech (SOC 15)",
      soc_major %in% c("29", "31") ~ "Healthcare (SOC 29/31)",
      TRUE                         ~ "All other occupations"
    ),
    # "San Jose-Sunnyvale-Santa Clara, CA" -> "San Jose, CA"
    metro_short = paste0(str_remove(area_title, "[-,].*$"), ", ", prim_state),
    occ_title_short = occ_title |> str_replace(", All Other$", " (other)") |> str_trunc(40),
    region = factor(region, levels = c("Northeast", "Midwest", "South", "West")),
    meets_emp_floor = !is.na(tot_emp) & tot_emp >= msa_emp_floor,
    spread_ratio = if_else(a_pct10 > 0, a_pct90 / a_pct10, NA_real_)
  ) |>
  left_join(nat_medians, by = "occ_code", relationship = "many-to-one") |>
  mutate(
    metro_pay_premium = if_else(a_median_nat > 0,
                                100 * (a_median - a_median_nat) / a_median_nat,
                                NA_real_),
    a_median_real = a_median * (cpi_base / cpi_may2024)
  )

# Reliable subset: enough workers, median pay and LQ both reported
oews_msa_reliable <- oews_msa_clean |>
  filter(meets_emp_floor, !is.na(a_median), !is.na(loc_quotient))

msa_n_below_floor <- sum(!oews_msa_clean$meets_emp_floor)
msa_max_lq_small  <- suppressWarnings(max(oews_msa_clean$loc_quotient[!oews_msa_clean$meets_emp_floor], na.rm = TRUE))
msa_max_lq_kept   <- suppressWarnings(max(oews_msa_reliable$loc_quotient, na.rm = TRUE))

# ==============================================================================
# PART D. AUDIT + FEATURE SUMMARY TABLES (shown on Tab 1)
# ==============================================================================
fmt_n <- function(x) comma(x, accuracy = 1)

gap_text <- if (nrow(ts_gap_months) == 0) "none" else
  paste0(format(ts_gap_months$date, "%Y-%m"), " (", ts_gap_months$n_series_missing, " series)",
         collapse = "; ")

audit_summary <- tibble(
  Dataset = c(
    "Time series", "Time series", "Time series", "Time series",
    "OEWS national", "OEWS national", "OEWS national",
    "OEWS metro", "OEWS metro", "OEWS metro"
  ),
  `Issue found` = c(
    paste0(fmt_n(ts_n_raw), " raw rows, ", length(ts_expected_metrics), " series; duplicate months: ", ts_n_dupes),
    paste0("Missing months: ", gap_text, ". Oct 2025 missing for: ",
           if (length(ts_missing_oct2025) == 0) "none" else paste(ts_missing_oct2025, collapse = ", ")),
    "lag(value, 12) silently misaligns if a missing month is dropped before computing YoY",
    "Mixed units: dollars, %, CPI index points, thousands",
    paste0("SOC levels stacked (", paste0(nat_rows_by_group$o_group, "=", nat_rows_by_group$n, collapse = ", "),
           "); summing all rows = ", fmt_n(nat_emp_all_levels), " workers"),
    paste0("Detailed jobs with NA hourly median: ", nat_na_counts$h_median,
           "; NA a_pct90: ", nat_na_counts$a_pct90, "; NA a_median: ", nat_na_counts$a_median),
    "OEWS wages are May 2024 dollars; time series runs to 2025",
    paste0(fmt_n(msa_n_raw), " raw rows; levels: ",
           paste0(msa_rows_by_group$o_group, "=", msa_rows_by_group$n, collapse = ", "),
           "; ", fmt_n(msa_n_territory), " detailed rows in territories"),
    paste0("Detailed rows missing tot_emp: ", fmt_n(msa_na_counts$tot_emp),
           "; missing loc_quotient: ", fmt_n(msa_na_counts$loc_quotient),
           "; missing a_median: ", fmt_n(msa_na_counts$a_median)),
    paste0(fmt_n(msa_n_below_floor), " rows under ", msa_emp_floor,
           " workers; max LQ among them = ", round(msa_max_lq_small, 1))
  ),
  `How we handled it` = c(
    "Kept one row per series-month with distinct()",
    "Made every month explicit with complete(); kept NAs (no invented CPI); Real_Wage is NA that month; flagged is_gap_month for chart annotations",
    "Sorted by date and computed YoY/MoM BEFORE filtering NAs, so Nov 2025 still compares to Nov 2024",
    "Index = 100 helper (index_window), YoY %, and a unit lookup for faceted free_y charts",
    paste0("Filtered to o_group == 'detailed' -> ", fmt_n(nat_emp_detailed),
           " workers (official all-occupations total: ", fmt_n(nat_emp_total_row), ")"),
    "Use annual columns everywhere; flag annual_only / topcoded_p90 / topcoded_median; drop NAs only per chart (spread_ratio excludes top-coded jobs)",
    paste0("Restated pay in ", cpi_base_lbl, " dollars using CPI (May 2024 base)"),
    "Kept 'detailed' only; joined state_lookup on prim_state; dropped 6 Puerto Rico metros",
    "Kept rows in oews_msa_clean but built oews_msa_reliable with NAs removed for scatter/test/lm",
    paste0("Employment floor tot_emp >= ", msa_emp_floor, " in oews_msa_reliable (max LQ kept = ",
           round(msa_max_lq_kept, 1), ")")
  ),
  `Rows after cleaning` = c(
    paste0(fmt_n(nrow(ts_long)), " (", fmt_n(ts_n_inserted), " months inserted)"),
    paste0(fmt_n(nrow(ts_wide)), " months wide"),
    paste0(fmt_n(nrow(ts_model_ready)), " complete months"),
    "-",
    paste0(fmt_n(nrow(oews_nat_clean)), " detailed jobs"),
    paste0(fmt_n(nrow(oews_nat_wages)), " with pay; ", fmt_n(nrow(oews_nat_spread)), " with spread"),
    "-",
    paste0(fmt_n(nrow(oews_msa_clean)), " metro-job rows"),
    paste0(fmt_n(nrow(oews_msa_reliable)), " reliable rows"),
    paste0(fmt_n(n_distinct(oews_msa_reliable$area)), " metros")
  )
)

features_summary <- tibble(
  Feature = c("Real_Wage", "wage_yoy_pct / cpi_yoy_pct", "wage_minus_inflation",
              "quits_to_layoffs", "openings_per_hire", "era",
              "spread_ratio", "pay_skew", "a_median_real", "Metro Pay Premium (%)"),
  Dataset = c(rep("Time series", 6), "OEWS national + metro", "OEWS national",
              "OEWS + CPI", "OEWS metro + national"),
  Formula = c(
    paste0("Avg hourly earnings x (CPI ", cpi_base_lbl, " / CPI that month)"),
    "100 x (value / value 12 months earlier - 1)",
    "wage_yoy_pct - cpi_yoy_pct",
    "Quits / Layoffs & discharges",
    "Job openings / Hires",
    "2015-19, 2020, 2021-23, 2024-25",
    "a_pct90 / a_pct10",
    "(a_mean - a_median) / a_median",
    paste0("a_median x (CPI ", cpi_base_lbl, " / CPI May 2024)"),
    "100 x (metro median - U.S. median) / U.S. median"
  ),
  Meaning = c(
    "What an hour of pay can actually buy, in constant dollars",
    "12-month growth of paychecks and of prices",
    "Positive = paychecks beat inflation over the past year",
    "Worker bargaining power; > 1 means more quitting than firing",
    "How tight hiring is; higher = harder to fill jobs",
    "Groups months into economic periods for comparisons",
    "How many times more the top 10% earn than the bottom 10%",
    "How far top earners pull the average above the typical worker",
    "OEWS 2024 pay restated in the same dollars as Real_Wage",
    "How much more (or less) a metro pays for the same job"
  )
)

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
#filter_choices <- c("TODO: Load your data in STEP 1")
# ==============================================================================
# PART E. TASK 3: "TYPICAL METRO" vs. "TYPICAL WORKER" (OEWS metro + national)
# ==============================================================================
# Idea: one number per metro (average pay of all Tech or all Healthcare workers
# there), then summarise the metros two ways:
#   - UNWEIGHTED MEDIAN  = the typical METRO (every metro counts once)
#   - EMPLOYMENT-WEIGHTED AVERAGE = the typical WORKER (big metros count more)
# A big gap means high pay is concentrated in a few large metros.
#
# Uses a_mean (average annual pay), not a_median, because averages can be
# combined correctly with employment weights; medians cannot.
# Reuses oews_msa_clean / oews_nat_clean from Parts B and C (already restricted
# to o_group == "detailed", so no SOC double-counting).

task3_groups <- c("Tech (SOC 15)", "Healthcare (SOC 29/31)")

# E1. Metro x group table. Occupations with suppressed pay (NA a_mean) or no
#     employment count are dropped BEFORE summing, so employment and payroll
#     always cover the same jobs.
metro_group <- oews_msa_clean |>
  filter(focus_group %in% task3_groups, !is.na(a_mean), !is.na(tot_emp), tot_emp > 0) |>
  group_by(area, metro_short, region, focus_group) |>
  summarise(group_emp     = sum(tot_emp),
            group_payroll = sum(tot_emp * a_mean),         # annual $ paid to the group
            n_occ         = n(),
            .groups = "drop") |>
  mutate(group_mean_wage = group_payroll / group_emp)      # that metro's average pay

# E2. Official national benchmark for the SAME occupations, built the same way
nat_group <- oews_nat_clean |>
  filter(focus_group %in% task3_groups, !is.na(a_mean), !is.na(tot_emp), tot_emp > 0) |>
  group_by(focus_group) |>
  summarise(nat_emp  = sum(tot_emp),
            nat_wage = sum(tot_emp * a_mean) / sum(tot_emp),
            .groups = "drop")

# E3. Task 3 engine: typical metro vs. typical worker
task3_summary <- function(df) {
  df |>
    group_by(focus_group) |>
    summarise(
      metros            = n(),
      workers           = sum(group_emp),
      unweighted_median = median(group_mean_wage),
      unweighted_mean   = mean(group_mean_wage),
      weighted_avg      = sum(group_payroll) / sum(group_emp),
      .groups = "drop"
    ) |>
    mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1)) |>
    arrange(desc(gap_pct))
}

focus_colors <- c("Tech (SOC 15)" = "#0072B2", "Healthcare (SOC 29/31)" = "#009E73")

task3_plot <- function(df, selected, min_emp) {
  s <- task3_summary(df)
  stats_long <- s |>
    transmute(focus_group,
              `Typical metro (median)`            = unweighted_median,
              `Typical worker (weighted avg)`     = weighted_avg) |>
    pivot_longer(-focus_group, names_to = "stat", values_to = "wage")

  ggplot(df, aes(x = focus_group, y = group_mean_wage)) +
    geom_violin(aes(fill = focus_group, alpha = focus_group == selected),
                color = NA, scale = "width") +
    geom_boxplot(width = 0.12, outlier.shape = NA, fill = "white", color = "grey25") +
    geom_point(data = stats_long, aes(y = wage, color = stat, shape = stat),
               size = 4.2, stroke = 1.2) +
    scale_y_continuous(labels = label_dollar(accuracy = 1)) +
    scale_x_discrete(labels = function(x) str_wrap(x, 16)) +
    scale_fill_manual(values = focus_colors, guide = "none") +
    scale_alpha_manual(values = c(`TRUE` = 0.85, `FALSE` = 0.35), guide = "none") +
    scale_color_manual(values = c("Typical metro (median)"        = "#111827",
                                  "Typical worker (weighted avg)" = "#E11D48"), name = NULL) +
    scale_shape_manual(values = c("Typical metro (median)"        = 16,
                                  "Typical worker (weighted avg)" = 18), name = NULL) +
    labs(title    = "Typical metro vs. typical worker: average annual pay",
         subtitle = sprintf("Violin = metros with >= %s workers in the group; box = quartiles",
                            comma(min_emp)),
         x = NULL, y = "Average annual pay (US$, May 2024)",
         caption = "Source: BLS, OEWS May 2024 (metro areas).") +
    theme_bls()
}

# E4. Verification against the OFFICIAL national OEWS figures (bls_oews_national.csv)
#     Always uses ALL cleaned metros (no employment floor), because a national
#     comparison should include every metro we have.
task3_check <- function(df_full) {
  task3_summary(df_full) |>
    left_join(nat_group, by = "focus_group") |>
    arrange(focus_group) |>
    transmute(
      `Occupation group`            = focus_group,
      `Metros`                      = comma(metros),
      `Workers: metro sum`          = comma(workers),
      `Workers: U.S. national`      = comma(nat_emp),
      `Share of U.S. workers in our metros` = percent(workers / nat_emp, accuracy = 0.1),
      `Avg pay: metro weighted`     = dollar(weighted_avg, accuracy = 1),
      `Avg pay: U.S. national`      = dollar(nat_wage, accuracy = 1),
      `Pay difference`              = sprintf("%+.1f%%", 100 * (weighted_avg / nat_wage - 1))
    )
}

# ==============================================================================
# PART F. HELPERS FOR THE TAB 2 CHARTS (Charts 2-6) AND TAB 1 KPIs
# ==============================================================================
real_factor <- cpi_base / cpi_may2024     # May-2024 OEWS dollars -> latest-CPI dollars

era_colors_all <- c("2015-2019 Pre-pandemic"    = "#0072B2",
                    "2020 Pandemic shock"       = "#7F7F7F",
                    "2021-2023 Inflation surge" = "#D55E00",
                    "2024-2025 Cooling"         = "#009E73")

# Chart 2: series that can be indexed to 100 (label = column name in ts_long$metric)
idx_metrics <- c("Avg hourly earnings" = "Avg_Hourly_Earnings_Private",
                 "CPI: All items"      = "CPI_All_Items",
                 "CPI: Shelter"        = "CPI_Shelter",
                 "CPI: Food"           = "CPI_Food",
                 "CPI: Energy"         = "CPI_Energy")
idx_colors <- c(Avg_Hourly_Earnings_Private = "#111827", CPI_All_Items = "#6B7280",
                CPI_Shelter = "#0072B2", CPI_Food = "#009E73", CPI_Energy = "#D55E00")

# Chart 3: turnover panels (name = column in ts_wide, value = panel title)
turnover_labels <- c(JOLTS_Hires_k = "Hires (thousands)",
                     JOLTS_Quits_k = "Quits (thousands)",
                     JOLTS_Layoffs_Discharges_k = "Layoffs (thousands)",
                     quits_to_layoffs = "Quits-to-layoffs ratio")

# RQ2: when did worker bargaining power peak, and what was it in each era?
q2l_peak <- ts_wide |> filter(!is.na(quits_to_layoffs)) |> slice_max(quits_to_layoffs, n = 1, with_ties = FALSE)

q2l_by_era <- ts_wide |> filter(!is.na(quits_to_layoffs)) |>
  group_by(era) |> summarise(avg_ratio = mean(quits_to_layoffs), .groups = "drop")

q2l_feb2020  <- ts_wide$quits_to_layoffs[ts_wide$date == as.Date("2020-02-01")]

q2l_low2020  <- ts_wide |> filter(year == 2020, !is.na(quits_to_layoffs)) |>
  slice_min(quits_to_layoffs, n = 1, with_ties = FALSE)

ahe_peak2020 <- ts_wide |> filter(year == 2020, !is.na(wage_yoy_pct)) |>
  slice_max(wage_yoy_pct, n = 1, with_ties = FALSE)

ahe_yoy_2019 <- mean(ts_wide$wage_yoy_pct[ts_wide$year == 2019], na.rm = TRUE)

# RQ4: typical (median) occupation, Tech vs. Healthcare, in latest-CPI dollars
rq4_summary <- oews_nat_clean |>
  filter(focus_group %in% task3_groups, !is.na(a_median)) |>
  group_by(focus_group) |>
  summarise(occupations    = n(),
            median_pay     = median(a_median_real, na.rm = TRUE),
            median_gap     = median(dollar_gap * real_factor, na.rm = TRUE),   # p90 - p10
            median_spread  = median(spread_ratio, na.rm = TRUE),
            .groups = "drop")

# Chart 5 data: biggest occupations in one group, with 10th / median / 90th pay
dumbbell_data <- function(group, top_n, real = TRUE) {
  f <- if (real) real_factor else 1
  oews_nat_spread |>
    filter(focus_group == group, !is.na(a_median), !is.na(tot_emp)) |>
    slice_max(tot_emp, n = top_n, with_ties = FALSE) |>
    mutate(p10 = a_pct10 * f, med = a_median * f, p90 = a_pct90 * f,
           occ = fct_reorder(make.unique(occ_title_short), med))
}

# Local helpers (so these charts do not depend on anyone else's variables)
rw_period <- ts_wide |>
  filter(year %in% c(2015:2019, 2021:2025), !is.na(Real_Wage)) |>
  mutate(period = if_else(year <= 2019, "pre", "post"))
rw_diff <- mean(rw_period$Real_Wage[rw_period$period == "post"]) -
  mean(rw_period$Real_Wage[rw_period$period == "pre"])     # $/hr, 2021-25 minus 2015-19
p_txt <- function(p) if (p < 0.001) "< 0.001" else paste("=", sprintf("%.3f", p))

region_colors <- c(Northeast = "#0072B2", Midwest = "#009E73", South = "#E69F00", West = "#CC79A7")
# Chart 7: calendar heatmap (Year x Month). Each choice = one column of heat_df
heat_metrics <- c("CPI: month-over-month change (%)" = "cpi_mom_pct",
                  "Unemployment rate (%)"            = "Unemployment_Rate_Pct",
                  "Quits-to-layoffs ratio"           = "quits_to_layoffs")

heat_df <- ts_wide |>
  select(date, year, month_lbl, Unemployment_Rate_Pct, quits_to_layoffs) |>
  left_join(ts_long |> filter(metric == "CPI_All_Items") |> select(date, cpi_mom_pct = mom_pct),
            by = "date")

filter_choices <- task3_groups      # dropdown choices for the sidebar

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

# Research Question 1: Was average Real_Wage higher in 2021-2025 than in 2015-2019?
# Test: Welch two-sample t-test (t.test() default; does not assume equal variances)
#   H0: mean Real_Wage(2015-2019) =  mean Real_Wage(2021-2025)
#   H1: mean Real_Wage(2015-2019) != mean Real_Wage(2021-2025)   (two-sided)
# - 2020 is left out on purpose: it belongs to neither period, and COVID layoffs
#   of low-wage workers temporarily pushed AVERAGE pay up (a composition effect).
# - Oct 2025 has no CPI, so Real_Wage is NA that month and it drops out here.
# - We use ts_wide (not ts_model_ready) so the 2015 months are not lost.

fmt_p <- function(p) if (is.na(p)) "NA" else if (p < 0.001) "< 0.001" else sprintf("%.3f", p)

ttest_df <- ts_wide |>
  filter(year %in% c(2015:2019, 2021:2025), !is.na(Real_Wage)) |> #filters out 2020
  mutate(period = if_else(year <= 2019, "2015-2019", "2021-2025") |>
           factor(levels = c("2015-2019", "2021-2025")))

wage_ttest  <- t.test(Real_Wage ~ period, data = ttest_df)
wage_wilcox <- wilcox.test(Real_Wage ~ period, data = ttest_df)  # non-parametric check

ttest_groups <- ttest_df |>
  group_by(period) |>
  summarise(n = n(), mean_rw = mean(Real_Wage), sd_rw = sd(Real_Wage), .groups = "drop")

n_pre     <- ttest_groups$n[1];       n_post    <- ttest_groups$n[2]
mean_pre  <- ttest_groups$mean_rw[1]; mean_post <- ttest_groups$mean_rw[2]
diff_post_pre <- mean_post - mean_pre
# t.test() reports (group 1 - group 2) = (pre - post), so flip the CI to (post - pre)
ci_post_pre <- -rev(wage_ttest$conf.int)

ttest_p        <- wage_ttest$p.value
ttest_decision <- if (ttest_p < 0.05) "Reject H0" else "Fail to reject H0"

ttest_conclusion <- if (ttest_p < 0.05) {
  sprintf("After adjusting for inflation into %s dollars, average hourly pay was $%.2f/hr %s in 2021-2025 than in 2015-2019 ($%.2f vs. $%.2f). A gap this large is very unlikely to be random chance (p %s), so we reject H0.",
          cpi_base_lbl, abs(diff_post_pre), if (diff_post_pre > 0) "higher" else "lower",
          mean_post, mean_pre, if (ttest_p < 0.001) "< 0.001" else paste("=", fmt_p(ttest_p)))
} else {
  sprintf("After adjusting for inflation into %s dollars, average hourly pay differed by only $%.2f/hr between 2021-2025 and 2015-2019 ($%.2f vs. $%.2f). That gap could plausibly be random variation (p = %s), so we fail to reject H0.",
          cpi_base_lbl, abs(diff_post_pre), mean_post, mean_pre, fmt_p(ttest_p))
}

ttest_table <- tibble(
  Item = c("Test", "Outcome variable", "Groups compared", "Sample size",
           "Group means", "Difference (2021-25 minus 2015-19), 95% CI",
           "t-statistic for (2015-19 minus 2021-25), Welch df", "p-value", "Decision at alpha = 0.05",
           "Robustness check (Wilcoxon rank-sum)"),
  Result = c(
    "Welch two-sample t-test: t.test(Real_Wage ~ period)",
    paste0("Real_Wage = avg. private hourly earnings in ", cpi_base_lbl, " dollars"),
    "Monthly values, 2015-2019 vs. 2021-2025 (2020 excluded)",
    sprintf("N = %d months (%d pre, %d post)", n_pre + n_post, n_pre, n_post),
    sprintf("$%.2f (2015-19) vs. $%.2f (2021-25)", mean_pre, mean_post),
    sprintf("%+.2f $/hr [%.2f, %.2f]", diff_post_pre, ci_post_pre[1], ci_post_pre[2]),
    sprintf("t = %.2f (df = %.1f)", wage_ttest$statistic, wage_ttest$parameter),
    fmt_p(ttest_p),
    ttest_decision,
    paste0("p ", if (wage_wilcox$p.value < 0.001) "< 0.001" else paste("=", fmt_p(wage_wilcox$p.value)),
           if ((wage_wilcox$p.value < 0.05) == (ttest_p < 0.05)) " (same decision)" else " (different decision - discuss!)")
  )
)

# --- END STEP 2 --------------------------------------------------------------

# ==============================================================================
# STEP 2B: PREPARE DATA FOR THE lm() MODEL (Task 5B)
# ==============================================================================
# Research Question 2: Did more quitting go along with faster wage growth?
# Model: Wage_Growth_Pct ~ Quits_to_Layoffs + Period
#   - Wage_Growth_Pct  = year-over-year % change in average hourly earnings
#   - Quits_to_Layoffs = JOLTS quits / layoffs (worker bargaining power)
#   - Period           = "Before 2020" (2015-2019) or "After 2020" (2021-2025),
#                        a dummy that lets the line shift after the pandemic
# Only the DATA is prepared up here (the UI inputs need its ranges). The model
# itself is fit LAST, inside server() in STEP 7.
# - 2020 is excluded: COVID layoffs of low-wage workers pushed AVERAGE pay up
#   (a composition effect), so 2020 wage growth does not reflect normal raises.
# - 2015 has no year-earlier value, so it has no wage growth and drops out.
# - Months with any missing value are dropped so N is honest and visible.

lm_df <- ts_wide |>
  #drops 2020 and any month with a missing value
  filter(year != 2020, !is.na(wage_yoy_pct), !is.na(quits_to_layoffs)) |>
  transmute(
    date,
    #predictor 1
    Period = factor(if_else(year <= 2019, "Before 2020", "After 2020"),
                    levels = c("Before 2020", "After 2020")),
    #target
    Wage_Growth_Pct  = wage_yoy_pct,
    #predictor 2
    Quits_to_Layoffs = quits_to_layoffs
  )

lm_n_2020_dropped <- sum(ts_wide$year == 2020)
lm_n_na_dropped   <- sum(ts_wide$year != 2020) - nrow(lm_df)

# Slider range comes from the real data so users stay inside what we observed
ratio_rng <- c(floor(min(lm_df$Quits_to_Layoffs) * 10) / 10,
               ceiling(max(lm_df$Quits_to_Layoffs) * 10) / 10)

# Observed ratio range within each period (used to warn about extrapolation)
ratio_rng_by_period <- lm_df |>
  group_by(Period) |>
  summarise(lo = min(Quits_to_Layoffs), hi = max(Quits_to_Layoffs), .groups = "drop")

# Benchmark = the most recent month in the model data
lm_latest <- lm_df |> slice_max(date, n = 1)

period_colors <- c("Before 2020" = "#0072B2", "After 2020" = "#D55E00")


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
        selectInput("selected_industry", "Occupation group (Task 3, Charts 5-6)", choices = filter_choices),
                sliderInput("date_rng", "Time window (Charts 2-3)",
                            min = min(ts_wide$date), max = max(ts_wide$date),
                            value = c(min(ts_wide$date), max(ts_wide$date)), timeFormat = "%b %Y"),
                checkboxGroupInput("idx_series", "Series to index (Chart 2)",
                                  choices = idx_metrics, selected = unname(idx_metrics)),
                checkboxGroupInput("eras", "Eras shown (Chart 4)",
                                  choices = levels(ts_wide$era), selected = levels(ts_wide$era)[-2]),
                sliderInput("top_n", "Occupations shown (Chart 5)", min = 5, max = 20, value = 12, step = 1),
                checkboxInput("real_dollars", paste0("Chart 5 pay in ", cpi_base_lbl, " dollars"), value = TRUE),
                checkboxGroupInput("regions", "Regions (Chart 6)",
                                  choices = levels(oews_msa_clean$region), selected = c("Northeast", "Midwest")),
        selectInput("heat_metric", "Heatmap series (Chart 7)", choices = heat_metrics),
        sliderInput("min_emp", "Minimum workers (Task 3 per metro-group, Chart 6 per metro-job)", min = 0, max = 5000, value = 500, step = 100)      
        )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Top: A t-test of whether inflation-adjusted pay was higher in 2021-2025 than in 2015-2019. Below: An lm() model of yearly wage growth from the quits-to-layoffs ratio and a before/after-2020 period. Move the slider or flip the period to get a live prediction.",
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
            h3("Where Work Pays: Wages, Inflation, Job Turnover & Geography (2015-2025)",
               style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Focus: "),
              "Wages, inflation & job turnover, plus career earnings across metro areas. Did paychecks keep up with prices, how did quitting relate to wage growth, and how does pay for Tech and Healthcare jobs differ across careers and regions?",
              style = "color: #4a5568;"),
            p(tags$b("Datasets (U.S. Bureau of Labor Statistics): "),
              tags$code("bls_timeseries.csv"), " (monthly CPI, CES earnings, unemployment, JOLTS, 2015-2025), ",
              tags$code("bls_oews_national.csv"), " and ", tags$code("bls_oews_msa.csv"),
              " (May 2024 occupational wages for the U.S. and for each metro area).",
              style = "color: #4a5568;"),
            tags$b("Research questions:"),
            tags$ol(
              tags$li("Did hourly earnings keep pace with inflation (overall, shelter, food, energy) from 2015 to 2025, and was the average real wage higher in 2021-2025 than in 2015-2019?",
                      tags$em(" (Chart 2; t-test on Tab 3)"),
                      tags$br(),
                      tags$small("2020 is left out of the t-test on purpose. Pandemic layoffs fell mostly on low-wage workers, which pushed the AVERAGE hourly wage up for a few months even though few people got raises. 2020 belongs to neither period, so including it would distort the comparison. It still appears in Chart 2.",
                                 style = "color: #64748b;")),
              tags$li("Did the quits-to-layoffs ratio peak during the 2021-2023 inflation surge, and did more quitting go along with faster wage growth?",
                      tags$em(" (Charts 3-4; lm() model on Tab 3)"),
                      tags$br(),
                      tags$small(sprintf("2020 is also left out of the lm() model. That year, wage growth reflected who lost their jobs rather than normal raises, and the quits-to-layoffs ratio fell from %.1f in Feb 2020 to %.1f in %s when mass layoffs hit. 2020 still appears in Chart 3 and can be switched on in Chart 4.",
                                         q2l_feb2020, q2l_low2020$quits_to_layoffs, format(q2l_low2020$date, "%b %Y")),
                                 style = "color: #64748b;")),
              tags$li("In today's dollars, how do Tech and Healthcare jobs compare on median pay and on the gap between entry-level and senior pay?",
                      tags$em(" (Chart 5; Task 3 on Tab 2)")),
              tags$li("Do Northeast metros pay a bigger premium over the U.S. median than Midwest metros for the same Tech and Healthcare jobs?",
                      tags$em(" (Chart 6)"))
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
            p("All cleaning runs once at app start-up (top of app.R). Key decisions: ",
              tags$b("(1) Missing October 2025: "), "no CPI or unemployment data were collected during the 2025 lapse in appropriations. We keep those months as NA (no invented values), compute year-over-year changes before dropping NAs so later months still compare to the right year, and leave a visible gap in charts. ",
              tags$b("(2) OEWS double-counting: "), "OEWS stacks total, major and detailed job levels in one file, so we keep only 'detailed' occupations. ",
              tags$b("(3) Suppressed and top-coded pay: "), "BLS '*' and '#' markers become NA; we use annual pay columns and drop NAs only where a chart needs them. ",
              tags$b("(4) Small-area noise and territories: "), "metro comparisons use a 500-worker floor, and 6 Puerto Rico metros were dropped. ",
              "We do not use QCEW, so county FIPS filtering does not apply.",
              style = "color: #4a5568;"),
            tableOutput("audit_table")
          )
        ),
        fluidRow(
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 12,
            p("New variables built from the raw BLS columns and used in the charts, test and model:",
              style = "color: #4a5568;"),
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
        
        #Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): Violin + Boxplot, Typical Metro vs. Typical Worker",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            uiOutput("chart1_insight")
          ),
          box(
            title = "Task 3 Summary Table (Typical Metro vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table"),
            p(tags$b("Why we use averages (means) for the employment-weighted figures: "),
              "BLS publishes each metro-job's average annual pay (a_mean). Multiplying it by employment gives that job's total payroll. Payrolls and worker counts can be added up across jobs and metros, so total payroll divided by total workers is an exact average for the combined group. Medians cannot be combined this way: weighting the medians of separate jobs does not give the median of all their workers, and BLS does not publish the worker-level data that would be needed. So each metro's value in the violin is that metro's employment-weighted average pay, and the typical-worker figure is the employment-weighted average across all metros.",
              style = "margin-top: 8px; color: #4a5568; font-size: 13px;")
          )
        ),
        
        # Task 3 verification against the official U.S. figures
        fluidRow(
          box(
            title = "Task 3 Verification: Our Metro Totals vs. the Official U.S. Figures",
            status = "warning", solidHeader = TRUE, width = 12,
            tableOutput("task3_check_table"),
            p(tags$b("Why the numbers differ: "),
              "The official U.S. row in bls_oews_national.csv covers every worker in the country, including rural (non-metro) areas. Our file only has metropolitan areas, so our worker counts land below the national total. BLS also hides pay for some metro-job combinations, which are dropped here. This check always uses every cleaned metro and ignores the sidebar slider.",
              style = "margin-top: 8px; color: #4a5568; font-size: 13px;")
          )
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Indexed Line - Paychecks vs. Prices",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 420),
            uiOutput("chart2_insight")
          ),
          box(
            title = "Chart 3: Small Multiples - Hires, Quits, Layoffs & Quits-to-Layoffs",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            uiOutput("chart3_insight")
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Scatter - Quitting vs. Wage Growth",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            uiOutput("chart4_insight")
          ),
          box(
            title = "Chart 5: Dumbbell - Entry-Level vs. Senior Pay",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            uiOutput("chart5_insight")
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Strip Plot - Metro Pay Premium by Region",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            uiOutput("chart6_insight")
          )
        ),
        
        # Chart 7
        fluidRow(
          box(
            title = "Chart 7: Calendar Heatmap - Shocks Month by Month",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_7", height = 380),
            uiOutput("chart7_insight")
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
            title = "Task 5A: Statistical Hypothesis Test (Welch two-sample t-test)",
            status = "warning", solidHeader = TRUE, width = 12,
            uiOutput("hypothesis_text"),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            uiOutput("model_card")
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
            # One input per predictor in the lm() formula (Quits_to_Layoffs + Period).
            # Defaults = the most recent month; slider range = what was actually observed.
            sliderInput("pred_ratio", "Quits-to-layoffs ratio (quits per layoff)",
                        min = ratio_rng[1], max = ratio_rng[2],
                        value = round(lm_latest$Quits_to_Layoffs, 1), step = 0.1),
            radioButtons("pred_period", "Period",
                         choices = levels(lm_df$Period),
                         selected = as.character(lm_latest$Period), inline = TRUE),
            p(sprintf("Inputs start at %s, the latest month in the model data. Keep the ratio fixed and flip the period to see the post-2020 shift.",
                      format(lm_latest$date, "%b %Y")),
              style = "font-size: 12px; color: #64748b;")
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            uiOutput("pred_insight"),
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
            uiOutput("lm_trend_text")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            uiOutput("lm_resid_text")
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
    valueBox(sprintf("%d months", nrow(ts_wide)),
             sprintf("Time series: %s to %s, %d BLS series",
                     format(min(ts_wide$date), "%b %Y"), format(max(ts_wide$date), "%b %Y"),
                     length(ts_expected_metrics)),
             color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(oews_nat_clean)),
             "Detailed occupations (OEWS national, May 2024)",
             color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(comma(n_distinct(oews_msa_clean$area)),
             "Metro areas (50 states + DC, OEWS May 2024)",
             color = "purple", width = NULL)
  })
  
  # Both tables are built once at the top of app.R (PART D)
  output$audit_table <- renderTable({
    audit_summary
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    features_summary
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # filtered_data <- reactive({ ... })
  # Task 3: metros that pass the sidebar employment floor
  filtered_data <- reactive({
    req(input$selected_industry, !is.null(input$min_emp))
    metro_group |> filter(group_emp >= input$min_emp)
  })
  
  task3_stats <- reactive({ task3_summary(filtered_data()) })
  
  selected_stats <- reactive({
    s <- task3_stats() |> filter(focus_group == input$selected_industry)
    req(nrow(s) == 1)   # a very high floor can remove every metro for a group
    s
  })
  
  # Charts 2-3: months inside the sidebar time window
  ts_window <- reactive({
    req(input$date_rng)
    ts_wide |> filter(date >= input$date_rng[1], date <= input$date_rng[2])
  })
  
  # Chart 6: metro-job rows for the chosen group, floor and regions
  premium_data <- reactive({
    req(input$selected_industry, input$regions, !is.null(input$min_emp))
    oews_msa_clean |>
      filter(focus_group == input$selected_industry, !is.na(tot_emp), tot_emp >= input$min_emp,
             !is.na(metro_pay_premium), region %in% input$regions) |>
      mutate(region = droplevels(region))
  })
  
  output$kpi_total_emp <- renderValueBox({
    # TODO: Compute a dynamic summary KPI from your reactive filtered dataset
    s <- selected_stats()
    valueBox(comma(s$workers),
             sprintf("Workers in %s (%s metros)", input$selected_industry, comma(s$metros)),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    # TODO (Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
    valueBox(dollar(selected_stats()$weighted_avg, accuracy = 1),
             "Typical WORKER: employment-weighted avg pay", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    # TODO (Task 3): Compute your unweighted geographic median here
    valueBox(dollar(selected_stats()$unweighted_median, accuracy = 1),
             "Typical METRO: unweighted median pay", color = "purple", width = NULL)
  })
  
  output$task3_table <- renderTable({
    # TODO (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    task3_stats() |>
      transmute(
        `Occupation group`                  = focus_group,
        Metros                              = comma(metros),
        `Unweighted median (typical metro)` = dollar(unweighted_median, accuracy = 1),
        `Weighted avg (typical worker)`     = dollar(weighted_avg, accuracy = 1),
        `Gap (%)`                           = sprintf("%+.1f%%", gap_pct)
    )
  }, striped = TRUE, width = "100%")
  
  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  # ---- Task 3 verification table + insight text for each chart --------------
  output$task3_check_table <- renderTable({ task3_check(metro_group) }, striped = TRUE, width = "100%")
  
  output$chart1_insight <- renderUI({
    s   <- selected_stats()
    chk <- task3_check(metro_group) |> filter(`Occupation group` == input$selected_industry)
    p(tags$b("Insight: "),
      sprintf("For %s, the typical metro pays about $%s a year, but the employment-weighted average (the typical worker) is $%s, a gap of %+.0f%%. %s Metros with fewer than %s workers in the group are excluded from this chart.",
              input$selected_industry, comma(s$unweighted_median, accuracy = 1),
              comma(s$weighted_avg, accuracy = 1), s$gap_pct,
              if (s$gap_pct > 0) "Pay is concentrated in a few large metros that employ many workers, so the average worker earns more than the middle metro suggests." else "Large metros pay no more than the middle metro here, so pay is spread evenly across places.",
              comma(input$min_emp)),
      local({
        a <- task3_stats() |> arrange(desc(gap_pct))
        if (nrow(a) == 2)
          sprintf(" Across both groups, %s has the larger gap (%+.0f%% vs. %+.0f%% for %s), so its high pay is more concentrated in a few large metros.",
                  a$focus_group[1], a$gap_pct[1], a$gap_pct[2], a$focus_group[2])
        else ""
      }),
      tags$br(), tags$br(),
      tags$b("Check against the official U.S. figures: "),
      sprintf("our metros hold %s of U.S. workers in this group, and their weighted pay is %s versus the national average. The rest work in rural areas or in metros where BLS hides pay.",
              chk$`Share of U.S. workers in our metros`, chk$`Pay difference`),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart2_insight <- renderUI({
    req(input$idx_series, input$date_rng)
    d <- index_window(filter(ts_long, metric %in% input$idx_series), input$date_rng[1], input$date_rng[2]) |>
      filter(!is.na(index_100)) |>
      group_by(metric) |> slice_max(date, n = 1, with_ties = FALSE) |> ungroup() |>
      mutate(label = names(idx_metrics)[match(metric, idx_metrics)]) |>
      arrange(desc(index_100))
    req(nrow(d) > 0)
    p(tags$b("Insight: "),
      sprintf("By %s, relative to %s: %s. %s grew the most and %s the least in this window. Where the black earnings line sits above a price line, paychecks beat that price. Across the full period, average real hourly pay (%s dollars) was $%.2f/hr %s in 2021-2025 than in 2015-2019 (t-test on Tab 3).",
              format(max(d$date), "%b %Y"), format(input$date_rng[1], "%b %Y"),
              paste0(d$label, " ", sprintf("%+.0f%%", d$index_100 - 100), collapse = "; "),
              d$label[1], d$label[nrow(d)], cpi_base_lbl, abs(rw_diff),
              if (rw_diff > 0) "higher" else "lower"),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart3_insight <- renderUI({
    p(tags$b("Insight: "),
      sprintf("The quits-to-layoffs ratio peaked at %.1f in %s, which falls in the %s period. Average ratio by period: %s. A higher ratio means workers felt safe enough to quit rather than being laid off. The shaded band marks 2021-2023.",
              q2l_peak$quits_to_layoffs, format(q2l_peak$date, "%b %Y"), q2l_peak$era,
              paste0(q2l_by_era$era, " = ", sprintf("%.1f", q2l_by_era$avg_ratio), collapse = "; ")),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart4_insight <- renderUI({
    d <- ts_wide |> filter(era %in% input$eras, !is.na(quits_to_layoffs), !is.na(wage_yoy_pct))
    req(nrow(d) >= 5)
    r <- cor(d$quits_to_layoffs, d$wage_yoy_pct)
    p(tags$b("Insight: "),
      sprintf("Across %d months in the selected eras, the correlation between the quits-to-layoffs ratio and yearly wage growth is r = %.2f: months with more quitting %s. Correlation is not cause, and neighbouring months are not independent, so treat this as a pattern rather than proof. Try switching the 2020 era on and off to see how much it moves the line.",
              nrow(d), r,
              if (abs(r) < 0.2) "show little link to wage growth" else if (r > 0) "tend to go with faster wage growth" else "tend to go with slower wage growth"),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart5_insight <- renderUI({
    tech <- filter(rq4_summary, focus_group == "Tech (SOC 15)")
    hc   <- filter(rq4_summary, focus_group == "Healthcare (SOC 29/31)")
    p(tags$b("Insight: "),
      sprintf("Across all detailed occupations, the typical (median) Tech job pays $%s a year versus $%s for Healthcare, in %s dollars. The typical gap between entry-level (10th percentile) and senior (90th percentile) pay is $%s in Tech and $%s in Healthcare, so %s has the steeper pay ladder (90th/10th ratio %.1fx vs. %.1fx). The chart shows the largest jobs in the group you selected; jobs whose top pay BLS caps are left out.",
              comma(tech$median_pay, accuracy = 1), comma(hc$median_pay, accuracy = 1), cpi_base_lbl,
              comma(tech$median_gap, accuracy = 1), comma(hc$median_gap, accuracy = 1),
              if (tech$median_spread > hc$median_spread) "Tech" else "Healthcare",
              tech$median_spread, hc$median_spread),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart6_insight <- renderUI({
    d <- premium_data()
    req(nrow(d) > 0)
    med <- d |> group_by(region) |>
      summarise(m = median(metro_pay_premium), n = n_distinct(area), .groups = "drop")
    ne <- d$metro_pay_premium[d$region == "Northeast"]
    mw <- d$metro_pay_premium[d$region == "Midwest"]
    extra <- if (length(ne) >= 5 && length(mw) >= 5) {
      w <- suppressWarnings(wilcox.test(ne, mw))
      sprintf(" The median Northeast premium is %.1f points %s than the Midwest (Wilcoxon rank-sum p %s, so the difference is %s at alpha = 0.05). Rows are metro-job pairs and are not fully independent, so read the p-value as a rough guide.",
              abs(median(ne) - median(mw)), if (median(ne) > median(mw)) "higher" else "lower",
              p_txt(w$p.value),
              if (w$p.value < 0.05) "statistically significant" else "not statistically significant")
    } else " Select both Northeast and Midwest to compare them directly."
    q     <- quantile(d$metro_pay_premium, c(0.01, 0.99))
    n_out <- sum(d$metro_pay_premium < q[1] | d$metro_pay_premium > q[2])
    p(tags$b("Insight: "),
      sprintf("Each dot is one job in one metro, measured against the U.S. median pay for that same job; the diamond is the median. Median premium by region: %s.%s Premiums are not adjusted for cost of living.",
              paste0(med$region, " ", sprintf("%+.1f%%", med$m), " (", med$n, " metros)", collapse = "; "), extra),
      tags$br(), tags$br(),
      tags$b("Why we zoom to the middle 98%: "),
      sprintf("A few metro-job pairs sit very far from the rest (from %+.0f%% to %+.0f%% here). These are often jobs where the local pay estimate rests on a small survey sample, or jobs with unusual local pay. If we plotted them, the y-axis would stretch so far that the other %s dots would be squeezed into a thin band and the regional differences would be hard to see. So we cut the view at the 1st and 99th percentiles (%+.0f%% to %+.0f%%) using coord_cartesian(). This only crops what you see: the %s dots outside that range are still counted in the medians (diamonds) and in the Wilcoxon test.",
              min(d$metro_pay_premium), max(d$metro_pay_premium), comma(nrow(d) - n_out),
              q[1], q[2], comma(n_out)),
      style = "margin-top: 8px; color: #4a5568;")
  })
  output$chart_1 <- renderPlot({
    task3_plot(filtered_data(), input$selected_industry, input$min_emp)
  }, res = 96)
  output$chart_2 <- renderPlot({
    req(input$idx_series, input$date_rng)
    wage_id <- "Avg_Hourly_Earnings_Private"
    d <- index_window(filter(ts_long, metric %in% input$idx_series), input$date_rng[1], input$date_rng[2]) |>
      mutate(line = if_else(metric == wage_id, "Avg hourly earnings", "Price index (CPI)"))
    req(nrow(d) > 0)
    prices <- filter(d, metric != wage_id)
    wage   <- filter(d, metric == wage_id) |> select(date, index_100, line)
    if (nrow(prices) == 0) {                       # only earnings ticked: one panel
      prices <- mutate(wage, panel = "Avg hourly earnings")
      wage   <- mutate(wage[0, ], panel = character())
    } else {
      prices <- mutate(prices, panel = names(idx_metrics)[match(metric, idx_metrics)])
      wage   <- crossing(wage, panel = unique(prices$panel))   # copy earnings into every panel
    }
    prices <- mutate(prices, panel = factor(panel, levels = names(idx_metrics)))
    wage   <- mutate(wage,   panel = factor(panel, levels = names(idx_metrics)))
    ggplot(prices, aes(x = date, y = index_100, color = line)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
      geom_line(linewidth = 0.9, na.rm = TRUE) +
      geom_line(data = wage, linewidth = 1.1, na.rm = TRUE) +
      facet_wrap(~ panel, ncol = 2, scales = "free_y") +
      scale_color_manual(values = c("Avg hourly earnings" = "#111827", "Price index (CPI)" = "#D55E00"), name = NULL) +
      scale_x_date(breaks = breaks_pretty(n = 4), labels = label_date_short()) +
      labs(title = "Paychecks vs. prices, indexed to 100",
           subtitle = sprintf("Black = earnings, repeated in each panel; %s = 100", format(input$date_rng[1], "%b %Y")),
           x = NULL, y = "Index (window start = 100)",
           caption = "Source: BLS (CES, CPI). Own y-axis per panel; gap = missing Oct 2025.") +
      theme_bls()
  }, res = 96)
  output$chart_3 <- renderPlot({
    d <- ts_window() |>
      select(date, all_of(names(turnover_labels))) |>
      pivot_longer(-date, names_to = "series", values_to = "value") |>
      mutate(series = factor(series, levels = names(turnover_labels), labels = unname(turnover_labels)))
    req(nrow(d) > 0)
    ggplot(d, aes(x = date, y = value)) +
      annotate("rect", xmin = as.Date("2021-01-01"), xmax = as.Date("2023-12-31"),
               ymin = -Inf, ymax = Inf, fill = "#D55E00", alpha = 0.10) +
      geom_line(color = "#0072B2", linewidth = 0.8, na.rm = TRUE) +
      facet_wrap(~ series, scales = "free_y", ncol = 2) +
      scale_y_continuous(labels = label_comma()) +
      labs(title = "Job turnover (JOLTS) over time",
           subtitle = "Own scale per panel; shaded band = 2021-2023",
           x = NULL, y = NULL,
           caption = "Source: BLS (JOLTS). Ratio = quits / layoffs.") +
      theme_bls()
  }, res = 96)
  output$chart_4 <- renderPlot({
    d <- ts_wide |> filter(era %in% input$eras, !is.na(quits_to_layoffs), !is.na(wage_yoy_pct))
    req(nrow(d) >= 5)
    ggplot(d, aes(x = quits_to_layoffs, y = wage_yoy_pct)) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "grey25", linewidth = 0.8) +
      geom_point(aes(color = era), size = 2.2, alpha = 0.8) +
      scale_color_manual(values = era_colors_all, name = NULL) +
      scale_y_continuous(labels = label_percent(scale = 1)) +
      labs(title = "Did more quitting go with faster wage growth?",
           subtitle = "Each dot = one month; line = straight-line fit",
           x = "Quits-to-layoffs ratio (higher = more quitting vs. firing)",
           y = "Hourly earnings growth,\nyear over year (%)",
           caption = "Source: BLS (CES, JOLTS).") +
      theme_bls() + guides(color = guide_legend(nrow = 2))
  }, res = 96)
  output$chart_5 <- renderPlot({
    req(input$selected_industry, input$top_n)
    d <- dumbbell_data(input$selected_industry, input$top_n, isTRUE(input$real_dollars))
    req(nrow(d) > 0)
    lv <- c("10th pct (entry)", "Median", "90th pct (senior)")
    pts <- d |>
      transmute(occ, !!lv[1] := p10, !!lv[2] := med, !!lv[3] := p90) |>
      pivot_longer(-occ, names_to = "level", values_to = "pay") |>
      mutate(level = factor(level, levels = lv))
    ggplot() +
      geom_segment(data = d, aes(x = p10, xend = p90, y = occ, yend = occ),
                   color = "grey70", linewidth = 1.2) +
      geom_point(data = pts, aes(x = pay, y = occ, color = level, shape = level), size = 3) +
      scale_color_manual(values = c("#0072B2", "#111827", "#D55E00"), name = NULL) +
      scale_shape_manual(values = c(16, 18, 15), name = NULL) +
      scale_x_continuous(labels = label_dollar(scale = 1/1000, suffix = "k")) +
      labs(title = paste0("Pay ladder: ", input$selected_industry),
           subtitle = paste0("Largest ", nrow(d), " jobs; ",
                             if (isTRUE(input$real_dollars)) paste0(cpi_base_lbl, " dollars") else "May 2024 dollars"),
           x = "Annual pay", y = NULL,
           caption = "Source: BLS, OEWS May 2024 (national); CPI.") +
      theme_bls() + theme(plot.title.position = "plot", legend.location = "plot", legend.justification = "left")
  }, res = 96)
  output$chart_6 <- renderPlot({
    d <- premium_data()
    req(nrow(d) > 0)
    ggplot(d, aes(x = region, y = metro_pay_premium, color = region)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_jitter(width = 0.22, height = 0, alpha = 0.25, size = 1) +
      stat_summary(fun = median, geom = "point", shape = 18, size = 5, color = "black") +
      scale_color_manual(values = region_colors, guide = "none") +
      scale_y_continuous(labels = label_percent(scale = 1)) +
      coord_cartesian(ylim = quantile(d$metro_pay_premium, c(0.01, 0.99))) +
      labs(title = paste0("Metro pay premium: ", input$selected_industry),
           subtitle = "Dot = one job in one metro; diamond = median",
           x = NULL, y = "Premium over U.S. median (%)",
           caption = "Source: BLS, OEWS May 2024. Middle 98% shown; no cost-of-living adjustment.") +
      theme_bls()
  }, res = 96)
  
  output$chart_7 <- renderPlot({
    req(input$heat_metric)
    col <- input$heat_metric
    lbl <- names(heat_metrics)[heat_metrics == col]
    d <- heat_df |>
      transmute(year = factor(year, levels = rev(sort(unique(year)))),
                month_lbl, value = .data[[col]])
    fill_lab <- if (col == "quits_to_layoffs") label_number(accuracy = 0.1) else label_number(accuracy = 0.1, suffix = "%")
    ggplot(d, aes(x = month_lbl, y = year, fill = value)) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_text(data = filter(d, is.na(value)), label = "n/a", size = 3, color = "grey30") +
      scale_fill_viridis_c(na.value = "grey88", labels = fill_lab, name = NULL) +
      labs(title = paste0("Calendar heatmap: ", lbl),
           subtitle = "Rows = years, columns = months; grey 'n/a' = no data",
           x = NULL, y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics (CPI, CPS, JOLTS). Seasonally adjusted series.") +
      theme_bls() +
      theme(panel.grid = element_blank(), legend.position = "right",
            legend.key.height = unit(1.1, "cm"))
  }, res = 96)
  
  output$chart7_insight <- renderUI({
    req(input$heat_metric)
    col <- input$heat_metric
    lbl <- names(heat_metrics)[heat_metrics == col]
    d   <- heat_df |> transmute(date, value = .data[[col]])
    ok  <- filter(d, !is.na(value))
    hi  <- slice_max(ok, value, n = 1, with_ties = FALSE)
    lo  <- slice_min(ok, value, n = 1, with_ties = FALSE)
    fmt <- function(v) if (col == "quits_to_layoffs") sprintf("%.2f", v) else sprintf("%.2f%%", v)
    miss <- format(d$date[is.na(d$value)], "%b %Y")
    miss_txt <- if (length(miss) == 0) "No months are missing for this series." else
      paste0("Grey 'n/a' cells (", paste(miss, collapse = ", "), ") have no value. BLS did not collect October 2025 data during the 2025 lapse in appropriations",
             if (col == "cpi_mom_pct") ", and a monthly change also needs the month before it, so Jan 2015 and Nov 2025 are blank too" else "",
             ". We leave these cells blank instead of inventing values.")
    p(tags$b("Insight: "),
      sprintf("Each cell is one month. For %s, the highest value was %s in %s and the lowest was %s in %s. These BLS series are seasonally adjusted, so a cell or row that stands out points to a real shock, not a normal calendar pattern. Look for the 2020 pandemic row and the 2021-2023 inflation surge. %s",
              lbl, fmt(hi$value), format(hi$date, "%b %Y"), fmt(lo$value), format(lo$date, "%b %Y"), miss_txt),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  # The test itself was run ONCE at the top of app.R (STEP 2); here we only display it.
  output$hypothesis_text <- renderUI({
    tagList(
      p(tags$b("Research question: "),
        "After adjusting for inflation, did the average private-sector hourly wage buy more in 2021-2025 than in 2015-2019?"),
      tags$ul(
        tags$li(tags$b("H0 (no difference): "),
                "Average real hourly pay was the same in both periods; any gap is just month-to-month noise."),
        tags$li(tags$b("H1 (difference): "),
                "Average real hourly pay was different in 2021-2025 than in 2015-2019 (two-sided test).")
      ),
      p(tags$b("Why 2020 is excluded: "),
        sprintf("In %s, average hourly earnings were %.1f%% higher than a year earlier, compared with about %.1f%% a year in 2019. Few people got raises. Pandemic layoffs fell mostly on low-wage workers, so the workers who were left had higher pay on average. 2020 belongs to neither period, so including it would distort the comparison.",
                format(ahe_peak2020$date, "%b %Y"), ahe_peak2020$wage_yoy_pct, ahe_yoy_2019),
        style = "color: #4a5568;"),
      p(tags$b(paste0("Conclusion (", ttest_decision, "): ")), ttest_conclusion),
      p(tags$b("Caveat: "),
        "Monthly wages are a time series, so neighbouring months are not independent observations. That makes the p-value look smaller than it really is. The size of the gap matters more than the exact p-value.",
        style = "color: #64748b; font-size: 12.5px;")
    )
  })
  
  output$hypothesis_test_table <- renderTable({
    ttest_table
  }, striped = TRUE, width = "100%")
  
  # --- STEP 7 (LAST): Fit lm() Model -----------------------------------------
  # Fit ONCE per session (outside reactive()), so moving a slider never refits it
  
  #last step
  wage_lm <- lm(Wage_Growth_Pct ~ Quits_to_Layoffs + Period, data = lm_df)

  lm_glance <- broom::glance(wage_lm)                 # R2, adj. R2, F, p, RSE, N
  lm_tidy   <- broom::tidy(wage_lm, conf.int = TRUE)  # one row per coefficient
  lm_aug    <- broom::augment(wage_lm, data = lm_df)  # adds .fitted and .resid

  b0 <- coef(wage_lm)[["(Intercept)"]]
  b1 <- coef(wage_lm)[["Quits_to_Layoffs"]]
  b2 <- coef(wage_lm)[["PeriodAfter 2020"]]
  # --- END STEP 7 -------------------------------------------------------------

  # Model specification & rationale card
  output$model_card <- renderUI({
    tagList(
      p(tags$b("Research question: "),
        "Did more quitting (relative to layoffs) go along with faster wage growth, and did that change after 2020?",
        style = "color: #4a5568;"),
      p(tags$b("Target (Y): "), "Wage_Growth_Pct, the year-over-year % change in average private-sector hourly earnings.",
        tags$br(),
        tags$b("Predictors (X): "), "Quits_to_Layoffs (JOLTS quits divided by layoffs and discharges) and Period (Before 2020 vs. After 2020).",
        style = "color: #4a5568;"),
      p(tags$b("Why lm() fits here: "),
        "When workers quit far more often than they are laid off, employers must raise pay to hire and keep people, so wage growth should rise roughly in a straight line with the ratio. The Period dummy lets the whole line shift up or down after the pandemic, while both periods share one slope.",
        style = "color: #4a5568;"),
      p(tags$b("Data used: "),
        sprintf("%d months of bls_timeseries.csv (%s to %s). %d months of 2020 were excluded (COVID composition effect), and %d other month(s) were dropped because they had no year-earlier value (2015) or a missing value.",
                nrow(lm_df), format(min(lm_df$date), "%b %Y"), format(max(lm_df$date), "%b %Y"),
                lm_n_2020_dropped, lm_n_na_dropped),
        style = "color: #4a5568;"),
      p(tags$b("Fitted equation: "),
        tags$code(sprintf("Wage growth %% = %.2f %s %.2f x Quits-to-layoffs %s %.2f x After2020",
                          b0, if (b1 < 0) "-" else "+", abs(b1), if (b2 < 0) "-" else "+", abs(b2))),
        " (After2020 = 1 for 2021-2025, 0 for 2015-2019)")
    )
  })

  # Goodness-of-fit KPI cards
  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f", lm_glance$adj.r.squared),
             sprintf("Adjusted R² (R² = %.3f)", lm_glance$r.squared),
             color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(lm_glance$nobs), "Model sample size (months)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %.1f", lm_glance$statistic),
             sprintf("p %s | RSE = %.2f pts",
                     if (lm_glance$p.value < 0.001) "< 0.001" else paste("=", fmt_p(lm_glance$p.value)),
                     lm_glance$sigma),
             color = "green", width = NULL)
  })

  # Coefficient table with plain-English meaning built from the actual estimates
  output$lm_coef_table <- renderTable({
    sig_note <- function(p) ifelse(p >= 0.05, " Not significant at alpha = 0.05.", "")
    lm_tidy |>
      mutate(
        # case_when() passes whole columns in, so use vectorized ifelse() (not if)
        Meaning = case_when(
          term == "(Intercept)" ~ "Predicted wage growth before 2020 at a quits-to-layoffs ratio of 0. That never happens, so this just anchors the line.",
          term == "Quits_to_Layoffs" ~ paste0(
            sprintf("Holding the period constant, each +1 in the quits-to-layoffs ratio (e.g., 1.5 to 2.5 quits per layoff) is associated with %.2f points %s yearly wage growth.",
                    abs(estimate), ifelse(estimate < 0, "lower", "higher")),
            sig_note(p.value)),
          term == "PeriodAfter 2020" ~ paste0(
            sprintf("At the same quits-to-layoffs ratio, yearly wage growth after 2020 was %.2f points %s than before 2020.",
                    abs(estimate), ifelse(estimate < 0, "lower", "higher")),
            sig_note(p.value))
        ),
        term = recode(term, "(Intercept)" = "Intercept",
                      "Quits_to_Layoffs" = "Quits-to-layoffs ratio",
                      "PeriodAfter 2020" = "After 2020 (vs. before)")
      ) |>
      transmute(
        Term = term,
        Estimate = sprintf("%.3f", estimate),
        `Std. Error` = sprintf("%.3f", std.error),
        `95% CI` = sprintf("[%.3f, %.3f]", conf.low, conf.high),
        `t-statistic` = sprintf("%.2f", statistic),
        `p-value` = vapply(p.value, fmt_p, character(1)),
        `Plain-English Meaning` = Meaning
      )
  }, striped = TRUE, width = "100%")

  # ---- Live prediction (only this part is reactive) ---------------------------
  user_row <- reactive({
    req(input$pred_ratio, input$pred_period)
    tibble(Quits_to_Layoffs = input$pred_ratio,
           Period = factor(input$pred_period, levels = levels(lm_df$Period)))
  })

  pred_ci <- reactive({
    as_tibble(predict(wage_lm, newdata = user_row(), interval = "confidence"))  # fit, lwr, upr
  })
  pred_pi <- reactive({
    as_tibble(predict(wage_lm, newdata = user_row(), interval = "prediction"))  # wider: one single month
  })

  # Benchmark: the real month in the SAME period whose ratio is closest to the input
  nearest_month <- reactive({
    lm_df |>
      filter(Period == user_row()$Period) |>
      mutate(dist = abs(Quits_to_Layoffs - user_row()$Quits_to_Layoffs)) |>
      slice_min(dist, n = 1, with_ties = FALSE)
  })

  # Is the chosen ratio outside what was actually seen in that period?
  outside_range <- reactive({
    r <- ratio_rng_by_period |> filter(Period == user_row()$Period)
    user_row()$Quits_to_Layoffs < r$lo || user_row()$Quits_to_Layoffs > r$hi
  })

  output$pred_table <- renderTable({
    ci <- pred_ci(); pi <- pred_pi(); nm <- nearest_month()
    per <- as.character(user_row()$Period)
    r   <- ratio_rng_by_period |> filter(Period == per)
    tibble(
      Metric = c(
        "Predicted yearly wage growth",
        "95% confidence interval (average month with these values)",
        "95% prediction interval (one single month)",
        sprintf("Benchmark: latest actual (%s)", format(lm_latest$date, "%b %Y")),
        sprintf("Benchmark: average month %s", tolower(per)),
        sprintf("Closest real month (%s)", tolower(per))
      ),
      Value = c(
        sprintf("%.2f%%", ci$fit),
        sprintf("%.2f%% to %.2f%%", ci$lwr, ci$upr),
        sprintf("%.2f%% to %.2f%%", pi$lwr, pi$upr),
        sprintf("%.2f%% (prediction is %+.2f pts)", lm_latest$Wage_Growth_Pct, ci$fit - lm_latest$Wage_Growth_Pct),
        sprintf("%.2f%% (prediction is %+.2f pts)",
                mean(lm_df$Wage_Growth_Pct[lm_df$Period == per]),
                ci$fit - mean(lm_df$Wage_Growth_Pct[lm_df$Period == per])),
        sprintf("%s: ratio %.2f, actual wage growth %.2f%%%s",
                format(nm$date, "%b %Y"), nm$Quits_to_Layoffs, nm$Wage_Growth_Pct,
                if (outside_range()) sprintf(" (your ratio is outside the %.1f-%.1f range seen %s, so treat the prediction with caution)",
                                             r$lo, r$hi, tolower(per)) else "")
      )
    )
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    ci <- pred_ci()
    latest_lbl <- sprintf("Latest actual (%s)", format(lm_latest$date, "%b %Y"))
    ref_lines <- tibble(
      label = factor(c("Your prediction", latest_lbl), levels = c("Your prediction", latest_lbl)),
      x     = c(ci$fit, lm_latest$Wage_Growth_Pct)
    )
    ggplot(lm_df, aes(x = Wage_Growth_Pct)) +
      annotate("rect", xmin = ci$lwr, xmax = ci$upr, ymin = -Inf, ymax = Inf,
               fill = "#D55E00", alpha = 0.18) +
      geom_histogram(aes(fill = Period), binwidth = 0.25, color = "white", boundary = 0) +
      scale_fill_manual(values = c("Before 2020" = "#cbd5e1", "After 2020" = "#64748b"), name = NULL) +      geom_vline(data = ref_lines, aes(xintercept = x, color = label, linetype = label), linewidth = 1) +
      scale_color_manual(values = c("#D55E00", "#0072B2"), name = NULL) +
      scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
      scale_x_continuous(labels = label_percent(scale = 1)) +
      labs(title = "Where your prediction sits among real months",
           subtitle = "Bars = real months (light = 2015-19, dark = 2021-25); orange band = 95% CI",
           x = "Yearly wage growth (%)", y = "Number of months",
           caption = "Source: U.S. Bureau of Labor Statistics (CES, JOLTS). 2020 excluded.") +
      theme_bls()
  }, res = 96)
  
  output$pred_insight <- renderUI({
    ci <- pred_ci(); pi <- pred_pi()
    per <- as.character(user_row()$Period)
    share_below <- mean(lm_df$Wage_Growth_Pct < ci$fit)
    m_pre  <- mean(lm_df$Wage_Growth_Pct[lm_df$Period == "Before 2020"])
    m_post <- mean(lm_df$Wage_Growth_Pct[lm_df$Period == "After 2020"])
    p(tags$b("Insight: "),
      sprintf("With %.1f quits per layoff in the %s period, the model predicts yearly wage growth of %.2f%%, higher than %.0f%% of the %d real months shown as bars. The orange band (95%% confidence interval, %.2f%% to %.2f%%) is where the average month with these inputs should fall. A single month could land anywhere from %.2f%% to %.2f%% (prediction interval), because the model is typically off by about %.2f points. The blue dashed line is the latest real month (%s, %.2f%%), so the distance between the two lines shows how far your scenario is from today. Light bars are months before 2020 (average %.2f%%) and dark bars are months after 2020 (average %.2f%%), a difference of %.2f points. The Period term in the model allows for this shift after accounting for the quits-to-layoffs ratio.%s",
              input$pred_ratio, tolower(per), ci$fit, 100 * share_below, nrow(lm_df),
              ci$lwr, ci$upr, pi$lwr, pi$upr, lm_glance$sigma,
              format(lm_latest$date, "%b %Y"), lm_latest$Wage_Growth_Pct,
              m_pre, m_post, m_post - m_pre,
              if (outside_range()) " Your ratio is outside the range actually seen in this period, so the model is guessing beyond its data. Treat this number with caution." else ""),
      style = "margin-top: 8px; color: #4a5568;")
  })

  # ---- Diagnostics -----------------------------------------------------------
  output$lm_trend_plot <- renderPlot({
    ggplot(lm_df, aes(x = Quits_to_Layoffs, y = Wage_Growth_Pct, color = Period)) +
      geom_point(alpha = 0.75, size = 2) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 0.9) +
      scale_color_manual(values = period_colors, name = NULL) +
      scale_y_continuous(labels = label_percent(scale = 1)) +
      labs(title = "Wage growth vs. quits-to-layoffs ratio",
           subtitle = "Each dot = one month; lines = lm() fit for each period with 95% band",
           x = "Quits-to-layoffs ratio (quits per layoff)", y = "Yearly wage growth (%)",
           caption = "Source: U.S. Bureau of Labor Statistics (CES, JOLTS). 2020 excluded.") +
      theme_bls()
  }, res = 96)

  output$lm_trend_text <- renderUI({
    r_all <- cor(lm_df$Quits_to_Layoffs, lm_df$Wage_Growth_Pct)
    p(tags$b("Insight: "),
      sprintf("Across %d months, the quits-to-layoffs ratio and yearly wage growth have a correlation of r = %.2f: months with more quitting %s. The model keeps one shared slope (%.2f points per +1 in the ratio) and shifts the line %s by %.2f points after 2020; together they explain %.0f%% of the variation in wage growth (R² = %.2f). The two lines on this chart are fitted separately per period, so their slopes can differ from the model's shared slope.",
              nrow(lm_df), r_all,
              if (r_all > 0) "tend to have faster wage growth" else "tend to have slower wage growth",
              b1, if (b2 > 0) "up" else "down", abs(b2),
              100 * lm_glance$r.squared, lm_glance$r.squared),
      style = "margin-top: 8px; color: #4a5568;")
  })

  output$lm_resid_plot <- renderPlot({
    ggplot(lm_aug, aes(x = .fitted, y = .resid)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#475569") +
      geom_point(aes(color = Period), alpha = 0.75, size = 2) +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "grey30", linewidth = 0.7) +
      scale_color_manual(values = period_colors, name = NULL) +
      labs(title = "Residuals vs. fitted values",
           subtitle = "Should scatter evenly around 0; grey curve = leftover pattern",
           x = "Fitted yearly wage growth (%)", y = "Residual (actual - fitted, pts)",
           caption = "Source: U.S. Bureau of Labor Statistics (CES, JOLTS). 2020 excluded.") +
      theme_bls()
  }, res = 96)

  output$lm_resid_text <- renderUI({
    worst     <- lm_aug |> slice_max(abs(.resid), n = 1, with_ties = FALSE)
    resid_ac1 <- cor(head(lm_aug$.resid, -1), tail(lm_aug$.resid, -1))  # month-to-month
    tagList(
      p(tags$b("Diagnostics & Limitations:"), style = "margin: 8px 0 4px 0; color: #4a5568;"),
      tags$ul(
        style = "color: #4a5568; font-size: 13px; padding-left: 18px;",
        tags$li(tags$b("Typical error: "),
                sprintf("predictions are usually off by about %.2f percentage points of wage growth (RSE).", lm_glance$sigma)),
        tags$li(tags$b("Largest miss: "),
                sprintf("%s (actual %.2f%%, fitted %.2f%%, residual %+.2f pts). Wage growth in 2021 is compared with 2020, when average pay was temporarily inflated by job losses among low-wage workers, so early-2021 months can be large misses.",
                        format(worst$date, "%b %Y"), worst$Wage_Growth_Pct, worst$.fitted, worst$.resid)),
        tags$li(tags$b("Linearity: "),
                "if the grey curve bends instead of staying flat, the straight-line relationship misses a pattern (for example, wage growth may react more strongly at very high ratios)."),
        tags$li(tags$b("Independence: "),
                sprintf("residuals one month apart have a correlation of %.2f. Values near 1 mean errors come in runs (normal for monthly data, since each year-over-year value overlaps the previous one by 11 months), so standard errors and p-values are too optimistic.", resid_ac1)),
        tags$li(tags$b("Period dummy: "),
                "it assumes everything shifted at once in January 2021, when the real change was gradual."),
        tags$li(tags$b("Omitted variables: "),
                "inflation, productivity, minimum-wage changes and pandemic policy also affect wage growth; the model shows association, not cause.")
      )
    )
  })
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)