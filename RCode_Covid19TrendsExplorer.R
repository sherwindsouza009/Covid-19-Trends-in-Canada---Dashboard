
# Load Packages     
library(dplyr)
library(readr)
library(tidyr)
library(lubridate)
library(zoo)  
library(shiny)
library(bslib)
library(ggplot2)
library(plotly)
library(scales)

# 1. Load Raw Data      

setwd("C:/Users/sherr/OneDrive/Desktop/Sherry/Guelph/Sem 1/6200/Final Project/datasets covid")

covid_timeseries_raw <- read_csv(
  "covid19-download (1).csv",
  col_types = cols(
    pruid = col_integer(),
    prname = col_character(),
    prnameFR = col_character(),
    date = col_date("%Y-%m-%d"),
    reporting_week = col_integer(),
    reporting_year = col_integer(),
    update = col_double(),
    totalcases = col_double(),
    numtotal_last7 = col_double(),
    ratecases_total = col_double(),
    numdeaths = col_double(),
    numdeaths_last7 = col_double(),
    ratedeaths = col_double(),
    ratecases_last7 = col_double(),
    ratedeaths_last7 = col_double(),
    numtotal_last14 = col_double(),
    numdeaths_last14 = col_double(),
    ratetotal_last14 = col_double(),
    ratedeaths_last14 = col_double(),
    avgcases_last7 = col_double(),
    avgincidence_last7 = col_double(),
    avgdeaths_last7 = col_double(),
    avgratedeaths_last7 = col_double()
  ),
  show_col_types = FALSE
)
covid_demographics_raw <- read_csv("covid19-epiSummary-ageGender.csv",
                                   show_col_types = FALSE)
vaccination_raw        <- read_csv("vaccination-coverage-map.csv",
                                   show_col_types = FALSE)

data_cutoff <- as.Date("2024-05-25")

# Avoid scientific notation across plots
options(scipen = 999)

# 2. Time-Series Preprocessing using the covid_timeseries

# Start from raw copy
covid_timeseries <- covid_timeseries_raw |>
  filter(prname != "Repatriated travellers",
         date <= data_cutoff)

# Trim to the actual active COVID period
# Find first date when Canada has more than 0 total cases and drop earlier rows.
first_case_date <- covid_timeseries |>
  filter(prname == "Canada", totalcases > 0) |>
  summarise(first_date = min(date, na.rm = TRUE)) |>
  pull(first_date)

covid_timeseries <- covid_timeseries |>
  filter(date >= first_case_date)

# Add case fatality rate as a percentage
covid_timeseries <- covid_timeseries |>
  mutate(
    case_fatality_rate = ifelse(
      !is.na(totalcases) & totalcases > 0 & !is.na(numdeaths),
      (numdeaths / totalcases) * 100,
      NA_real_
    )
  )

# Add a region grouping variable for provinces and territories
covid_timeseries <- covid_timeseries |>
  mutate(
    region = case_when(
      prname %in% c("Nova Scotia", "New Brunswick",
                    "Prince Edward Island",
                    "Newfoundland and Labrador") ~ "Atlantic",
      prname %in% c("Quebec", "Ontario") ~ "Central",
      prname %in% c("Manitoba", "Saskatchewan", "Alberta") ~ "Prairies",
      prname == "British Columbia" ~ "West",
      prname %in% c("Yukon", "Northwest Territories", "Nunavut") ~ "North",
      prname == "Canada" ~ "Canada (overall)",
      TRUE ~ "Other"
    )
  )

# Standardize and shorten province names for nicer labels
province_lookup <- data.frame(
  prname = c("Newfoundland and Labrador", "Prince Edward Island"),
  prname_short = c("NL", "PE")
)

covid_timeseries <- covid_timeseries |>
  left_join(province_lookup, by = "prname") |>
  mutate(
    prname_label = ifelse(is.na(prname_short), prname, prname_short)
  )

# Add population for per-capita metrics 
province_pop <- data.frame(
  prname = c("Ontario", "Quebec", "British Columbia", "Alberta",
             "Manitoba", "Saskatchewan", "Nova Scotia",
             "New Brunswick", "Newfoundland and Labrador",
             "Prince Edward Island", "Yukon",
             "Northwest Territories", "Nunavut"),
  population = c(14734014, 8575779, 5147712, 4428112,
                 1383752, 1181666, 969383, 789225,
                 521758, 159713, 42176, 45074, 39958)
)

covid_timeseries <- covid_timeseries |>
  left_join(province_pop, by = "prname") |>
  mutate(
    cases_per_100k  = ifelse(!is.na(population) & population > 0,
                             (totalcases / population) * 100000,
                             NA_real_),
    deaths_per_100k = ifelse(!is.na(population) & population > 0,
                             (numdeaths / population) * 100000,
                             NA_real_)
  )

# Detect impossible decreases in cumulative totals for a data quality check
# Correct small decreases by carrying forward previous value
covid_timeseries <- covid_timeseries |>
  arrange(prname, date) |>
  group_by(prname) |>
  mutate(
    totalcases_corrected = ifelse(
      !is.na(lag(totalcases)) & totalcases < lag(totalcases),
      lag(totalcases),
      totalcases
    )
  ) |>
  ungroup()

# replace totalcases with corrected
covid_timeseries$totalcases <- covid_timeseries$totalcases_corrected
covid_timeseries$totalcases_corrected <- NULL

# Add 7-day moving averages as a smoothed series
covid_timeseries <- covid_timeseries |>
  arrange(prname, date) |>
  group_by(prname) |>
  mutate(
    daily_cases  = pmax(totalcases - lag(totalcases), 0, na.rm = TRUE),
    daily_deaths = pmax(numdeaths  - lag(numdeaths),  0, na.rm = TRUE),
    cases_ma7  = round(rollmean(daily_cases,  7, fill = NA, align = "right")),
    deaths_ma7 = round(rollmean(daily_deaths, 7, fill = NA, align = "right"))
  ) |>
  ungroup()

# Order provinces/territories by maximum total cases to be prepped for bar charts
province_order <- covid_timeseries |>
  filter(prname != "Canada") |>
  group_by(prname) |>
  summarise(max_totalcases = max(totalcases, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(max_totalcases)) |>
  pull(prname)

covid_timeseries$prname <- factor(
  covid_timeseries$prname,
  levels = province_order
)

# 3. Demographic Preprocessing, using covid_demographics

covid_demographics <- covid_demographics_raw

# Convert date to Date type
covid_demographics$date <- as.Date(covid_demographics$date)

# Convert counts and rates to numeric
covid_demographics <- covid_demographics |>
  mutate(
    count           = suppressWarnings(as.numeric(count)),
    rate_per_100000 = suppressWarnings(as.numeric(rate_per_100000))
  )

# Treat "Unknown" and "Not reported" as missing for age and gender
covid_demographics <- covid_demographics |>
  mutate(
    age_group = ifelse(age_group %in% c("Unknown", "Not reported"),
                       NA_character_, age_group),
    gender    = ifelse(gender %in% c("Unknown", "Not reported"),
                       NA_character_, gender)
  ) |>
  mutate(
    age_group = ifelse(!is.na(age_group),
                       gsub(" to ", "-", age_group),
                       age_group)
  )

# Define an ordered factor for age groups 
age_levels <- c(
  "0-11", "12-19", "20-29", "30-39", "40-49",
  "50-59", "60-69", "70-79", "80+"
)

covid_demographics <- covid_demographics |>
  mutate(
    age_group = factor(age_group, levels = c("all", age_levels))
  )

# Create cumulative counts by age group over time
covid_demographics <- covid_demographics |>
  arrange(date) |>
  group_by(status, age_group, gender) |>
  mutate(
    cumulative_count = cumsum(ifelse(is.na(count), 0, count))
  ) |>
  ungroup()

# 4. Vaccination Preprocessing using vaccination_data
vaccination_data <- vaccination_raw

vaccination_data$week_end <- as.Date(vaccination_data$week_end)

vax_numeric <- c(
  "proptotal_atleast1dose",
  "proptotal_fully",
  "proptotal_additional"
)
vax_numeric_existing <- intersect(vax_numeric, names(vaccination_data))

convert_to_pct <- function(x) {
  val <- suppressWarnings(as.numeric(x))
  ifelse(val > 1, val, val * 100)
}

vaccination_data <- vaccination_data |>
  mutate(
    across(
      all_of(vax_numeric_existing),
      ~ suppressWarnings(as.numeric(.x))
    )
  ) |>
  mutate(
    pct_atleast1   = ifelse(!is.na(proptotal_atleast1dose), convert_to_pct(proptotal_atleast1dose), NA_real_),
    pct_fully      = ifelse(!is.na(proptotal_fully),       convert_to_pct(proptotal_fully),        NA_real_),
    pct_additional = ifelse(!is.na(proptotal_additional),  convert_to_pct(proptotal_additional),   NA_real_),
    pct_partial    = pmax(pct_atleast1 - pct_fully, 0)
  ) |>
  # Clean and smooth vaccination coverage per province
  arrange(prename, week_end) |>
  group_by(prename) |>
  mutate(
    across(starts_with("pct_"), ~ pmin(pmax(.x, 0), 100)),                # clamp to [0,100]
    across(starts_with("pct_"), ~ na.locf(., na.rm = FALSE)),             # forward-fill gaps
    across(starts_with("pct_"), ~ na.locf(., fromLast = TRUE, na.rm = FALSE)), # back-fill early NAs
    across(starts_with("pct_"), ~ cummax(replace_na(., 0)))               # enforce non-decreasing
  ) |>
  ungroup()

# app.R

ui <- navbarPage(
  "COVID-19 Canada Dashboard",
  theme = bs_theme(
    version  = 5,
    primary  = "#1b5e20",
    secondary= "#2e7d32",
    success  = "#43a047",
    bg       = "#f5f9f6",
    fg       = "#0d1b12"
  ),
  header = tags$head(
    tags$style(HTML("
      body {
        background:
          radial-gradient(circle at 20% 20%, rgba(67,160,71,0.10), transparent 35%),
          radial-gradient(circle at 80% 10%, rgba(27,94,32,0.12), transparent 32%),
          linear-gradient(180deg, #f5f9f6 0%, #e8f2ea 60%, #f5f9f6 100%);
      }
      .navbar {
        box-shadow: 0 3px 12px rgba(0,0,0,0.08);
      }
      .well, .panel, .card, .form-control, .selectize-input { border-radius: 0 !important; }
      .well { background: rgba(255,255,255,0.92); box-shadow: 0 4px 16px rgba(27,94,32,0.08); }
      h3, h4 {
        font-weight: 700;
        color: #0d1b12;
      }
      .btn-primary {
        background-color: #1b5e20;
        border-color: #1b5e20;
      }
      .btn-primary:hover {
        background-color: #124017;
        border-color: #0f3513;
      }
      .stat-badge {
        display: inline-block;
        background: #2e7d32;
        color: #ffffff;
        padding: 6px 10px;
        font-weight: 700;
        border-radius: 4px;
        font-size: 16px;
        box-shadow: 0 2px 8px rgba(27,94,32,0.25);
      }
    "))
  ),
  
  # ===================== DASHBOARD 1 =======================
  tabPanel(
    "🦠 Overview",
    fluidPage(
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4("Global filters"),
          
          dateRangeInput(
            "date_range",
            "Date range",
            start = min(covid_timeseries$date, na.rm = TRUE),
            end   = min(max(covid_timeseries$date, na.rm = TRUE), data_cutoff),
            min   = min(covid_timeseries$date, na.rm = TRUE),
            max   = data_cutoff
          ),
          
          selectInput(
            "geo_level",
            "Geographic level",
            choices = c("Province", "Region"),
            selected = "Region"
          ),
          
          conditionalPanel(
            "input.geo_level == 'Province'",
            selectInput(
              "province",
              "Province",
              choices = sort(unique(covid_timeseries$prname[covid_timeseries$prname != "Canada"])),
              selected = "Ontario"
            )
          ),
          
          conditionalPanel(
            "input.geo_level == 'Region'",
            selectInput(
              "region",
              "Region",
              choices = sort(unique(covid_timeseries$region)),
              selected = "Central"
            )
          ),
          
          br(),
          actionButton("apply_filters", "Apply filters"),
          
          br(),
          uiOutput("range_summary")
        ),
        
        mainPanel(
          width = 9,
          
          # --------- 1: Time Series ----------
          fluidRow(
            column(
              12,
              h4("Time Series"),
              tags$p(class = "text-muted",
                     "Shows the trend for the selected metric over your chosen date range; hover to inspect specific values."),
              selectInput(
                "metric_ts",
                "Metric",
                choices = c(
                  "Daily cases (7-day MA)"  = "cases_ma7",
                  "Daily deaths (7-day MA)" = "deaths_ma7"
                ),
                selected = "cases_ma7"
              ),
              plotlyOutput("ts_plot", height = "300px")
            )
          ),
          
          br(),
          
          # --------- 2: Scatter and Levels plot ----------
          fluidRow(
            column(
              6,
              h4("Cases vs deaths scatterplot"),
              tags$p(
                class = "text-muted",
                "Uses the latest date within the selected range. Tip: click on a region in the legend to hide or show it, and hover over each point to see the province name and the exact case and death values."
              ),
              
              # Row with the dropdowns
              fluidRow(
                column(
                  6,
                  selectInput(
                    "scatter_x",
                    "X axis",
                    choices = c(
                      "Total cases"    = "totalcases",
                      "Cases per 100k" = "cases_per_100k"
                    ),
                    selected = "totalcases"
                  )
                ),
                column(
                  6,
                  selectInput(
                    "scatter_y",
                    "Y axis",
                    choices = c(
                      "Total deaths"         = "numdeaths",
                      "Deaths per 100k"      = "deaths_per_100k",
                      "Case fatality rate %" = "case_fatality_rate"
                    ),
                    selected = "numdeaths"
                  )
                )
              ),
              
              plotlyOutput("scatter_plot", height = "300px")
            ),
            
            column(
              6,
              h4("COVID-19 levels"),
              tags$p(class = "text-muted",
                     "Compares provinces or regions using the selected metric on the latest available date."),
              selectInput(
                "metric_heatmap",
                "Levels metric",
                choices = c(
                  "Weekly cases (last 7d)"  = "numtotal_last7",
                  "Weekly deaths (last 7d)" = "numdeaths_last7",
                  "Cases per 100k (total)"  = "cases_per_100k",
                  "Deaths per 100k (total)" = "deaths_per_100k"
                ),
                selected = "numtotal_last7"
              ),
              plotlyOutput("levels_plot", height = "320px")
            )
          ),
          
          br()
        )
      )
    )
  ),
  # ===================== DASHBOARD: AGE & SEX =======================
  tabPanel(
    "🧬 Age & Sex",
    fluidPage(
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4("Filters"),
          selectInput(
            "age_status",
            "Status",
            choices = c("Cases" = "cases",
                        "Hospitalizations" = "hospitalizations",
                        "ICU" = "icu",
                        "Deaths" = "deaths"),
            selected = "cases",
            multiple = FALSE
          ),
          dateRangeInput(
            "age_ts_daterange",
            "Date range",
            start = min(covid_demographics$date, na.rm = TRUE),
            end   = max(covid_demographics$date, na.rm = TRUE),
            min   = min(covid_demographics$date, na.rm = TRUE),
            max   = max(covid_demographics$date, na.rm = TRUE)
          ),
          actionButton("age_apply_filters", "Apply filters"),
          br(),
          uiOutput("age_summary")
        ),
        mainPanel(
          width = 9,
          fluidRow(
            column(
              12,
              h3("Time series"),
              tags$p(class = "text-muted",
                     "Lines show how each selected status changes over time for the chosen gender filter."),
              fluidRow(
                column(
                  6,
                  selectInput(
                    "age_ts_status",
                    "Status (time series)",
                    choices = c("Cases" = "cases",
                                "Hospitalizations" = "hospitalizations",
                                "ICU" = "icu",
                                "Deaths" = "deaths"),
                    selected = c("cases", "hospitalizations"),
                    multiple = TRUE
                  ),
                  tags$p(
                    class = "text-muted",
                    "Tip: select multiple statuses (e.g., Cases, Hospitalizations, ICU) to compare them together."
                  )
                ),
                column(
                  6,
                  selectInput(
                    "age_ts_gender",
                    "Gender (time series)",
                    choices = c("All" = "all", "Female" = "female", "Male" = "male"),
                    selected = "all",
                    multiple = FALSE
                  )
                )
              ),
              plotlyOutput("age_ts_plot", height = "340px")
            )
          ),
          br(),
          fluidRow(
            column(
              6,
              h3("Age distribution"),
              tags$p(class = "text-muted",
                     "Total counts by age group for the selected status; filter the age buckets to focus the view."),
              selectInput(
                "age_agefilter",
                "Age groups",
                choices = age_levels,
                selected = age_levels,
                multiple = TRUE
              ),
              plotlyOutput("age_bar_plot", height = "300px")
            ),
            column(
              6,
              h3("Gender distribution"),
              tags$p(class = "text-muted",
                     "Totals by gender for the selected status; use the selector to include or exclude groups."),
              selectInput(
                "age_genderfilter",
                "Genders",
                choices = c("All" = "all", "Female" = "female", "Male" = "male"),
                selected = c("all", "female", "male"),
                multiple = TRUE
              ),
              plotlyOutput("gender_bar_plot", height = "300px")
            )
          )
        )
      )
    )
  ),
  tabPanel(
    "💉 Vaccination",
    fluidPage(
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4("Vaccination filters"),
          dateRangeInput(
            "vax_date_range",
            "Date range",
            start = min(vaccination_data$week_end, na.rm = TRUE),
            end   = max(vaccination_data$week_end, na.rm = TRUE),
            min   = min(vaccination_data$week_end, na.rm = TRUE),
            max   = max(vaccination_data$week_end, na.rm = TRUE)
          ),
          selectInput(
            "vax_provinces",
            "Provinces/territories",
            choices = sort(unique(vaccination_data$prename[vaccination_data$prename != "Canada"])),
            selected = c("Ontario", "Quebec", "Alberta", "British Columbia"),
            multiple = TRUE
          ),
          checkboxGroupInput(
            "dose_types",
            "Dose types",
            choices = c(
              "At least 1 dose"      = "pct_atleast1",
              "Fully vaccinated"      = "pct_fully",
              "Partially vaccinated"  = "pct_partial",
              "Additional dose"       = "pct_additional"
            ),
            selected = c("pct_atleast1", "pct_fully")
          ),
          sliderInput(
            "vax_snapshot_date",
            "Snapshot date (for rankings)",
            min   = min(vaccination_data$week_end, na.rm = TRUE),
            max   = max(vaccination_data$week_end, na.rm = TRUE),
            value = max(vaccination_data$week_end, na.rm = TRUE),
            timeFormat = "%Y-%m-%d"
          ),
          actionButton("apply_vax_filters", "Apply filters"),
          br(),
          uiOutput("vax_summary")
        ),
        mainPanel(
          width = 9,
          fluidRow(
            column(
              12,
              h3("Canada vaccination coverage over time"),
              tags$p(class = "text-muted",
                     "Lines show national coverage for each selected dose group; hover to see exact percentages."),
              plotlyOutput("vax_ts", height = "320px")
            )
          ),
          br(),
          fluidRow(
            column(
              12,
              h3("Provincial vaccination progress"),
              tags$p(class = "text-muted",
                     "Tracks fully vaccinated rates over time across the provinces you selected."),
              plotlyOutput("vax_prov_compare", height = "320px")
            )
          ),
          br(),
          fluidRow(
            column(
              12,
              h3("Latest provincial vaccination coverage"),
              tags$p(class = "text-muted",
                     "Ranks provinces on the chosen snapshot date for the dose types you selected."),
              plotlyOutput("vax_latest_rank", height = "340px")
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  effective_range <- reactive({
    end_candidates <- covid_timeseries$date[covid_timeseries$date <= input$date_range[2]]
    end_cap <- suppressWarnings(max(end_candidates, na.rm = TRUE))
    if (!is.finite(end_cap)) {
      end_cap <- max(covid_timeseries$date, na.rm = TRUE)
    }
    start_cap <- min(input$date_range[1], end_cap)
    c(start_cap, end_cap)
  })
  
  # --------- GLOBAL filtered data (eventReactive) ----------
  filtered_ts <- eventReactive(input$apply_filters, {
    df <- covid_timeseries
    range_vals <- effective_range()
    
    if (input$geo_level == "Province") {
      df <- df %>% filter(prname == input$province)
    } else if (input$geo_level == "Region") {
      df <- df %>% filter(region == input$region)
    }
    
    df %>%
      filter(date >= range_vals[1],
             date <= range_vals[2])
  }, ignoreNULL = FALSE)
  
  # --------- SUMMARY TOTALS FOR SELECTED RANGE ----------
  totals_summary <- eventReactive(input$apply_filters, {
    range_vals <- effective_range()
    
    base_df <- if (input$geo_level == "Province") {
      covid_timeseries %>% filter(prname == input$province)
    } else {
      covid_timeseries %>% filter(region == input$region)
    }
    
    df <- base_df %>%
      filter(date >= range_vals[1],
             date <= range_vals[2])
    
    if (nrow(df) == 0) return(NULL)
    
    aggregated <- df %>%
      group_by(date) %>%
      summarise(
        cases_total  = sum(totalcases, na.rm = TRUE),
        deaths_total = sum(numdeaths,  na.rm = TRUE),
        .groups = "drop"
      )
    
    latest <- aggregated %>% slice_tail(n = 1)
    
    list(
      start_date = min(aggregated$date, na.rm = TRUE),
      end_date   = max(aggregated$date, na.rm = TRUE),
      cases      = latest$cases_total,
      deaths     = latest$deaths_total
    )
  }, ignoreNULL = FALSE)
  
  output$range_summary <- renderUI({
    summary_vals <- totals_summary()
    
    if (is.null(summary_vals)) {
      return(div(class = "alert alert-warning",
                 "No data for this date range."))
    }
    
    format_val <- function(x) {
      if (is.null(x) || is.na(x) || !is.finite(x)) return("No data available")
      scales::comma(x)
    }
    
    div(
      class = "well",
      h5("Accumulated data in date range"),
      p(
        strong("Dates: "),
        paste(summary_vals$start_date, summary_vals$end_date, sep = " - ")
      ),
      fluidRow(
        column(
          6,
          div(
            strong("Accumulated cases"),
            br(),
            span(class = "stat-badge", format_val(summary_vals$cases))
          )
        ),
        column(
          6,
          div(
            strong("Accumulated Deaths"),
            br(),
            span(class = "stat-badge", format_val(summary_vals$deaths))
          )
        )
      )
    )
  })
  
# ---------------- OVERVIEW: TIME SERIES -------------------------
# Plot: overview time series for selected metric
output$ts_plot <- renderPlotly({
  df <- filtered_ts()
  validate(need(nrow(df) > 0, "No data for this date range."))

  metric <- input$metric_ts
  metric_label <- switch(
    metric,
    "cases_ma7"  = "Daily cases (7-day moving average)",
    "deaths_ma7" = "Daily deaths (7-day moving average)"
  )

  df <- df %>% mutate(value = .data[[metric]])

  ts_palette <- c(
    cases_ma7  = "#1b5e20",
    deaths_ma7 = "#2e7d32"
  )
  line_color <- if (metric %in% names(ts_palette)) ts_palette[[metric]] else "#1b5e20"

  p <- ggplot(df, aes(x = date, y = value)) +
    geom_line(size = 0.7, color = line_color) +
    scale_y_continuous(labels = scales::comma) +  
    labs(
      x = "Date",
      y = metric_label,
      title = metric_label
    ) +
    theme_minimal() +
    theme(plot.title = element_text(size = 12, face = "bold"))

  ggplotly(p) %>%
    layout(
      hovermode = "x unified",
      yaxis = list(tickformat = ",.0f", hoverformat = ",.0f")
    )
})
  
  
  # ---------------- LEVELS BAR CHART -----------------------------
levels_data <- reactive({
    df <- covid_timeseries %>%
      filter(prname != "Canada") %>%
      filter(date >= effective_range()[1],
             date <= effective_range()[2])
    
    if (nrow(df) == 0) return(NULL)
    
    latest_date <- max(df$date, na.rm = TRUE)
    metric <- input$metric_heatmap
    
    df_latest <- df %>% filter(date == latest_date)
    
    if (input$geo_level == "Region") {
      grouped <- df_latest %>%
        group_by(region) %>%
        summarise(value = sum(.data[[metric]], na.rm = TRUE), .groups = "drop") %>%
        mutate(group_label = region)
    } else {
      grouped <- df_latest %>%
        group_by(prname, prname_label, region) %>%
        summarise(value = sum(.data[[metric]], na.rm = TRUE), .groups = "drop") %>%
        mutate(group_label = prname_label)
    }
    
    grouped %>%
      arrange(desc(value)) %>%
      mutate(latest_date = latest_date)
  })
  

  
# ---------------- OVERVIEW: LEVELS BAR -------------------------
# Plot: overview levels bar chart for provinces/regions
output$levels_plot <- renderPlotly({
  df <- levels_data()
  validate(need(!is.null(df) && nrow(df) > 0,
                "No data in this date range."))
  
  latest_date <- unique(df$latest_date)
  metric <- input$metric_heatmap
metric_label <- switch(
  metric,
  "numtotal_last7"  = "Weekly cases",
  "numdeaths_last7" = "Weekly deaths",
  "cases_per_100k"  = "Cases per 100k (total)",
  "deaths_per_100k" = "Deaths per 100k (total)",
  metric
)
  
  y_label <- if (input$geo_level == "Region") "Region" else "Province"
  
  # Simple graph
  p <- ggplot(df, aes(
    x = value,
    y = reorder(group_label, value),
    fill = value
  )) +
    geom_col() +
    scale_x_continuous(labels = scales::comma) +   # 1,000, 10,000, etc.
    scale_fill_gradient(low = "#e8f5e9", high = "#1b5e20") +
    labs(
      x = metric_label,
      y = y_label,
    fill = metric_label,
    title = metric_label,
    subtitle = paste0("Last day with data: ", latest_date)
  ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 12, face = "bold"),
      plot.subtitle = element_text(size = 10)
    )
  
  ggplotly(p, tooltip = c("y", "x")) %>%
    layout(margin = list(l = 80, r = 20, b = 60, t = 60))
})


  
  
# ---------------- OVERVIEW: SCATTERPLOT -------------------------
# Plot: cases vs deaths scatter using latest date in range
output$scatter_plot <- renderPlotly({
  range_dates <- effective_range()
  
  available_dates <- covid_timeseries$date[
    covid_timeseries$date >= range_dates[1] &
      covid_timeseries$date <= range_dates[2]
  ]
  if (length(available_dates) == 0 || all(is.na(available_dates))) {
    return(NULL)
  }
  
  plot_date <- max(available_dates, na.rm = TRUE)
  
  df <- covid_timeseries %>%
    filter(prname != "Canada",
           date == plot_date) %>%
    group_by(region) %>%
    summarise(
      totalcases = sum(totalcases, na.rm = TRUE),
      numdeaths  = sum(numdeaths,  na.rm = TRUE),
      population = sum(population, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      cases_per_100k  = ifelse(population > 0, (totalcases / population) * 100000, NA_real_),
      deaths_per_100k = ifelse(population > 0, (numdeaths  / population) * 100000, NA_real_),
      case_fatality_rate = ifelse(totalcases > 0, (numdeaths / totalcases) * 100, NA_real_),
      prname_label = region,
      totalcases = round(totalcases),
      numdeaths  = round(numdeaths),
      cases_per_100k  = round(cases_per_100k),
      deaths_per_100k = round(deaths_per_100k),
      case_fatality_rate = round(case_fatality_rate, 1)
    )
  
  req(nrow(df) > 0)
  
  x_var <- input$scatter_x
  y_var <- input$scatter_y
  
  # axis labels
  x_label <- switch(
    x_var,
    "totalcases"      = "Total cases",
    "cases_per_100k"  = "Cases per 100k",
    x_var
  )
  y_label <- switch(
    y_var,
    "numdeaths"         = "Total deaths",
    "deaths_per_100k"   = "Deaths per 100k",
    "case_fatality_rate"= "Case fatality rate (%)",
    y_var
  )
  
  title_text <- "Cases vs deaths"
  
  # Helper to format the Y value shown in the tool
  format_y <- function(y) {
    if (y_var == "case_fatality_rate") {
      scales::percent(y / 100, accuracy = 0.1)
    } else {
      scales::comma(y)
    }
  }
  
  region_palette <- c(
    "Atlantic" = "#1b5e20",
    "Central"  = "#2e7d32",
    "Prairies" = "#43a047",
    "West"     = "#66bb6a",
    "North"    = "#9ccc65",
    "Other"    = "#a5d6a7"
  )
  
  p <- ggplot(
    df,
    aes(
      x = .data[[x_var]],
      y = .data[[y_var]],
      color = region,
      text = paste0(
        prname_label,
        "<br>Date: ", plot_date,
        "<br>", x_label, ": ", scales::comma(.data[[x_var]]),
        "<br>", y_label, ": ", format_y(.data[[y_var]])
      )
    )
  ) +
    geom_point(size = 5, alpha = 0.9) +
    scale_color_manual(values = region_palette) +
    scale_x_continuous(labels = scales::comma) +
    scale_y_continuous(
      labels = if (y_var == "case_fatality_rate") {
        function(y) scales::percent(y / 100, accuracy = 1)
      } else {
        scales::comma
      }
    ) +
    labs(
      x = x_label,
      y = y_label,
      color = "Region",
      title = title_text,
      subtitle = paste0("Last date with data in range: ", plot_date)
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 12, face = "bold"),
      plot.subtitle = element_text(size = 10),
      legend.position = "bottom"
    )
  
  ggplotly(p, tooltip = "text") %>%
    layout(margin = list(l = 60, r = 20, b = 50, t = 50))
})

  # ===================== AGE & SEX DASHBOARD =======================
  # Shared filter for Age & Sex visualizations, triggered by Apply filters button
  age_filter_inputs <- eventReactive(input$age_apply_filters, {
    list(date_range = input$age_ts_daterange)
  }, ignoreNULL = FALSE)
  
  age_filtered <- reactive({
    filters <- age_filter_inputs()
    covid_demographics %>%
      filter(date >= filters$date_range[1],
             date <= filters$date_range[2])
  })
  
  # Latest cumulative totals for the Age & Sex sidebar
  age_summary_values <- reactive({
    df <- age_filtered() %>%
      filter(status == input$age_status,
             age_group == "all",
             gender %in% c("all", "female", "male"))
    
    if (nrow(df) == 0) return(NULL)
    
    latest_date <- suppressWarnings(max(df$date, na.rm = TRUE))
    if (!is.finite(latest_date)) return(NULL)
    
    df_latest <- df %>% filter(date == latest_date)
    totals <- setNames(df_latest$cumulative_count, df_latest$gender)
    
    get_total <- function(key) {
      if (!is.null(totals) && key %in% names(totals)) {
        totals[[key]]
      } else {
        NA_real_
      }
    }
    
    list(
      latest_date = latest_date,
      total_all = get_total("all"),
      total_female = get_total("female"),
      total_male = get_total("male")
    )
  })
  
  output$age_summary <- renderUI({
    vals <- age_summary_values()
    if (is.null(vals)) {
      return(div(class = "alert alert-warning",
                 "No data available for this selection."))
    }
    
    format_val <- function(x) {
      if (is.null(x) || is.na(x) || !is.finite(x)) return("No data")
      scales::comma(x)
    }
    
    div(
      class = "well",
      h5(paste("Latest cumulative totals -", tools::toTitleCase(input$age_status))),
      p(
        strong("Date: "),
        vals$latest_date
      ),
      fluidRow(
        column(
          4,
          div(
            strong("All"),
            br(),
            span(class = "stat-badge", format_val(vals$total_all))
          )
        ),
        column(
          4,
          div(
            strong("Female"),
            br(),
            span(class = "stat-badge", format_val(vals$total_female))
          )
        ),
        column(
          4,
          div(
            strong("Male"),
            br(),
            span(class = "stat-badge", format_val(vals$total_male))
          )
        )
      )
    )
  })
  
  age_bar_data <- reactive({
    df <- age_filtered() %>%
      filter(status == input$age_status,
             gender == "all",
             age_group != "all")
    
    if (!is.null(input$age_agefilter) && length(input$age_agefilter) > 0) {
      df <- df %>% filter(age_group %in% input$age_agefilter)
    }
    
    df %>%
      group_by(age_group) %>%
      summarise(total = sum(count, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(age_group))
  })
  
# ---------------- AGE & SEX: AGE BAR -------------------------
# Plot: cumulative counts by age group
output$age_bar_plot <- renderPlotly({
    df <- age_bar_data()
    req(nrow(df) > 0)
    
    pal_named <- setNames(
      colorRampPalette(c("#b9f6ca", "#66bb6a", "#1b5e20"))(length(age_levels)),
      age_levels
    )
    
    p <- ggplot(df, aes(x = age_group, y = total, fill = age_group)) +
      geom_col() +
      scale_fill_manual(values = pal_named) +
      labs(
        x = "Age group",
        y = "Count",
        title = paste("Distribution by age group -", tools::toTitleCase(input$age_status))
      ) +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  gender_bar_data <- reactive({
    df <- age_filtered() %>%
      filter(status == input$age_status,
             age_group == "all",
             gender %in% c("all", "female", "male"))
    
    if (!is.null(input$age_genderfilter) && length(input$age_genderfilter) > 0) {
      df <- df %>% filter(gender %in% input$age_genderfilter)
    }
    
    df %>%
      group_by(gender) %>%
      summarise(total = sum(count, na.rm = TRUE), .groups = "drop")
  })
  
# ---------------- AGE & SEX: GENDER BAR -------------------------
# Plot: cumulative counts by gender
output$gender_bar_plot <- renderPlotly({
    df <- gender_bar_data()
    req(nrow(df) > 0)
    
    p <- ggplot(df, aes(x = total, y = gender, fill = gender)) +
      geom_col() +
      scale_fill_manual(values = c("male" = "#2e7d32",
                                   "female" = "#66bb6a",
                                   "all" = "#a5d6a7")) +
      labs(
        x = "Count",
        y = "Gender",
        title = "Distribution by gender"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  age_ts_data <- reactive({
    df <- age_filtered() %>%
      filter(status %in% input$age_ts_status)
    
    if (input$age_ts_gender != "all") {
      df <- df %>% filter(gender == input$age_ts_gender)
    } else {
      df <- df %>% filter(gender == "all")
    }
    
    df %>%
      group_by(date, status) %>%
      summarise(total = sum(count, na.rm = TRUE), .groups = "drop") %>%
      arrange(date, status)
  })
  
# ---------------- AGE & SEX: TIME SERIES -------------------------
# Plot: age/sex time series by status
output$age_ts_plot <- renderPlotly({
    df <- age_ts_data()
    req(nrow(df) > 0)
    
    # Pastel but distinct palette
    status_palette <- c(
      cases = "#4c78a8",            # muted blue
      hospitalizations = "#f28e2c", # muted orange
      icu = "#59a14f",              # muted green
      deaths = "#e15759"            # muted red
    )
    
    p <- ggplot(df, aes(x = date, y = total, color = status)) +
      geom_line(size = 0.8) +
      labs(
        x = "Date",
        y = "Count",
        color = "Status",
        title = "Time series"
      ) +
      scale_color_manual(values = status_palette) +
      theme_minimal()
    
    ggplotly(p) %>% layout(hovermode = "x unified")
  })
  
  # ===================== VACCINATION DASHBOARD =======================
  # Filtered vaccination data 
  filtered_vax <- eventReactive(input$apply_vax_filters, {
    vaccination_data %>%
      filter(
        week_end >= input$vax_date_range[1],
        week_end <= input$vax_date_range[2],
        prename %in% input$vax_provinces | prename == "Canada"
      )
  }, ignoreNULL = FALSE)
  
  # Latest Canada snapshot 
  vax_summary_values <- reactive({
    df <- filtered_vax() %>% filter(prename == "Canada")
    if (nrow(df) == 0) return(NULL)
    
    latest_date <- suppressWarnings(max(df$week_end, na.rm = TRUE))
    if (!is.finite(latest_date)) return(NULL)
    
    latest <- df %>% filter(week_end == latest_date) %>% slice_tail(n = 1)
    
    list(
      latest_date = latest_date,
      pct_atleast1 = latest$pct_atleast1,
      pct_fully = latest$pct_fully,
      pct_additional = latest$pct_additional
    )
  })
  
  output$vax_summary <- renderUI({
    vals <- vax_summary_values()
    if (is.null(vals)) {
      return(div(class = "alert alert-warning",
                 "No vaccination data for this selection."))
    }
    
    fmt_pct <- function(x) {
      if (is.null(x) || is.na(x) || !is.finite(x)) return("No data")
      paste0(round(x, 1), "%")
    }
    
    div(
      class = "well",
      h5("Canada vaccination snapshot"),
      p(
        strong("Date: "),
        vals$latest_date
      ),
      fluidRow(
        column(
          4,
          div(
            strong("At least 1 dose"),
            br(),
            span(class = "stat-badge", fmt_pct(vals$pct_atleast1))
          )
        ),
        column(
          4,
          div(
            strong("Fully vaccinated"),
            br(),
            span(class = "stat-badge", fmt_pct(vals$pct_fully))
          )
        ),
        column(
          4,
          div(
            strong("Additional dose"),
            br(),
            span(class = "stat-badge", fmt_pct(vals$pct_additional))
          )
        )
      )
    )
  })
  
# ---------------- VACCINATION: CANADA COVERAGE -------------------------
# Plot: Canada vaccination coverage over time
output$vax_ts <- renderPlotly({
    df_raw <- vaccination_raw %>% filter(prename == "Canada") %>% arrange(week_end)
    
    clean_series <- function(x) {
      val <- suppressWarnings(as.numeric(x))
      val <- pmin(pmax(val, 0), 100)                # clamp to [0,100]
      val <- na.locf(val, na.rm = FALSE)            # forward fill
      val <- na.locf(val, fromLast = TRUE, na.rm = FALSE) # back fill
      val <- cummax(replace_na(val, 0))             # enforce non-decreasing
      val
    }
    
    df <- df_raw %>%
      transmute(
        week_end,
        pct_atleast1   = clean_series(proptotal_atleast1dose),
        pct_fully      = clean_series(proptotal_fully),
        pct_partial    = clean_series(proptotal_partially),
        pct_additional = clean_series(proptotal_additional)
      ) %>%
      filter(
        week_end >= input$vax_date_range[1],
        week_end <= input$vax_date_range[2]
      )
    
    validate(need(nrow(df) > 0, "No data for this period."))
    
    dose_palette <- c(
      "At least 1 dose"     = "#9ccc65",  # light green
      "Fully vaccinated"     = "#1b5e20", # dark green
      "Partially vaccinated" = "#f39c12", # orange
      "Additional dose"      = "#f1c40f"  # yellow
    )
    
    p <- ggplot(df, aes(x = week_end)) +
      { if ("pct_atleast1" %in% input$dose_types)
        geom_line(aes(y = pct_atleast1, colour = "At least 1 dose"), size = 1) } +
      { if ("pct_fully" %in% input$dose_types)
        geom_line(aes(y = pct_fully, colour = "Fully vaccinated"), size = 1) } +
      { if ("pct_partial" %in% input$dose_types)
        geom_line(aes(y = pct_partial, colour = "Partially vaccinated"), size = 1) } +
      { if ("pct_additional" %in% input$dose_types)
        geom_line(aes(y = pct_additional, colour = "Additional dose"), size = 1) } +
      scale_colour_manual(values = dose_palette) +
      labs(
        x = "Date",
        y = "Coverage (%)",
        colour = "Dose type",
        title = "Vaccination coverage in Canada"
      ) +
      theme_minimal()
    
    ggplotly(p) %>%
      layout(
        hovermode = "x unified",
        yaxis = list(ticksuffix = "%", hoverformat = ".1f")
      )
  })
  
# ---------------- VACCINATION: PROVINCIAL PROGRESS -------------------------
# Plot: provincial fully vaccinated time series
output$vax_prov_compare <- renderPlotly({

    df <- vaccination_raw %>%
      filter(prename %in% input$vax_provinces) %>%
      arrange(prename, week_end) %>%
      group_by(prename) %>%
      mutate(
        pct_fully = {
          val <- suppressWarnings(as.numeric(proptotal_fully))
          val <- pmin(pmax(val, 0), 100)
          val <- na.locf(val, na.rm = FALSE)
          val <- na.locf(val, fromLast = TRUE, na.rm = FALSE)
          cummax(replace_na(val, 0))
        }
      ) %>%
      ungroup() %>%
      filter(
        week_end >= input$vax_date_range[1],
        week_end <= input$vax_date_range[2]
      )
    validate(need(nrow(df) > 0, "No data for selected provinces."))
    
    province_palette <- c(
      "#1b9e77", "#d95f02", "#7570b3", "#e7298a",
      "#66a61e", "#e6ab02", "#a6761d", "#666666"
    )
    unique_prov <- sort(unique(df$prename))

    province_palette <- setNames(rep(province_palette, length.out = length(unique_prov)), unique_prov)
    
    p <- ggplot(df, aes(x = week_end, y = pct_fully, colour = prename)) +
      geom_line(size = 0.9) +
      labs(
        x = "Date",
        y = "Fully vaccinated (%)",
        colour = "Province",
        title = "Vaccination progress over time"
      ) +
      scale_color_manual(values = province_palette) +
      scale_y_continuous(labels = function(x) scales::percent(x / 100)) +
      theme_minimal()
    
    ggplotly(p) %>%
      layout(hovermode = "x unified")
  })
  
# ---------------- VACCINATION: PROVINCIAL RANKING -------------------------
# Plot: provincial vaccination ranking
output$vax_latest_rank <- renderPlotly({
    df_raw <- vaccination_raw %>%
      filter(prename != "Canada") %>%
      arrange(prename, week_end) %>%
      group_by(prename) %>%
      mutate(
        pct_atleast1 = {
          val <- suppressWarnings(as.numeric(proptotal_atleast1dose))
          val <- pmin(pmax(val, 0), 100)
          val <- na.locf(val, na.rm = FALSE)
          val <- na.locf(val, fromLast = TRUE, na.rm = FALSE)
          cummax(replace_na(val, 0))
        },
        pct_fully = {
          val <- suppressWarnings(as.numeric(proptotal_fully))
          val <- pmin(pmax(val, 0), 100)
          val <- na.locf(val, na.rm = FALSE)
          val <- na.locf(val, fromLast = TRUE, na.rm = FALSE)
          cummax(replace_na(val, 0))
        },
        pct_partial = {
          val <- suppressWarnings(as.numeric(proptotal_partially))
          val <- pmin(pmax(val, 0), 100)
          val <- na.locf(val, na.rm = FALSE)
          val <- na.locf(val, fromLast = TRUE, na.rm = FALSE)
          cummax(replace_na(val, 0))
        },
        pct_additional = {
          val <- suppressWarnings(as.numeric(proptotal_additional))
          val <- pmin(pmax(val, 0), 100)
          val <- na.locf(val, na.rm = FALSE)
          val <- na.locf(val, fromLast = TRUE, na.rm = FALSE)
          cummax(replace_na(val, 0))
        }
      ) %>%
      ungroup() %>%
      filter(
        week_end >= input$vax_date_range[1],
        week_end <= input$vax_date_range[2],
        prename %in% input$vax_provinces
      )
    
    validate(need(nrow(df_raw) > 0, "No data available."))
    
    snapshot_candidates <- df_raw$week_end[df_raw$week_end <= input$vax_snapshot_date]
    validate(need(length(snapshot_candidates) > 0,
                  "No data available up to this snapshot date."))
    
    snapshot_day <- max(snapshot_candidates, na.rm = TRUE)
    
    df_latest <- df_raw %>% filter(week_end == snapshot_day)
    
    dose_map <- c(
      pct_atleast1   = "At least 1 dose",
      pct_fully      = "Fully vaccinated",
      pct_partial    = "Partially vaccinated",
      pct_additional = "Additional dose"
    )
    
    selected_cols <- intersect(input$dose_types, names(dose_map))
    validate(need(length(selected_cols) > 0, "Please select at least one dose type."))
    
    df_long <- df_latest %>%
      select(prename, all_of(selected_cols)) %>%
      tidyr::pivot_longer(
        cols      = all_of(selected_cols),
        names_to  = "dose_type",
        values_to = "value"
      ) %>%
      mutate(
        dose_label = dose_map[dose_type]
      )
    
    order_df <- df_long %>%
      group_by(prename) %>%
      summarise(order_val = max(value, na.rm = TRUE), .groups = "drop") %>%
      arrange(order_val)
    df_long$prename <- factor(df_long$prename, levels = order_df$prename)
    
    dose_colors <- c(
      "At least 1 dose"     = "#9ccc65",  # light green
      "Fully vaccinated"     = "#1b5e20", # dark green
      "Partially vaccinated" = "#f39c12", # orange
      "Additional dose"      = "#f1c40f"  # yellow
    )
    
    p <- ggplot(
      df_long,
      aes(x = prename, y = value, fill = dose_label)
    ) +
      geom_col(position = "dodge") +
      coord_flip() +
      scale_fill_manual(values = dose_colors) +
      scale_y_continuous(labels = function(x) scales::percent(x / 100)) +
      labs(
        x = "",
        y = "Coverage (%)",
        fill = "Dose type",
        title = paste0("Vaccination coverage by province as of ", snapshot_day)
      ) +
      theme_minimal() +
      theme(
        legend.position = "right",
        plot.title = element_text(size = 12, face = "bold")
      )
    
    ggplotly(p, tooltip = c("x", "fill", "y")) %>%
      layout(margin = list(l = 80, r = 40, b = 60, t = 60))
  })
}
shinyApp(ui, server)
