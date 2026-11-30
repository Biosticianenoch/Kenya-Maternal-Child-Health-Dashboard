## KENYA MATERNAL, NEONATAL AND CHILD HEALTH INTELLIGENCE
## Integrated Epidemiological and Biostatistical Dashboard

## 1. Load required packages
library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(ggplot2)
library(dplyr)
library(tidyr)
library(lubridate)
library(scales)
library(broom)
library(randomForest)
library(pROC)
library(car)
library(MASS)
library(lme4)
library(forcats)


## 2. Project directory and dataset loading

project_dir <- getwd()

data_file <- file.path(
  project_dir,
  "kenya_mnch_hospital_dataset.csv"
)

if (!file.exists(data_file)) {
  stop(
    "Dataset not found: ",
    data_file,
    ". Ensure the CSV file is included in the application directory."
  )
}

raw_data <- read.csv(
  data_file,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA", "N/A", "NULL")
)


## 3. Data preparation

required_columns <- c(
  "record_id", "admission_date", "discharge_date",
  "facility_name", "county", "subcounty",
  "residence_type", "distance_to_facility_km",
  "admission_source", "referred_in", "child_sex",
  "age_days", "age_months", "age_group",
  "maternal_age_years", "maternal_education",
  "maternal_parity", "maternal_anc_visits",
  "maternal_hiv_status", "place_of_birth",
  "mode_of_delivery", "gestational_age_weeks",
  "preterm_birth", "birth_weight_kg",
  "low_birth_weight", "apgar_score_5min",
  "vaccination_status", "primary_diagnosis",
  "severity_at_admission", "oxygen_therapy",
  "icu_admission", "dehydration",
  "length_of_stay_days", "discharge_outcome"
)

missing_columns <- setdiff(required_columns, names(raw_data))

if (length(missing_columns) > 0) {
  stop(
    paste(
      "The dataset is missing these required columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

data <- raw_data

data$admission_date <- as.Date(data$admission_date)
data$discharge_date <- as.Date(data$discharge_date)

factor_columns <- c(
  "facility_name", "county", "subcounty",
  "residence_type", "admission_source",
  "referred_in", "child_sex", "age_group",
  "maternal_education", "maternal_hiv_status",
  "place_of_birth", "mode_of_delivery",
  "preterm_birth", "low_birth_weight",
  "vaccination_status", "primary_diagnosis",
  "severity_at_admission", "oxygen_therapy",
  "icu_admission", "dehydration",
  "discharge_outcome"
)

for (v in factor_columns) {
  data[[v]] <- as.factor(data[[v]])
}

numeric_columns <- c(
  "distance_to_facility_km", "age_days",
  "age_months", "maternal_age_years",
  "maternal_parity", "maternal_anc_visits",
  "gestational_age_weeks", "birth_weight_kg",
  "apgar_score_5min", "length_of_stay_days"
)

for (v in numeric_columns) {
  data[[v]] <- suppressWarnings(as.numeric(data[[v]]))
}

## Derived analytical variables

data <- data %>%
  mutate(
    neonatal_status = ifelse(
      !is.na(age_days) & age_days <= 28,
      "Neonatal",
      "Beyond neonatal period"
    ),
    underfive_status = ifelse(
      !is.na(age_days) & age_days < 1826,
      "Under five",
      "Five years and above"
    ),
    admission_month = floor_date(admission_date, "month"),
    admission_year = year(admission_date),
    mortality = ifelse(
      grepl("death|died", as.character(discharge_outcome), ignore.case = TRUE),
      1, 0
    ),
    prolonged_stay = ifelse(
      !is.na(length_of_stay_days) & length_of_stay_days > 7,
      1, 0
    ),
    neonatal_mortality = ifelse(
      age_days <= 28 & mortality == 1,
      1, 0
    )
  )

data$mortality_status <- factor(
  data$mortality,
  levels = c(0, 1),
  labels = c("Discharged without recorded death", "In-hospital death")
)

data$prolonged_stay_status <- factor(
  data$prolonged_stay,
  levels = c(0, 1),
  labels = c("7 days or less", "More than 7 days")
)

## Identify outcome categories

outcome_levels <- levels(data$discharge_outcome)

## 4. General dashboard functions

safe_percent <- function(numerator, denominator) {
  if (is.na(denominator) || denominator == 0) return(0)
  100 * numerator / denominator
}

make_kpi <- function(title, value, subtitle = "") {
  div(
    class = "kpi-card",
    div(class = "kpi-title", title),
    div(class = "kpi-value", value),
    div(class = "kpi-subtitle", subtitle)
  )
}

plotly_chart <- function(p) {
  plotly::ggplotly(p) %>%
    plotly::layout(
      font = list(color = "#263238"),
      margin = list(l = 55, r = 25, b = 55, t = 45)
    )
}

empty_plot <- function(message = "Insufficient data for this visualisation") {
  plot.new()
  text(0.5, 0.5, message, cex = 1.1)
}

## 5. User interface

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = "MNCH INTELLIGENCE",
    titleWidth = 300,
    tags$li(
      class = "dropdown",
      style = "float: right; padding: 15px 25px; color: white;",
      tags$span(
        "KENYA MATERNAL, NEONATAL & CHILD HEALTH INTELLIGENCE PLATFORM",
        style = "font-size: 14px; font-weight: 600; letter-spacing: 1px;"
      )
    )
  ),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "dashboard_tabs",
      menuItem("Executive Overview", tabName = "overview"),
      menuItem("Maternal Health", tabName = "maternal"),
      menuItem("Birth Outcomes", tabName = "birth_outcomes"),
      menuItem("Neonatal Health", tabName = "neonatal"),
      menuItem("Infectious Diseases", tabName = "infectious_diseases"),
      menuItem("Vaccination", tabName = "vaccination"),
      menuItem("Healthcare Access", tabName = "healthcare_access"),
      menuItem("Hospital Outcomes", tabName = "hospital_outcomes"),
      menuItem("Geographical Analysis", tabName = "geographical_analysis"),
      menuItem("Risk Factor Analysis", tabName = "risk_factor_analysis"),
      menuItem("Statistical Modelling", tabName = "statistical_modelling"),
      menuItem("Predictive Analytics", tabName = "predictive_analytics"),
      menuItem("Data Explorer", tabName = "data_explorer"),
      menuItem("Data Quality", tabName = "data_quality"),
      menuItem("About & Methodology", tabName = "about_methodology")
    ),
    hr(),
    h4("Dashboard Filters"),
      
      selectInput(
        "filter_county",
        "County",
        choices = c("All", sort(unique(as.character(data$county)))),
        selected = "All"
      ),
      
      selectInput(
        "filter_facility",
        "Facility",
        choices = c("All", sort(unique(as.character(data$facility_name)))),
        selected = "All"
      ),
      
      dateRangeInput(
        "filter_dates",
        "Admission period",
        start = min(data$admission_date, na.rm = TRUE),
        end = max(data$admission_date, na.rm = TRUE)
      ),
      
      selectInput(
        "filter_age",
        "Age group",
        choices = c("All", sort(unique(as.character(data$age_group)))),
        selected = "All"
      ),
      
      selectInput(
        "filter_diagnosis",
        "Primary diagnosis",
        choices = c("All", sort(unique(as.character(data$primary_diagnosis)))),
        selected = "All"
      ),
      
      selectInput(
        "filter_outcome",
        "Discharge outcome",
        choices = c("All", sort(unique(as.character(data$discharge_outcome)))),
        selected = "All"
      ),
      
      actionButton(
        "reset_filters",
        "Reset filters",
        class = "btn-primary"
      ),
      
      hr(),
      
      p(strong("Data source")),
      p("Synthetic MNCH hospital dataset"),
      p(strong("Study period")),
      textOutput("sidebar_period"),
      
      hr(),
      
      p("Developed by"),
      p(strong("Enock Bereka")),
      p("Health Data Scientist"),
      p("DataQuest Solutions")
    
  ),
  dashboardBody(
    
    tags$head(
      tags$style(HTML("
    body {
      background-color: #f4f6f9;
      color: #263238;
      font-family: Arial, sans-serif;
    }

    /* Main navigation bar */
    .navbar {
      background-color: #10243A !important;
      border-color: #10243A !important;
    }

    .navbar-brand,
    .navbar-nav > li > a {
      color: #FFFFFF !important;
    }

    .navbar-nav > .active > a {
      background-color: #F28C28 !important;
      color: #FFFFFF !important;
    }

    /* Page headings */
    .page-heading {
      color: #10243A;
      font-weight: bold;
      margin-top: 15px;
      margin-bottom: 20px;
    }

    .section-heading {
      color: #10243A;
      font-weight: bold;
      margin-top: 20px;
      margin-bottom: 12px;
    }

    /* KPI cards */
    .kpi-card {
      background: #FFFFFF;
      border-left: 5px solid #F28C28;
      border-radius: 8px;
      padding: 18px;
      margin-bottom: 15px;
      min-height: 115px;
      box-shadow: 0 2px 8px rgba(0,0,0,0.07);
    }

    .kpi-title {
      font-size: 13px;
      color: #64748b;
      font-weight: bold;
    }

    .kpi-value {
      font-size: 27px;
      font-weight: bold;
      color: #10243A;
      margin-top: 8px;
    }

    .kpi-subtitle {
      font-size: 11px;
      color: #64748b;
    }

    /* Content panels */
    .panel {
      background: #FFFFFF;
      padding: 15px;
      border-radius: 8px;
      margin-bottom: 15px;
      box-shadow: 0 2px 8px rgba(0,0,0,0.05);
    }

    /* Disclaimer */
    .disclaimer {
      background: #fff4e5;
      border-left: 5px solid #F28C28;
      padding: 12px;
      margin: 15px 0;
      border-radius: 5px;
    }

    /* Sidebar */
    .sidebar {
      background: #10243A;
      padding: 15px;
      border-radius: 8px;
    }

    .main-sidebar {
      background-color: #10243A !important;
    }

    /* Sidebar filter heading */
    .main-sidebar h4,
    .main-sidebar .sidebar h4 {
      color: #FFFFFF !important;
      font-weight: 700 !important;
      font-size: 15px !important;
    }

    /* Sidebar filter labels */
    .main-sidebar label,
    .main-sidebar .control-label,
    .main-sidebar .form-group label {
      color: #FFFFFF !important;
      font-weight: 600 !important;
      font-size: 13px !important;
    }

    /* Sidebar filter inputs */
    .main-sidebar .form-control,
    .main-sidebar .selectize-input {
      background-color: #FFFFFF !important;
      color: #10243A !important;
      border: 1px solid #d1d5db !important;
      border-radius: 5px !important;
    }

    .main-sidebar .selectize-input input {
      color: #10243A !important;
    }

    /* Dropdown menus */
    .main-sidebar .selectize-dropdown {
      background-color: #FFFFFF !important;
      color: #10243A !important;
    }

    .main-sidebar .selectize-dropdown .option {
      color: #10243A !important;
    }

    .main-sidebar .selectize-dropdown .active {
      background-color: #F28C28 !important;
      color: #FFFFFF !important;
    }

    /* Date range picker */
    .main-sidebar .input-daterange input {
      background-color: #FFFFFF !important;
      color: #10243A !important;
    }

    /* Sidebar separators */
    .main-sidebar hr {
      border-top: 1px solid #52677D !important;
    }

    /* Primary buttons */
    .btn-primary {
      background-color: #10243A;
      border-color: #10243A;
      color: #FFFFFF !important;
    }

    .btn-primary:hover {
      background-color: #F28C28;
      border-color: #F28C28;
      color: #FFFFFF !important;
    }
  "))
    ),
    
    tags$style(HTML("
  /* Dashboard logo */
  .main-header .logo {
    background-color: #10243A !important;
    color: #FFFFFF !important;
    font-weight: bold;
  }

  /* Navigation bar */
  .main-header .navbar {
    background-color: #10243A !important;
  }

  /* Main sidebar */
  .main-sidebar {
    background-color: #10243A !important;
  }

  /* Sidebar navigation */
  .sidebar-menu > li.active > a,
  .sidebar-menu > li:hover > a {
    border-left-color: #F28C28 !important;
    background: #1b3857 !important;
  }

  /* Sidebar navigation text */
  .sidebar-menu > li > a {
    color: #FFFFFF !important;
  }

  /* Main content background */
  .content-wrapper,
  .right-side {
    background-color: #f4f6f9;
  }

  /* Dashboard boxes */
  .box.box-primary {
    border-top-color: #F28C28;
  }

  /* Primary buttons */
  .btn-primary {
    background-color: #10243A;
    border-color: #10243A;
    color: #FFFFFF !important;
  }

  .btn-primary:hover {
    background-color: #F28C28;
    border-color: #F28C28;
  }
")),
    
    tabItems(
## PAGE 1: EXECUTIVE OVERVIEW
        
        tabItem(
          tabName = "overview",
          
          h2("Executive Overview", class = "page-heading"),
          p("Integrated summary of maternal, neonatal and child health admissions."),
          
          fluidRow(
            column(3, uiOutput("kpi_total")),
            column(3, uiOutput("kpi_neonatal")),
            column(3, uiOutput("kpi_underfive")),
            column(3, uiOutput("kpi_deaths"))
          ),
          
          fluidRow(
            column(3, uiOutput("kpi_mortality")),
            column(3, uiOutput("kpi_lbw")),
            column(3, uiOutput("kpi_preterm")),
            column(3, uiOutput("kpi_los"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("overview_trend", height = "350px")),
            column(6, plotlyOutput("overview_diagnosis", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("overview_outcomes", height = "350px")),
            column(6, plotlyOutput("overview_county", height = "350px"))
          ),
          
          h3("Facility comparison", class = "section-heading"),
          DTOutput("overview_facility")
        ),
        
        ## PAGE 2: MATERNAL HEALTH
        
        tabItem(
          tabName = "maternal",
          
          h2("Maternal Health Analysis", class = "page-heading"),
          
          fluidRow(
            column(6, plotlyOutput("maternal_age", height = "350px")),
            column(6, plotlyOutput("maternal_education", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("maternal_parity", height = "350px")),
            column(6, plotlyOutput("maternal_anc", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("maternal_hiv", height = "350px")),
            column(6, plotlyOutput("maternal_outcomes", height = "350px"))
          ),
          
          h3("Maternal characteristics and neonatal mortality", class = "section-heading"),
          plotlyOutput("maternal_neonatal_mortality", height = "400px")
        ),
        
        ## PAGE 3: BIRTH OUTCOMES
        
        tabItem(
          tabName = "birth_outcomes",
          
          h2("Birth Outcomes Analysis", class = "page-heading"),
          
          fluidRow(
            column(6, plotlyOutput("birth_weight", height = "350px")),
            column(6, plotlyOutput("gestational_age", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("birth_lbw", height = "350px")),
            column(6, plotlyOutput("birth_preterm", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("birth_delivery", height = "350px")),
            column(6, plotlyOutput("birth_place", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("birth_apgar", height = "350px")),
            column(6, plotlyOutput("birth_anc_outcome", height = "350px"))
          )
        ),
        
        ## PAGE 4: NEONATAL HEALTH
        
        tabItem(
          tabName = "neonatal",
          
          h2("Neonatal Health Analysis", class = "page-heading"),
          p("Neonatal records are defined as admissions among children aged 0–28 days."),
          
          fluidRow(
            column(3, uiOutput("neo_admissions")),
            column(3, uiOutput("neo_deaths")),
            column(3, uiOutput("neo_mortality")),
            column(3, uiOutput("neo_los"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("neo_diagnosis", height = "350px")),
            column(6, plotlyOutput("neo_outcomes", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("neo_birthweight", height = "350px")),
            column(6, plotlyOutput("neo_gestational", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("neo_severity", height = "350px")),
            column(6, plotlyOutput("neo_los_plot", height = "350px"))
          ),
          
          h4("Neonatal diagnosis interpretation", class = "section-heading"),
          p("Neonatal sepsis, jaundice, birth asphyxia and respiratory distress are explored only where they occur as recorded primary diagnoses. The dataset does not establish laboratory confirmation or independently capture all neonatal complications.")
        ),
        
        ## PAGE 5: CHILDHOOD INFECTIOUS DISEASES
        
        tabItem(
          tabName = "infectious_diseases",
          
          h2("Childhood Infectious Disease Analysis", class = "page-heading"),

          fluidRow(
            column(6, plotlyOutput("infection_diagnosis", height = "400px")),
            column(6, plotlyOutput("infection_age", height = "400px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("infection_trend", height = "350px")),
            column(6, plotlyOutput("infection_county", height = "350px"))
          ),
          
          h3("Disease-specific discharge outcomes", class = "section-heading"),
          plotlyOutput("infection_outcomes", height = "400px")
        ),
        
        ## PAGE 6: VACCINATION
        
        tabItem(
          tabName = "vaccination",
          
          h2("Childhood Vaccination Analysis", class = "page-heading"),

          fluidRow(
            column(6, plotlyOutput("vaccine_distribution", height = "350px")),
            column(6, plotlyOutput("vaccine_age", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("vaccine_county", height = "350px")),
            column(6, plotlyOutput("vaccine_diagnosis", height = "350px"))
          ),
          
          plotlyOutput("vaccine_outcomes", height = "400px")
        ),
        
        ## PAGE 7: HEALTHCARE ACCESS
        
        tabItem(
          tabName = "healthcare_access",
          
          h2("Healthcare Access and Utilization", class = "page-heading"),
          
          fluidRow(
            column(6, plotlyOutput("access_residence", height = "350px")),
            column(6, plotlyOutput("access_distance", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("access_source", height = "350px")),
            column(6, plotlyOutput("access_referral", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("access_birthplace", height = "350px")),
            column(6, plotlyOutput("access_severity", height = "350px"))
          ),
          
          plotlyOutput("access_distance_outcome", height = "400px")
        ),
        
        ## PAGE 8: HOSPITAL OUTCOMES
        
        tabItem(
          tabName = "hospital_outcomes",
          
          h2("Hospital Outcomes Analysis", class = "page-heading"),
          
          fluidRow(
            column(3, uiOutput("outcome_admissions")),
            column(3, uiOutput("outcome_deaths")),
            column(3, uiOutput("outcome_mortality")),
            column(3, uiOutput("outcome_los"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("outcome_distribution", height = "350px")),
            column(6, plotlyOutput("outcome_age", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("outcome_diagnosis", height = "350px")),
            column(6, plotlyOutput("outcome_severity", height = "350px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("outcome_facility", height = "350px")),
            column(6, plotlyOutput("outcome_los_diagnosis", height = "350px"))
          ),
          
          plotlyOutput("outcome_los_status", height = "350px")
        ),
        
        ## PAGE 9: GEOGRAPHICAL ANALYSIS
        
        tabItem(
          tabName = "geographical_analysis",
          
          h2("Geographical Analysis", class = "page-heading"),
          
          fluidRow(
            column(6, plotlyOutput("geo_admissions", height = "400px")),
            column(6, plotlyOutput("geo_mortality", height = "400px"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("geo_neonatal", height = "350px")),
            column(6, plotlyOutput("geo_lbw", height = "350px"))
          ),
          
          h3("County-level summary", class = "section-heading"),
          DTOutput("geo_county_table"),
          
          h3("Facility-level summary", class = "section-heading"),
          DTOutput("geo_facility_table")
        ),
        
        ## PAGE 10: RISK FACTOR ANALYSIS
        
        tabItem(
          tabName = "risk_factor_analysis",
          
          h2("Risk Factor Analysis", class = "page-heading"),
          
          selectInput(
            "risk_outcome",
            "Select outcome",
            choices = c(
              "In-hospital mortality" = "mortality",
              "Low birth weight" = "low_birth_weight",
              "Preterm birth" = "preterm_birth",
              "Prolonged hospital stay" = "prolonged_stay"
            )
          ),
          
          selectInput(
            "risk_factor",
            "Select explanatory variable",
            choices = c(
              "Maternal age" = "maternal_age_years",
              "Maternal education" = "maternal_education",
              "ANC visits" = "maternal_anc_visits",
              "Maternal HIV status" = "maternal_hiv_status",
              "Gestational age" = "gestational_age_weeks",
              "Birth weight" = "birth_weight_kg",
              "Clinical severity" = "severity_at_admission",
              "Residence" = "residence_type",
              "Facility" = "facility_name",
              "Admission source" = "admission_source"
            )
          ),
          
          plotlyOutput("risk_plot", height = "450px"),
          
          h3("Outcome distribution by selected factor", class = "section-heading"),
          DTOutput("risk_table")
        ),
        
        ## PAGE 11: STATISTICAL MODELLING
        
        tabItem(
          tabName = "statistical_modelling",
          
          h2("Statistical Modelling", class = "page-heading"),
          
          p("Fit exploratory regression models using the filtered dataset."),
          
          selectInput(
            "model_outcome",
            "Model outcome",
            choices = c(
              "In-hospital mortality" = "mortality",
              "Low birth weight" = "low_birth_weight",
              "Preterm birth" = "preterm_birth",
              "Prolonged hospital stay" = "prolonged_stay"
            )
          ),
          
          checkboxGroupInput(
            "model_predictors",
            "Select explanatory variables",
            choices = c(
              "Maternal age" = "maternal_age_years",
              "Maternal education" = "maternal_education",
              "Maternal parity" = "maternal_parity",
              "ANC visits" = "maternal_anc_visits",
              "Maternal HIV status" = "maternal_hiv_status",
              "Gestational age" = "gestational_age_weeks",
              "Birth weight" = "birth_weight_kg",
              "Apgar score" = "apgar_score_5min",
              "Clinical severity" = "severity_at_admission",
              "Residence" = "residence_type",
              "Referral status" = "referred_in"
            ),
            selected = c("maternal_age_years", "severity_at_admission")
          ),
          
          checkboxInput(
            "include_facility",
            "Include facility as a random intercept in mixed-effects model",
            value = FALSE
          ),
          
          actionButton("fit_model", "Fit regression models", class = "btn-primary"),
          
          h3("Model results", class = "section-heading"),
          verbatimTextOutput("model_status"),
          DTOutput("model_results"),
          
          h3("Odds ratio forest plot", class = "section-heading"),
          plotlyOutput("model_forest", height = "500px"),
          
          h3("Model diagnostics", class = "section-heading"),
          verbatimTextOutput("model_diagnostics"),
          
          h3("Model interpretation", class = "section-heading"),
          p("Odds ratios describe associations conditional on the included model variables. These exploratory models do not establish causality.")
        ),
        
        ## PAGE 12: PREDICTIVE ANALYTICS
        
        tabItem(
          tabName = "predictive_analytics",
          
          h2("Predictive Analytics", class = "page-heading"),
          
          selectInput(
            "prediction_outcome",
            "Prediction target",
            choices = c(
              "In-hospital mortality" = "mortality",
              "Low birth weight" = "low_birth_weight",
              "Preterm birth" = "preterm_birth",
              "Prolonged hospital stay" = "prolonged_stay"
            )
          ),
          
          selectInput(
            "prediction_algorithm",
            "Algorithm",
            choices = c(
              "Logistic Regression",
              "Random Forest"
            )
          ),
          
          numericInput(
            "prediction_split",
            "Training data percentage",
            value = 70,
            min = 50,
            max = 90,
            step = 5
          ),
          
          actionButton("train_model", "Train prediction model", class = "btn-primary"),
          
          h3("Model performance", class = "section-heading"),
          verbatimTextOutput("prediction_status"),
          
          fluidRow(
            column(6, plotlyOutput("prediction_roc", height = "400px")),
            column(6, plotlyOutput("prediction_importance", height = "400px"))
          ),
          
          DTOutput("prediction_metrics"),
          
          h3("Confusion matrix", class = "section-heading"),
          tableOutput("prediction_confusion")
        ),
        
        ## PAGE 13: DATA EXPLORER
        
        tabItem(
          tabName = "data_explorer",
          
          h2("Data Explorer", class = "page-heading"),
          
          p("Explore and download the filtered hospital admission records."),
          
          downloadButton("download_filtered", "Download filtered CSV"),
          
          br(), br(),
          
          DTOutput("data_table"),
          
          h3("Descriptive statistics", class = "section-heading"),
          DTOutput("data_summary")
        ),
        
        ## PAGE 14: DATA QUALITY
        
        tabItem(
          tabName = "data_quality",
          
          h2("Data Quality and Validation", class = "page-heading"),
          
          fluidRow(
            column(3, uiOutput("quality_records")),
            column(3, uiOutput("quality_missing")),
            column(3, uiOutput("quality_duplicates")),
            column(3, uiOutput("quality_completeness"))
          ),
          
          fluidRow(
            column(6, plotlyOutput("quality_missing_plot", height = "400px")),
            column(6, plotlyOutput("quality_completeness_plot", height = "400px"))
          ),
          
          h3("Validation checks", class = "section-heading"),
          DTOutput("quality_validation"),
          
          h3("Missingness by variable", class = "section-heading"),
          DTOutput("quality_missing_table")
        ),
        
        ## PAGE 15: ABOUT AND METHODOLOGY
        
        tabItem(
          tabName = "about_methodology",
          
          h2("About the MNCH Intelligence Platform", class = "page-heading"),
          
          h3("Project background", class = "section-heading"),
          p("The Kenya Maternal, Neonatal and Child Health Intelligence Platform is an integrated epidemiological and biostatistical dashboard developed to demonstrate the use of R Shiny in maternal, neonatal and child health analytics."),
          
          h3("Objectives", class = "section-heading"),
          tags$ul(
            tags$li("Explore maternal and child health admission patterns."),
            tags$li("Examine birth outcomes and neonatal health indicators."),
            tags$li("Describe recorded childhood infectious disease diagnoses."),
            tags$li("Explore hospital outcomes and healthcare access."),
            tags$li("Demonstrate regression modelling and predictive analytics."),
            tags$li("Demonstrate data quality assessment and validation.")
          ),
          
          h3("Dataset description", class = "section-heading"),
          p("The dashboard uses a synthetic hospital admission dataset containing 6,000 simulated records and 34 original variables, covering the illustrative period 2021–2025."),
          
          h3("Study population", class = "section-heading"),
          p("The simulated records represent maternal and child health-related hospital admission episodes. The dataset is designed for methodological demonstration rather than population inference."),
          
          h3("Statistical methods", class = "section-heading"),
          tags$ul(
            tags$li("Descriptive statistics and frequency distributions."),
            tags$li("Cross-tabulations and outcome comparisons."),
            tags$li("Binary logistic regression."),
            tags$li("Mixed-effects logistic regression where appropriate."),
            tags$li("Exploratory count regression."),
            tags$li("Random Forest and logistic regression prediction."),
            tags$li("ROC analysis and classification metrics.")
          ),
          
          h3("Important limitations", class = "section-heading"),
          tags$ul(
            tags$li("All records are simulated."),
            tags$li("Facility and county labels are illustrative."),
            tags$li("Recorded primary diagnoses are not necessarily laboratory-confirmed."),
            tags$li("Vaccination status among admitted records is not population coverage."),
            tags$li("Associations and model performance cannot be generalized to real patients."),
            tags$li("The dataset does not contain all variables required for detailed clinical research.")
          ),
          
          h3("Author", class = "section-heading"),
          p(strong("Enock Bereka – Data Scientist")),
          p("Founder, DataQuest Solutions"),
          p("I Teach. I Analyze. I Empower Decisions.")
        )
    )
  )
)

## 6. Server logic

server <- function(input, output, session) {
  
  ## Global filtered dataset
  
  filtered_data <- reactive({
    
    d <- data
    
    if (!is.null(input$filter_county) &&
        input$filter_county != "All") {
      d <- d %>% filter(as.character(county) == input$filter_county)
    }
    
    if (!is.null(input$filter_facility) &&
        input$filter_facility != "All") {
      d <- d %>% filter(as.character(facility_name) == input$filter_facility)
    }
    
    if (!is.null(input$filter_dates) &&
        length(input$filter_dates) == 2) {
      d <- d %>%
        filter(
          admission_date >= input$filter_dates[1],
          admission_date <= input$filter_dates[2]
        )
    }
    
    if (!is.null(input$filter_age) &&
        input$filter_age != "All") {
      d <- d %>% filter(as.character(age_group) == input$filter_age)
    }
    
    if (!is.null(input$filter_diagnosis) &&
        input$filter_diagnosis != "All") {
      d <- d %>% filter(as.character(primary_diagnosis) == input$filter_diagnosis)
    }
    
    if (!is.null(input$filter_outcome) &&
        input$filter_outcome != "All") {
      d <- d %>% filter(as.character(discharge_outcome) == input$filter_outcome)
    }
    
    d
  })
  
  observeEvent(input$reset_filters, {
    updateSelectInput(session, "filter_county", selected = "All")
    updateSelectInput(session, "filter_facility", selected = "All")
    updateSelectInput(session, "filter_age", selected = "All")
    updateSelectInput(session, "filter_diagnosis", selected = "All")
    updateSelectInput(session, "filter_outcome", selected = "All")
    updateDateRangeInput(
      session,
      "filter_dates",
      start = min(data$admission_date, na.rm = TRUE),
      end = max(data$admission_date, na.rm = TRUE)
    )
  })
  
  output$sidebar_period <- renderText({
    paste(
      format(min(data$admission_date, na.rm = TRUE), "%d %b %Y"),
      "to",
      format(max(data$admission_date, na.rm = TRUE), "%d %b %Y")
    )
  })
  
  ## Page 1: Executive overview
  
  output$kpi_total <- renderUI({
    d <- filtered_data()
    make_kpi("Total admissions", format(nrow(d), big.mark = ","), "Filtered records")
  })
  
  output$kpi_neonatal <- renderUI({
    d <- filtered_data()
    n <- sum(d$age_days <= 28, na.rm = TRUE)
    make_kpi("Neonatal admissions", format(n, big.mark = ","), "Age 0–28 days")
  })
  
  output$kpi_underfive <- renderUI({
    d <- filtered_data()
    n <- sum(d$age_days < 1826, na.rm = TRUE)
    make_kpi("Under-five admissions", format(n, big.mark = ","), "Younger than five years")
  })
  
  output$kpi_deaths <- renderUI({
    d <- filtered_data()
    n <- sum(d$mortality == 1, na.rm = TRUE)
    make_kpi("In-hospital deaths", format(n, big.mark = ","), "Recorded discharge outcome")
  })
  
  output$kpi_mortality <- renderUI({
    d <- filtered_data()
    rate <- safe_percent(sum(d$mortality == 1, na.rm = TRUE), nrow(d))
    make_kpi("In-hospital mortality", paste0(round(rate, 2), "%"), "Deaths / admissions")
  })
  
  output$kpi_lbw <- renderUI({
    d <- filtered_data()
    rate <- safe_percent(
      sum(as.character(d$low_birth_weight) %in% c("Yes", "1", "TRUE"), na.rm = TRUE),
      sum(!is.na(d$low_birth_weight))
    )
    make_kpi("Low birth weight", paste0(round(rate, 2), "%"), "Among records with status")
  })
  
  output$kpi_preterm <- renderUI({
    d <- filtered_data()
    rate <- safe_percent(
      sum(as.character(d$preterm_birth) %in% c("Yes", "1", "TRUE"), na.rm = TRUE),
      sum(!is.na(d$preterm_birth))
    )
    make_kpi("Preterm birth", paste0(round(rate, 2), "%"), "Among records with status")
  })
  
  output$kpi_los <- renderUI({
    d <- filtered_data()
    avg <- mean(d$length_of_stay_days, na.rm = TRUE)
    make_kpi("Average length of stay", ifelse(is.nan(avg), "N/A", paste0(round(avg, 1), " days")), "Hospital admission")
  })
  
  output$overview_trend <- renderPlotly({
    d <- filtered_data() %>%
      filter(!is.na(admission_month)) %>%
      count(admission_month)
    
    p <- ggplot(d, aes(admission_month, n)) +
      geom_line(color = "#F28C28", linewidth = 1.2) +
      geom_point(color = "#10243A", size = 2) +
      labs(title = "Monthly admission trends", x = "Month", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$overview_diagnosis <- renderPlotly({
    d <- filtered_data() %>%
      count(primary_diagnosis, sort = TRUE) %>%
      slice_head(n = 10)
    
    p <- ggplot(d, aes(reorder(primary_diagnosis, n), n)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Top 10 recorded primary diagnoses", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$overview_outcomes <- renderPlotly({
    
    d <- filtered_data() %>%
      count(discharge_outcome, name = "n") %>%
      filter(!is.na(discharge_outcome), n > 0)
    
    validate(
      need(
        nrow(d) > 0,
        "No discharge-outcome records are available for the selected filters."
      )
    )
    
    plotly::plot_ly(
      data = d,
      labels = ~discharge_outcome,
      values = ~n,
      type = "pie",
      rotation = 125,
      direction = "clockwise",
      textposition = "outside",
      textinfo = "label+percent",
      automargin = TRUE,
      hovertemplate = "%{label}<br>Admissions: %{value}<br>Share: %{percent}<extra></extra>"
    ) %>% 
      plotly::layout(
        title = list(text = "Discharge outcome distribution"),
        showlegend = TRUE,
        margin = list(l = 30, r = 30, b = 70, t = 60)
      )
  })
  
  output$overview_county <- renderPlotly({
    d <- filtered_data() %>%
      count(county, sort = TRUE)
    
    p <- ggplot(d, aes(reorder(county, n), n)) +
      geom_col(fill = "#F28C28") +
      coord_flip() +
      labs(title = "Admissions by county", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$overview_facility <- renderDT({
    d <- filtered_data() %>%
      group_by(facility_name) %>%
      summarise(
        Admissions = n(),
        Deaths = sum(mortality == 1, na.rm = TRUE),
        Mortality_percent = round(safe_percent(Deaths, Admissions), 2),
        Mean_LOS = round(mean(length_of_stay_days, na.rm = TRUE), 2),
        .groups = "drop"
      ) %>%
      arrange(desc(Admissions))
    
    datatable(d, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  ## Page 2: Maternal health
  
  output$maternal_age <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(maternal_age_years))
    
    p <- ggplot(d, aes(maternal_age_years)) +
      geom_histogram(bins = 20, fill = "#F28C28", color = "white") +
      labs(title = "Maternal age distribution", x = "Maternal age (years)", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$maternal_education <- renderPlotly({
    d <- filtered_data() %>% count(maternal_education)
    
    p <- ggplot(d, aes(reorder(maternal_education, n), n)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Maternal education", x = "", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$maternal_parity <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(maternal_parity))
    
    p <- ggplot(d, aes(maternal_parity)) +
      geom_histogram(binwidth = 1, fill = "#F28C28", color = "white") +
      labs(title = "Maternal parity distribution", x = "Parity", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$maternal_anc <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(maternal_anc_visits))
    
    p <- ggplot(d, aes(maternal_anc_visits)) +
      geom_histogram(binwidth = 1, fill = "#10243A", color = "white") +
      labs(title = "Antenatal care attendance", x = "ANC visits", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$maternal_hiv <- renderPlotly({
    d <- filtered_data() %>% count(maternal_hiv_status)
    
    p <- ggplot(d, aes(maternal_hiv_status, n, fill = maternal_hiv_status)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Recorded maternal HIV status", x = "", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$maternal_outcomes <- renderPlotly({
    d <- filtered_data() %>%
      filter(!is.na(maternal_education)) %>%
      group_by(maternal_education) %>%
      summarise(
        Mortality_percent = safe_percent(sum(mortality == 1), n()),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(reorder(maternal_education, Mortality_percent), Mortality_percent)) +
      geom_col(fill = "#F28C28") +
      coord_flip() +
      labs(title = "In-hospital mortality by maternal education", x = "", y = "Mortality (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$maternal_neonatal_mortality <- renderPlotly({
    d <- filtered_data() %>%
      filter(age_days <= 28, !is.na(maternal_hiv_status)) %>%
      group_by(maternal_hiv_status) %>%
      summarise(
        Neonatal_deaths = sum(mortality == 1),
        Neonatal_admissions = n(),
        Mortality_percent = safe_percent(Neonatal_deaths, Neonatal_admissions),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(maternal_hiv_status, Mortality_percent)) +
      geom_col(fill = "#10243A") +
      labs(title = "Neonatal in-hospital mortality by maternal HIV status",
           x = "Maternal HIV status", y = "Mortality (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 3: Birth outcomes
  
  output$birth_weight <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(birth_weight_kg))
    
    p <- ggplot(d, aes(birth_weight_kg)) +
      geom_histogram(bins = 25, fill = "#F28C28", color = "white") +
      labs(title = "Birth weight distribution", x = "Birth weight (kg)", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$gestational_age <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(gestational_age_weeks))
    
    p <- ggplot(d, aes(gestational_age_weeks)) +
      geom_histogram(bins = 20, fill = "#10243A", color = "white") +
      labs(title = "Gestational age distribution", x = "Gestational age (weeks)", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$birth_lbw <- renderPlotly({
    d <- filtered_data() %>% count(low_birth_weight)
    
    p <- ggplot(d, aes(low_birth_weight, n, fill = low_birth_weight)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Low birth weight classification", x = "Low birth weight", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$birth_preterm <- renderPlotly({
    d <- filtered_data() %>% count(preterm_birth)
    
    p <- ggplot(d, aes(preterm_birth, n, fill = preterm_birth)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Preterm birth classification", x = "Preterm birth", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$birth_delivery <- renderPlotly({
    d <- filtered_data() %>% count(mode_of_delivery)
    
    p <- ggplot(d, aes(mode_of_delivery, n)) +
      geom_col(fill = "#F28C28") +
      labs(title = "Mode of delivery", x = "", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$birth_place <- renderPlotly({
    d <- filtered_data() %>% count(place_of_birth)
    
    p <- ggplot(d, aes(place_of_birth, n)) +
      geom_col(fill = "#10243A") +
      labs(title = "Place of birth", x = "", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$birth_apgar <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(apgar_score_5min))
    
    p <- ggplot(d, aes(apgar_score_5min)) +
      geom_histogram(binwidth = 1, fill = "#F28C28", color = "white") +
      labs(title = "Five-minute Apgar score", x = "Apgar score", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$birth_anc_outcome <- renderPlotly({
    d <- filtered_data() %>%
      filter(!is.na(maternal_anc_visits)) %>%
      mutate(ANC_category = cut(
        maternal_anc_visits,
        breaks = c(-Inf, 0, 3, 7, Inf),
        labels = c("0 visits", "1–3 visits", "4–7 visits", "8+ visits")
      )) %>%
      group_by(ANC_category, low_birth_weight) %>%
      summarise(Records = n(), .groups = "drop")
    
    p <- ggplot(d, aes(ANC_category, Records, fill = low_birth_weight)) +
      geom_col(position = "fill") +
      labs(title = "Low birth weight by ANC attendance",
           x = "ANC attendance", y = "Proportion", fill = "Low birth weight") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 4: Neonatal health
  
  neonatal_data <- reactive({
    filtered_data() %>% filter(!is.na(age_days), age_days <= 28)
  })
  
  output$neo_admissions <- renderUI({
    d <- neonatal_data()
    make_kpi("Neonatal admissions", nrow(d), "Age 0–28 days")
  })
  
  output$neo_deaths <- renderUI({
    d <- neonatal_data()
    make_kpi("Neonatal deaths", sum(d$mortality == 1, na.rm = TRUE), "Recorded in-hospital deaths")
  })
  
  output$neo_mortality <- renderUI({
    d <- neonatal_data()
    rate <- safe_percent(sum(d$mortality == 1, na.rm = TRUE), nrow(d))
    make_kpi("Neonatal mortality", paste0(round(rate, 2), "%"), "Among neonatal admissions")
  })
  
  output$neo_los <- renderUI({
    d <- neonatal_data()
    avg <- mean(d$length_of_stay_days, na.rm = TRUE)
    make_kpi("Mean neonatal stay", ifelse(is.nan(avg), "N/A", paste0(round(avg, 1), " days")))
  })
  
  output$neo_diagnosis <- renderPlotly({
    d <- neonatal_data() %>% count(primary_diagnosis, sort = TRUE)
    
    p <- ggplot(d, aes(reorder(primary_diagnosis, n), n)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Neonatal recorded diagnoses", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$neo_outcomes <- renderPlotly({
    d <- neonatal_data() %>% 
      count(discharge_outcome)
    
    p <- ggplot(d, aes(discharge_outcome, n, fill = discharge_outcome)) +
      geom_col(show.legend = FALSE) +
      labs(
        title = "Neonatal discharge outcomes",
        x = "",
        y = "Admissions"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$neo_birthweight <- renderPlotly({
    d <- neonatal_data() %>%
      filter(!is.na(birth_weight_kg), !is.na(discharge_outcome))
    
    p <- ggplot(d, aes(discharge_outcome, birth_weight_kg, fill = discharge_outcome)) +
      geom_boxplot(show.legend = FALSE) +
      labs(title = "Birth weight by neonatal discharge outcome",
           x = "", y = "Birth weight (kg)") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$neo_gestational <- renderPlotly({
    d <- neonatal_data() %>%
      filter(!is.na(gestational_age_weeks), !is.na(discharge_outcome))
    
    p <- ggplot(d, aes(discharge_outcome, gestational_age_weeks, fill = discharge_outcome)) +
      geom_boxplot(show.legend = FALSE) +
      labs(title = "Gestational age by neonatal discharge outcome",
           x = "", y = "Gestational age (weeks)") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$neo_severity <- renderPlotly({
    d <- neonatal_data() %>% count(severity_at_admission)
    
    p <- ggplot(d, aes(severity_at_admission, n)) +
      geom_col(fill = "#F28C28") +
      labs(title = "Neonatal severity at admission", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$neo_los_plot <- renderPlotly({
    d <- neonatal_data() %>% filter(!is.na(length_of_stay_days))
    
    p <- ggplot(d, aes(length_of_stay_days)) +
      geom_histogram(bins = 20, fill = "#10243A", color = "white") +
      labs(title = "Neonatal length of stay", x = "Days", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 5: Infectious diseases
  
  output$infection_diagnosis <- renderPlotly({
    d <- filtered_data() %>% count(primary_diagnosis, sort = TRUE)
    
    p <- ggplot(d, aes(reorder(primary_diagnosis, n), n)) +
      geom_col(fill = "#F28C28") +
      coord_flip() +
      labs(title = "Recorded primary diagnoses", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$infection_age <- renderPlotly({
    d <- filtered_data() %>%
      count(age_group, primary_diagnosis)
    
    p <- ggplot(d, aes(age_group, n, fill = primary_diagnosis)) +
      geom_col(position = "stack") +
      labs(title = "Recorded diagnoses by age group", x = "Age group", y = "Admissions") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$infection_trend <- renderPlotly({
    d <- filtered_data() %>%
      filter(!is.na(admission_month)) %>%
      count(admission_month, primary_diagnosis)
    
    p <- ggplot(d, aes(admission_month, n, color = primary_diagnosis)) +
      geom_line(linewidth = 0.8) +
      labs(title = "Monthly diagnosis trends", x = "Month", y = "Admissions", color = "Diagnosis") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$infection_county <- renderPlotly({
    d <- filtered_data() %>% count(county, primary_diagnosis)
    
    p <- ggplot(d, aes(county, n, fill = primary_diagnosis)) +
      geom_col() +
      coord_flip() +
      labs(title = "Recorded diagnoses by county", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$infection_outcomes <- renderPlotly({
    d <- filtered_data() %>% count(primary_diagnosis, discharge_outcome)
    
    p <- ggplot(d, aes(primary_diagnosis, n, fill = discharge_outcome)) +
      geom_col(position = "fill") +
      coord_flip() +
      labs(title = "Discharge outcomes by recorded diagnosis",
           x = "", y = "Proportion", fill = "Outcome") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 6: Vaccination
  
  output$vaccine_distribution <- renderPlotly({
    d <- filtered_data() %>% count(vaccination_status)
    
    p <- ggplot(d, aes(vaccination_status, n, fill = vaccination_status)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Recorded vaccination status", x = "", y = "Records") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$vaccine_age <- renderPlotly({
    d <- filtered_data() %>% count(age_group, vaccination_status)
    
    p <- ggplot(d, aes(age_group, n, fill = vaccination_status)) +
      geom_col(position = "fill") +
      labs(title = "Vaccination status by age group",
           x = "Age group", y = "Proportion", fill = "Vaccination status") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$vaccine_county <- renderPlotly({
    d <- filtered_data() %>% count(county, vaccination_status)
    
    p <- ggplot(d, aes(county, n, fill = vaccination_status)) +
      geom_col(position = "fill") +
      coord_flip() +
      labs(title = "Vaccination status by county",
           x = "", y = "Proportion", fill = "Status") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$vaccine_diagnosis <- renderPlotly({
    d <- filtered_data() %>% count(primary_diagnosis, vaccination_status)
    
    p <- ggplot(d, aes(primary_diagnosis, n, fill = vaccination_status)) +
      geom_col(position = "fill") +
      coord_flip() +
      labs(title = "Vaccination status by diagnosis",
           x = "", y = "Proportion", fill = "Status") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$vaccine_outcomes <- renderPlotly({
    d <- filtered_data() %>% count(discharge_outcome, vaccination_status)
    
    p <- ggplot(d, aes(discharge_outcome, n, fill = vaccination_status)) +
      geom_col(position = "fill") +
      labs(title = "Vaccination status by discharge outcome",
           x = "Discharge outcome", y = "Proportion", fill = "Status") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 7: Healthcare access
  
  output$access_residence <- renderPlotly({
    d <- filtered_data() %>% count(residence_type)
    
    p <- ggplot(d, aes(residence_type, n)) +
      geom_col(fill = "#10243A") +
      labs(title = "Admissions by residence type", x = "", y = "Admissions") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$access_distance <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(distance_to_facility_km))
    
    p <- ggplot(d, aes(distance_to_facility_km)) +
      geom_histogram(bins = 25, fill = "#F28C28", color = "white") +
      labs(title = "Distance to facility", x = "Distance (km)", y = "Records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$access_source <- renderPlotly({
    d <- filtered_data() %>% count(admission_source)
    
    p <- ggplot(d, aes(reorder(admission_source, n), n)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Admission source", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$access_referral <- renderPlotly({
    d <- filtered_data() %>% count(referred_in)
    
    p <- ggplot(d, aes(referred_in, n, fill = referred_in)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Referral status", x = "Referred in", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$access_birthplace <- renderPlotly({
    d <- filtered_data() %>% count(place_of_birth)
    
    p <- ggplot(d, aes(place_of_birth, n)) +
      geom_col(fill = "#F28C28") +
      labs(title = "Place of birth", x = "", y = "Admissions") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$access_severity <- renderPlotly({
    d <- filtered_data() %>% count(admission_source, severity_at_admission)
    
    p <- ggplot(d, aes(admission_source, n, fill = severity_at_admission)) +
      geom_col(position = "fill") +
      labs(title = "Clinical severity by admission source",
           x = "Admission source", y = "Proportion", fill = "Severity") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$access_distance_outcome <- renderPlotly({
    d <- filtered_data() %>%
      filter(!is.na(distance_to_facility_km), !is.na(discharge_outcome))
    
    p <- ggplot(d, aes(discharge_outcome, distance_to_facility_km, fill = discharge_outcome)) +
      geom_boxplot(show.legend = FALSE) +
      labs(title = "Distance to facility by discharge outcome",
           x = "", y = "Distance (km)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 8: Hospital outcomes
  
  output$outcome_admissions <- renderUI({
    make_kpi("Total admissions", nrow(filtered_data()))
  })
  
  output$outcome_deaths <- renderUI({
    d <- filtered_data()
    make_kpi("Deaths", sum(d$mortality == 1, na.rm = TRUE))
  })
  
  output$outcome_mortality <- renderUI({
    d <- filtered_data()
    rate <- safe_percent(sum(d$mortality == 1, na.rm = TRUE), nrow(d))
    make_kpi("In-hospital mortality", paste0(round(rate, 2), "%"))
  })
  
  output$outcome_los <- renderUI({
    avg <- mean(filtered_data()$length_of_stay_days, na.rm = TRUE)
    make_kpi("Mean length of stay", ifelse(is.nan(avg), "N/A", paste0(round(avg, 1), " days")))
  })
  
  output$outcome_distribution <- renderPlotly({
    d <- filtered_data() %>% count(discharge_outcome)
    
    p <- ggplot(d, aes(discharge_outcome, n, fill = discharge_outcome)) +
      geom_col(show.legend = FALSE) +
      labs(title = "Discharge outcome distribution", x = "", y = "Admissions") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$outcome_age <- renderPlotly({
    d <- filtered_data() %>%
      group_by(age_group) %>%
      summarise(
        Mortality_percent = safe_percent(sum(mortality == 1), n()),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(age_group, Mortality_percent)) +
      geom_col(fill = "#F28C28") +
      labs(title = "In-hospital mortality by age group",
           x = "Age group", y = "Mortality (%)") +
      theme_minimal() %>% 
      theme(
        axis.text.x = element_text(
          angle = 25,
          hjust = 1,
          vjust = 1
        )
      )
    
    plotly_chart(p)
  })
  
  output$outcome_diagnosis <- renderPlotly({
    d <- filtered_data() %>%
      group_by(primary_diagnosis) %>%
      summarise(
        Mortality_percent = safe_percent(sum(mortality == 1), n()),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(reorder(primary_diagnosis, Mortality_percent), Mortality_percent)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "In-hospital mortality by diagnosis",
           x = "", y = "Mortality (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$outcome_severity <- renderPlotly({
    d <- filtered_data() %>%
      group_by(severity_at_admission) %>%
      summarise(
        Mortality_percent = safe_percent(sum(mortality == 1), n()),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(severity_at_admission, Mortality_percent)) +
      geom_col(fill = "#F28C28") +
      labs(title = "In-hospital mortality by admission severity",
           x = "Severity", y = "Mortality (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$outcome_facility <- renderPlotly({
    d <- filtered_data() %>%
      group_by(facility_name) %>%
      summarise(
        Mortality_percent = safe_percent(sum(mortality == 1), n()),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(reorder(facility_name, Mortality_percent), Mortality_percent)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "In-hospital mortality by facility",
           x = "", y = "Mortality (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$outcome_los_diagnosis <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(length_of_stay_days))
    
    p <- ggplot(d, aes(reorder(primary_diagnosis, length_of_stay_days,
                               FUN = median), length_of_stay_days)) +
      geom_boxplot(fill = "#F28C28", outlier.alpha = 0.3) +
      coord_flip() +
      labs(title = "Length of stay by diagnosis",
           x = "", y = "Length of stay (days)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$outcome_los_status <- renderPlotly({
    d <- filtered_data() %>% filter(!is.na(length_of_stay_days))
    
    p <- ggplot(d, aes(discharge_outcome, length_of_stay_days, fill = discharge_outcome)) +
      geom_boxplot(show.legend = FALSE) +
      labs(title = "Length of stay by discharge outcome",
           x = "", y = "Length of stay (days)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  ## Page 9: Geographic analysis
  
  output$geo_admissions <- renderPlotly({
    d <- filtered_data() %>% count(county, sort = TRUE)
    
    p <- ggplot(d, aes(reorder(county, n), n)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Admissions by county", x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$geo_mortality <- renderPlotly({
    d <- filtered_data() %>%
      group_by(county) %>%
      summarise(
        Mortality_percent = safe_percent(sum(mortality == 1), n()),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(reorder(county, Mortality_percent), Mortality_percent)) +
      geom_col(fill = "#F28C28") +
      coord_flip() +
      labs(title = "In-hospital mortality by county",
           x = "", y = "Mortality (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$geo_neonatal <- renderPlotly({
    d <- filtered_data() %>%
      group_by(county) %>%
      summarise(
        Neonatal_admissions = sum(age_days <= 28, na.rm = TRUE),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(reorder(county, Neonatal_admissions), Neonatal_admissions)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Neonatal admissions by county",
           x = "", y = "Admissions") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$geo_lbw <- renderPlotly({
    d <- filtered_data() %>%
      group_by(county) %>%
      summarise(
        LBW_percent = safe_percent(
          sum(as.character(low_birth_weight) %in% c("Yes", "1", "TRUE"), na.rm = TRUE),
          sum(!is.na(low_birth_weight))
        ),
        .groups = "drop"
      )
    
    p <- ggplot(d, aes(reorder(county, LBW_percent), LBW_percent)) +
      geom_col(fill = "#F28C28") +
      coord_flip() +
      labs(title = "Low birth weight by county",
           x = "", y = "Low birth weight (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$geo_county_table <- renderDT({
    d <- filtered_data() %>%
      group_by(county) %>%
      summarise(
        Admissions = n(),
        Neonatal_admissions = sum(age_days <= 28, na.rm = TRUE),
        Deaths = sum(mortality == 1, na.rm = TRUE),
        Mortality_percent = round(safe_percent(Deaths, Admissions), 2),
        .groups = "drop"
      ) %>%
      arrange(desc(Admissions))
    
    datatable(d, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$geo_facility_table <- renderDT({
    d <- filtered_data() %>%
      group_by(county, facility_name) %>%
      summarise(
        Admissions = n(),
        Deaths = sum(mortality == 1, na.rm = TRUE),
        Mortality_percent = round(safe_percent(Deaths, Admissions), 2),
        .groups = "drop"
      ) %>%
      arrange(desc(Admissions))
    
    datatable(d, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  ## Page 10: Risk factor analysis
  
  risk_data <- reactive({
    d <- filtered_data()
    outcome <- input$risk_outcome
    factor <- input$risk_factor
    
    if (outcome == "mortality") {
      d$risk_outcome_value <- factor(d$mortality, levels = c(0, 1))
    } else if (outcome == "low_birth_weight") {
      d$risk_outcome_value <- factor(
        ifelse(as.character(d$low_birth_weight) %in% c("Yes", "1", "TRUE"), 1,
               ifelse(as.character(d$low_birth_weight) %in% c("No", "0", "FALSE"), 0, NA)),
        levels = c(0, 1)
      )
    } else if (outcome == "preterm_birth") {
      d$risk_outcome_value <- factor(
        ifelse(as.character(d$preterm_birth) %in% c("Yes", "1", "TRUE"), 1,
               ifelse(as.character(d$preterm_birth) %in% c("No", "0", "FALSE"), 0, NA)),
        levels = c(0, 1)
      )
    } else {
      d$risk_outcome_value <- factor(d$prolonged_stay, levels = c(0, 1))
    }
    
    d
  })
  
  output$risk_plot <- renderPlotly({
    d <- risk_data()
    factor <- input$risk_factor
    
    d <- d %>% filter(!is.na(.data[[factor]]), !is.na(risk_outcome_value))
    
    if (is.numeric(d[[factor]])) {
      p <- ggplot(d, aes(x = .data[[factor]], fill = risk_outcome_value)) +
        geom_histogram(position = "identity", alpha = 0.5, bins = 20) +
        labs(title = "Selected outcome by explanatory variable",
             x = factor, y = "Records", fill = "Outcome") +
        theme_minimal()
    } else {
      plot_data <- d %>%
        count(.data[[factor]], risk_outcome_value)
      
      p <- ggplot(plot_data, aes(x = .data[[factor]], y = n, fill = risk_outcome_value)) +
        geom_col(position = "fill") +
        labs(title = "Outcome distribution by explanatory variable",
             x = factor, y = "Proportion", fill = "Outcome") +
        theme_minimal()
    }
    
    plotly_chart(p)
  })
  
  output$risk_table <- renderDT({
    d <- risk_data()
    factor <- input$risk_factor
    
    result <- d %>%
      filter(!is.na(.data[[factor]]), !is.na(risk_outcome_value)) %>%
      count(.data[[factor]], risk_outcome_value, name = "Records")
    
    datatable(result, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  ## Page 11: Statistical modelling
  
  model_result <- eventReactive(input$fit_model, {
    
    d <- filtered_data()
    outcome <- input$model_outcome
    predictors <- input$model_predictors
    validate(
      need(length(predictors) > 0, "Select at least one explanatory variable.")
    )
    
    if (outcome == "mortality") {
      d$model_y <- d$mortality
    } else if (outcome == "low_birth_weight") {
      d$model_y <- ifelse(
        as.character(d$low_birth_weight) %in% c("Yes", "1", "TRUE"), 1,
        ifelse(as.character(d$low_birth_weight) %in% c("No", "0", "FALSE"), 0, NA)
      )
    } else if (outcome == "preterm_birth") {
      d$model_y <- ifelse(
        as.character(d$preterm_birth) %in% c("Yes", "1", "TRUE"), 1,
        ifelse(as.character(d$preterm_birth) %in% c("No", "0", "FALSE"), 0, NA)
      )
    } else {
      d$model_y <- d$prolonged_stay
    }
    
    model_vars <- c("model_y", predictors)
    
    if (isTRUE(input$include_facility)) {
      model_vars <- c(model_vars, "facility_name")
    }
    
    model_data <- d %>%
      dplyr::select(all_of(model_vars)) %>%
      dplyr::filter(complete.cases(.))
    
    validate(
      need(nrow(model_data) >= 30, "At least 30 complete observations are required."),
      need(length(unique(model_data$model_y)) == 2,
           "The selected outcome must contain both outcome categories.")
    )
    
    for (v in predictors) {
      if (is.character(model_data[[v]])) {
        model_data[[v]] <- as.factor(model_data[[v]])
      }
    }
    
    if ("facility_name" %in% names(model_data)) {
      model_data$facility_name <- as.factor(model_data$facility_name)
    }
    
    formula_text <- paste(
      "model_y ~",
      paste(predictors, collapse = " + ")
    )
    
    fixed_formula <- as.formula(formula_text)
    
    fit <- glm(
      fixed_formula,
      data = model_data,
      family = binomial()
    )
    
    mixed_fit <- NULL
    
    if (isTRUE(input$include_facility) &&
        length(unique(model_data$facility_name)) > 1) {
      
      mixed_formula <- as.formula(
        paste(formula_text, "+ (1 | facility_name)")
      )
      
      mixed_fit <- tryCatch(
        glmer(
          mixed_formula,
          data = model_data,
          family = binomial(),
          control = glmerControl(
            optimizer = "bobyqa",
            optCtrl = list(maxfun = 100000)
          )
        ),
        error = function(e) NULL
      )
    }
    
    list(
      fit = fit,
      mixed_fit = mixed_fit,
      model_data = model_data,
      predictors = predictors,
      outcome = outcome
    )
  })
  
  output$model_status <- renderPrint({
    result <- model_result()
    cat("Outcome:", result$outcome, "\n")
    cat("Complete observations:", nrow(result$model_data), "\n")
    cat("Explanatory variables:", paste(result$predictors, collapse = ", "), "\n")
    cat("Model: Binary logistic regression\n")
    if (!is.null(result$mixed_fit)) {
      cat("Additional model: Mixed-effects logistic regression\n")
    }
    if (is.null(result$mixed_fit) && isTRUE(input$include_facility)) {
      cat("Mixed-effects model could not be fitted. Review facility variation and model data.\n")
    }
  })
  
  output$model_results <- renderDT({
    result <- model_result()
    
    model_table <- broom::tidy(
      result$fit,
      conf.int = TRUE,
      exponentiate = TRUE
    ) %>%
      mutate(
        across(
          c(estimate, conf.low, conf.high, p.value),
          ~ round(.x, 4)
        )
      ) %>%
      rename(
        Term = term,
        Odds_Ratio = estimate,
        CI_lower = conf.low,
        CI_upper = conf.high,
        P_value = p.value
      )
    
    datatable(model_table, options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$model_forest <- renderPlotly({
    result <- model_result()
    
    forest_data <- broom::tidy(
      result$fit,
      conf.int = TRUE,
      exponentiate = TRUE
    ) %>%
      filter(term != "(Intercept)")
    
    p <- ggplot(
      forest_data,
      aes(x = estimate, y = reorder(term, estimate))
    ) +
      geom_point(size = 3, color = "#F28C28") +
      geom_errorbarh(
        aes(xmin = conf.low, xmax = conf.high),
        height = 0.2
      ) +
      geom_vline(xintercept = 1, linetype = "dashed") +
      scale_x_log10() +
      labs(
        title = "Adjusted odds ratios",
        x = "Odds ratio (log scale)",
        y = "Model term"
      ) +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$model_diagnostics <- renderPrint({
    result <- model_result()
    fit <- result$fit
    
    cat("AIC:", AIC(fit), "\n")
    cat("Null deviance:", fit$null.deviance, "\n")
    cat("Residual deviance:", fit$deviance, "\n")
    cat("Degrees of freedom:", fit$df.residual, "\n")
    
    cat("\nMulticollinearity assessment:\n")
    
    vif_result <- tryCatch(
      car::vif(fit),
      error = function(e) "VIF could not be calculated for this model."
    )
    
    print(vif_result)
    
    if (!is.null(result$mixed_fit)) {
      cat("\nMixed-effects model summary:\n")
      print(summary(result$mixed_fit))
    }
    
    cat("\nInterpretation note:\n")
    cat("Assess model specification, sparse categories, separation, influential observations and calibration before interpreting estimates.\n")
  })
  
  ## Page 12: Predictive analytics
  
  prediction_result <- eventReactive(input$train_model, {
    
    d <- filtered_data()
    outcome <- input$prediction_outcome
    
    ## Define the prediction outcome
    if (outcome == "mortality") {
      
      d$target <- d$mortality
      
    } else if (outcome == "low_birth_weight") {
      
      d$target <- ifelse(
        as.character(d$low_birth_weight) %in% c("Yes", "1", "TRUE"), 1,
        ifelse(as.character(d$low_birth_weight) %in% c("No", "0", "FALSE"), 0, NA)
      )
      
    } else if (outcome == "preterm_birth") {
      
      d$target <- ifelse(
        as.character(d$preterm_birth) %in% c("Yes", "1", "TRUE"), 1,
        ifelse(as.character(d$preterm_birth) %in% c("No", "0", "FALSE"), 0, NA)
      )
      
    } else {
      
      d$target <- d$prolonged_stay
      
    }
    
    ## Define predictor variables
    predictors <- c(
      "maternal_age_years",
      "maternal_education",
      "maternal_parity",
      "maternal_anc_visits",
      "maternal_hiv_status",
      "gestational_age_weeks",
      "birth_weight_kg",
      "apgar_score_5min",
      "severity_at_admission",
      "residence_type",
      "referred_in"
    )
    
    ## Prepare modelling dataset
    model_data <- d %>%
      dplyr::select(target, dplyr::all_of(predictors)) %>%
      dplyr::filter(complete.cases(.))
    
    model_data$target <- as.character(model_data$target)
    model_data$target <- factor(model_data$target, levels = c("0", "1"))
    
    model_data <- model_data %>%
      dplyr::filter(!is.na(target))
    
    validate(
      need(nrow(model_data) >= 100,
           "At least 100 complete records are required."),
      need(length(unique(model_data$target)) == 2,
           "The target must contain both classes."),
      need(min(table(model_data$target)) >= 10,
           "Each target class must have at least 10 records.")
    )
    
    ## Split data into training and testing datasets
    set.seed(2026)
    
    train_index <- unlist(
      lapply(
        split(seq_len(nrow(model_data)), model_data$target),
        function(x) {
          sample(
            x,
            max(1, floor(length(x) * input$prediction_split / 100))
          )
        }
      )
    )
    
    train <- model_data[train_index, , drop = FALSE]
    test <- model_data[-train_index, , drop = FALSE]
    
    validate(
      need(nrow(test) > 0,
           "The test dataset is empty."),
      need(length(unique(test$target)) == 2,
           "Both target classes must occur in the test dataset."),
      need(all(table(train$target) >= 2),
           "Each training class must contain at least two observations.")
    )
    
    ## Remove predictors with no variation in the training data
    predictors_used <- predictors[
      vapply(
        train[, predictors, drop = FALSE],
        function(x) length(unique(x)) > 1,
        logical(1)
      )
    ]
    
    validate(
      need(length(predictors_used) > 0,
           "No usable predictors remain in the training dataset.")
    )
    
    train <- train[, c("target", predictors_used), drop = FALSE]
    test <- test[, c("target", predictors_used), drop = FALSE]
    
    ## Remove unused factor levels and align test factor levels
    for (variable in predictors_used) {
      
      if (is.factor(train[[variable]]) || is.character(train[[variable]])) {
        
        train[[variable]] <- droplevels(as.factor(train[[variable]]))
        
        test[[variable]] <- factor(
          test[[variable]],
          levels = levels(train[[variable]])
        )
        
      }
      
    }
    
    ## Remove test observations with unseen factor levels
    test <- test[complete.cases(test), , drop = FALSE]
    
    validate(
      need(nrow(test) > 0,
           "No valid test observations remain after factor-level checking."),
      need(length(unique(test$target)) == 2,
           "Both target classes must remain in the test dataset.")
    )
    
    algorithm <- input$prediction_algorithm
    
    ## Fit selected prediction algorithm
    if (algorithm == "Logistic Regression") {
      
      fit <- glm(
        target ~ .,
        data = train,
        family = binomial()
      )
      
      ## Training and test probabilities
      train_probability <- predict(
        fit,
        newdata = train,
        type = "response"
      )
      
      probability <- predict(
        fit,
        newdata = test,
        type = "response"
      )
      
      ## Logistic regression variable importance
      importance <- broom::tidy(fit) %>%
        dplyr::filter(term != "(Intercept)") %>%
        dplyr::transmute(
          Variable = term,
          Importance = abs(estimate)
        )
      
    } else {
      
      fit <- randomForest::randomForest(
        target ~ .,
        data = train,
        ntree = 300,
        importance = TRUE
      )
      
      ## Training and test probabilities
      train_probability <- predict(
        fit,
        newdata = train,
        type = "prob"
      )[, "1"]
      
      probability <- predict(
        fit,
        newdata = test,
        type = "prob"
      )[, "1"]
      
      ## Random Forest variable importance
      importance_values <- randomForest::importance(fit)
      
      importance <- data.frame(
        Variable = rownames(importance_values),
        Importance = importance_values[, 1],
        row.names = NULL
      )
      
    }
    
    ## Select classification threshold using training data only
    threshold_data <- pROC::roc(
      response = train$target,
      predictor = as.numeric(train_probability),
      levels = c("0", "1"),
      direction = "<",
      quiet = TRUE
    )
    
    threshold_result <- pROC::coords(
      threshold_data,
      x = "best",
      best.method = "youden",
      ret = "threshold"
    )
    
    optimal_threshold <- as.numeric(threshold_result[1])
    
    ## Classify test observations
    predicted <- ifelse(
      probability >= optimal_threshold,
      1,
      0
    )
    
    ## Extract actual outcomes
    actual <- as.numeric(as.character(test$target))
    
    predicted_factor <- factor(
      predicted,
      levels = c(0, 1)
    )
    
    actual_factor <- factor(
      actual,
      levels = c(0, 1)
    )
    
    ## Confusion matrix
    cm <- table(
      Actual = actual_factor,
      Predicted = predicted_factor
    )
    
    ## Calculate classification metrics
    accuracy <- mean(predicted == actual)
    
    sensitivity <- if (sum(actual == 1) > 0) {
      sum(predicted == 1 & actual == 1) / sum(actual == 1)
    } else {
      NA_real_
    }
    
    specificity <- if (sum(actual == 0) > 0) {
      sum(predicted == 0 & actual == 0) / sum(actual == 0)
    } else {
      NA_real_
    }
    
    ## ROC curve and AUC
    roc_result <- pROC::roc(
      response = actual,
      predictor = as.numeric(probability),
      levels = c(0, 1),
      direction = "<",
      quiet = TRUE
    )
    
    auc_value <- as.numeric(pROC::auc(roc_result))
    
    ## Return model results
    list(
      fit = fit,
      test = test,
      probability = probability,
      actual = actual,
      predicted = predicted,
      confusion = cm,
      accuracy = accuracy,
      sensitivity = sensitivity,
      specificity = specificity,
      auc = auc_value,
      roc = roc_result,
      importance = importance,
      algorithm = algorithm,
      threshold = optimal_threshold
    )
    
  })
  
  output$prediction_status <- renderPrint({
    result <- prediction_result()
    
    cat("Algorithm:", result$algorithm, "\n")
    cat("Test observations:", nrow(result$test), "\n")
    cat("AUC:", round(result$auc, 4), "\n")
    cat("Accuracy:", round(result$accuracy, 4), "\n")
    cat("Sensitivity:", round(result$sensitivity, 4), "\n")
    cat("Specificity:", round(result$specificity, 4), "\n")
    cat("\nThreshold used: 0.50\n")
  })
  
  output$prediction_roc <- renderPlotly({
    result <- prediction_result()
    
    roc_data <- data.frame(
      Specificity = result$roc$specificities,
      Sensitivity = result$roc$sensitivities
    )
    
    p <- ggplot(roc_data, aes(1 - Specificity, Sensitivity)) +
      geom_line(color = "#F28C28", linewidth = 1.2) +
      geom_abline(linetype = "dashed") +
      coord_equal() +
      labs(
        title = paste0("ROC curve (AUC = ", round(result$auc, 3), ")"),
        x = "1 - Specificity",
        y = "Sensitivity"
      ) +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$prediction_importance <- renderPlotly({
    result <- prediction_result()
    
    importance <- result$importance %>%
      arrange(desc(Importance)) %>%
      slice_head(n = 15)
    
    p <- ggplot(importance, aes(reorder(Variable, Importance), Importance)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Model variable importance",
           x = "", y = "Importance") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$prediction_metrics <- renderDT({
    result <- prediction_result()
    
    metrics <- data.frame(
      Metric = c("AUC", "Accuracy", "Sensitivity", "Specificity"),
      Value = round(
        c(
          result$auc,
          result$accuracy,
          result$sensitivity,
          result$specificity
        ),
        4
      )
    )
    
    datatable(metrics, options = list(dom = "t"))
  })
  
  output$prediction_confusion <- renderTable({
    prediction_result()$confusion
  }, rownames = TRUE)
  
  ## Page 13: Data explorer
  
  output$data_table <- renderDT({
    datatable(
      filtered_data(),
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  output$data_summary <- renderDT({
    d <- filtered_data()
    
    summary_table <- data.frame(
      Variable = names(d),
      Type = sapply(d, function(x) class(x)[1]),
      Missing = sapply(d, function(x) sum(is.na(x))),
      Complete = sapply(d, function(x) sum(!is.na(x))),
      Unique_values = sapply(d, function(x) length(unique(x[!is.na(x)])))
    )
    
    datatable(summary_table, options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$download_filtered <- downloadHandler(
    filename = function() {
      paste0("kenya_mnch_filtered_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE, na = "")
    }
  )
  
  ## Page 14: Data quality
  
  output$quality_records <- renderUI({
    make_kpi("Records assessed", nrow(data))
  })
  
  output$quality_missing <- renderUI({
    missing_total <- sum(is.na(data))
    make_kpi("Missing cells", format(missing_total, big.mark = ","))
  })
  
  output$quality_duplicates <- renderUI({
    duplicates <- sum(duplicated(data$record_id))
    make_kpi("Duplicate IDs", duplicates)
  })
  
  output$quality_completeness <- renderUI({
    completeness <- 100 * sum(!is.na(data)) / length(data)
    make_kpi("Data completeness", paste0(round(completeness, 2), "%"))
  })
  
  output$quality_missing_plot <- renderPlotly({
    missing_data <- data.frame(
      Variable = names(data),
      Missing = sapply(data, function(x) sum(is.na(x)))
    ) %>%
      arrange(desc(Missing)) %>%
      slice_head(n = 20)
    
    p <- ggplot(missing_data, aes(reorder(Variable, Missing), Missing)) +
      geom_col(fill = "#F28C28") +
      coord_flip() +
      labs(title = "Variables with highest missingness",
           x = "", y = "Missing records") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$quality_completeness_plot <- renderPlotly({
    completeness_data <- data.frame(
      Variable = names(data),
      Completeness = sapply(data, function(x) mean(!is.na(x)) * 100)
    ) %>%
      arrange(Completeness)
    
    p <- ggplot(completeness_data, aes(reorder(Variable, Completeness), Completeness)) +
      geom_col(fill = "#10243A") +
      coord_flip() +
      labs(title = "Variable-level data completeness",
           x = "", y = "Completeness (%)") +
      theme_minimal()
    
    plotly_chart(p)
  })
  
  output$quality_validation <- renderDT({
    
    checks <- data.frame(
      Validation = c(
        "Duplicate record IDs",
        "Missing record IDs",
        "Missing admission dates",
        "Discharge before admission",
        "Negative age in days",
        "Negative birth weight",
        "Birth weight above 6 kg",
        "Gestational age below 20 weeks",
        "Gestational age above 45 weeks",
        "Negative length of stay",
        "Negative distance to facility",
        "Apgar score below 0 or above 10",
        "Maternal age below 10 or above 60"
      ),
      
      Invalid_records = c(
        sum(duplicated(data$record_id), na.rm = TRUE),
        sum(is.na(data$record_id)),
        sum(is.na(data$admission_date)),
        sum(
          !is.na(data$admission_date) &
            !is.na(data$discharge_date) &
            data$discharge_date < data$admission_date
        ),
        sum(data$age_days < 0, na.rm = TRUE),
        sum(data$birth_weight_kg < 0, na.rm = TRUE),
        sum(data$birth_weight_kg > 6, na.rm = TRUE),
        sum(data$gestational_age_weeks < 20, na.rm = TRUE),
        sum(data$gestational_age_weeks > 45, na.rm = TRUE),
        sum(data$length_of_stay_days < 0, na.rm = TRUE),
        sum(data$distance_to_facility_km < 0, na.rm = TRUE),
        sum(
          data$apgar_score_5min < 0 |
            data$apgar_score_5min > 10,
          na.rm = TRUE
        ),
        sum(
          data$maternal_age_years < 10 |
            data$maternal_age_years > 60,
          na.rm = TRUE
        )
      )
    )
    
    checks$Status <- ifelse(
      checks$Invalid_records == 0,
      "No flagged records",
      "Review required"
    )
    
    datatable(checks, options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$quality_missing_table <- renderDT({
    missing_data <- data.frame(
      Variable = names(data),
      Missing_records = sapply(data, function(x) sum(is.na(x))),
      Missing_percent = round(
        sapply(data, function(x) mean(is.na(x)) * 100),
        2
      )
    ) %>%
      arrange(desc(Missing_percent))
    
    datatable(missing_data, options = list(pageLength = 20, scrollX = TRUE))
  })
}

## 7. Run the application

shinyApp(ui = ui, server = server)
