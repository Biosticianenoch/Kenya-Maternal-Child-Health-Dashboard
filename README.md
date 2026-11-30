# Kenya Maternal, Neonatal and Child Health Intelligence Dashboard

### An Interactive R Shiny Application for Maternal, Neonatal and Child Health Analytics

<p align="center">
  <strong>Developed by Enock Bereka | Health Data Scientist</strong>
</p>

<p align="center">
  <a href="https://enochosen.shinyapps.io/kenya-mnch-intelligence-dashboard/">
    <strong>Launch Live Dashboard</strong>
  </a>
</p>

---

## 1. Project Overview

The **Kenya Maternal, Neonatal and Child Health (MNCH) Intelligence Dashboard** is an interactive data analytics and visualization application developed using R and Shiny. It provides an integrated analytical environment for exploring maternal, neonatal and child health indicators, examining health outcomes, identifying patterns, and demonstrating the application of statistical modelling and machine learning in healthcare analytics.

The dashboard brings together descriptive analytics, interactive visualizations, statistical inference and predictive modelling within a unified interface. It is designed to demonstrate how health data science can support evidence-informed interpretation, research, monitoring and healthcare decision-making.

The application covers an illustrative dataset representing health facility records from **2021–2025**, comprising 6,000 observations and 43 variables.

**Live application:** https://enochosen.shinyapps.io/kenya-mnch-intelligence-dashboard/

## 2. Dashboard Modules

The application is organized into six analytical modules.

### 2.1 Executive Overview
Provides a high-level summary of the dataset and selected MNCH indicators through interactive KPI cards, charts and summary statistics.

Key capabilities:
- Overview of maternal, neonatal and child health records.
- Summary of selected health outcomes.
- Distribution of patient and admission characteristics.
- Interactive visualization of key indicators.

### 2.2 Maternal Health Analytics
Explores maternal characteristics, antenatal care utilization and pregnancy-related indicators.

Analytical areas include:
- Maternal age distribution.
- Maternal education and parity.
- Antenatal care attendance.
- Maternal HIV status.
- Referral and place-of-birth characteristics.

### 2.3 Neonatal Health Analytics
Examines neonatal characteristics and selected birth and newborn health outcomes.

Analytical areas include:
- Gestational age and preterm birth.
- Birth weight and low birth weight.
- Apgar scores.
- Neonatal mortality.
- Neonatal admission characteristics.

### 2.4 Child Health Analytics
Explores child health characteristics, admission patterns and selected clinical outcomes.

Analytical areas include:
- Child age and sex distributions.
- Primary diagnoses.
- Clinical severity at admission.
- Vaccination status.
- Hospitalization and discharge outcomes.

### 2.5 Statistical Modelling
Provides an analytical environment for examining associations between selected explanatory variables and binary health outcomes.

Capabilities include:
- Binary logistic regression.
- Odds ratio estimation.
- Statistical significance assessment.
- Model fit evaluation.
- Optional facility-level random-intercept modelling.
- Comparative interpretation of selected predictors.

### 2.6 Predictive Analytics
Demonstrates the application of machine learning and predictive modelling to selected MNCH outcomes.

Implemented algorithms:
- Logistic Regression.
- Random Forest.

Model evaluation includes:
- Confusion matrix.
- Accuracy.
- Sensitivity.
- Specificity.
- Receiver Operating Characteristic (ROC) curve.
- Area Under the ROC Curve (AUC).
- Variable importance.

The predictive module supports analysis of selected outcomes, including mortality, low birth weight, preterm birth and prolonged hospital stay.

## 3. Key Features

- Interactive dashboard navigation.
- Dynamic filtering of health records.
- Descriptive and exploratory data analysis.
- Maternal, neonatal and child health indicator visualization.
- Statistical association modelling.
- Machine learning-based prediction.
- ROC curve and classification performance evaluation.
- Variable importance analysis.
- Interactive charts and data tables.
- Facility and demographic analysis.
- Web-based access through Shiny.

## 4. Technology Stack

The application was developed using the R programming language and the Shiny ecosystem.

| Technology | Application |
|---|---|
| R | Statistical computing and data analysis |
| Shiny | Interactive web application development |
| shinydashboard | Dashboard layout and navigation |
| dplyr | Data manipulation |
| ggplot2 | Statistical data visualization |
| plotly | Interactive visualizations |
| DT | Interactive data tables |
| randomForest | Random Forest modelling |
| pROC | ROC curve and AUC evaluation |
| broom | Statistical model output organization |

## 5. Dataset Description

The application uses an illustrative dataset structured around maternal, neonatal and child health indicators.

| Dataset characteristic | Description |
|---|---|
| Observations | 6,000 |
| Variables | 43 |
| Reporting period represented | 2021–2025 |
| Data structure | Health facility-level records |
| Analytical domains | Maternal, neonatal and child health |
| File format | CSV |

### Selected Variables

**Facility and geographical characteristics**
- Facility name
- County
- Subcounty
- Residence type
- Distance to facility
- Admission source

**Maternal characteristics**
- Maternal age
- Maternal education
- Maternal parity
- Antenatal care visits
- Maternal HIV status

**Pregnancy and birth characteristics**
- Gestational age
- Preterm birth
- Birth weight
- Low birth weight
- Mode of delivery
- Place of birth
- Apgar score

**Child and clinical characteristics**
- Child sex
- Age
- Primary diagnosis
- Severity at admission
- Oxygen therapy
- ICU admission
- Dehydration
- Vaccination status

**Health outcomes**
- Discharge outcome
- Mortality
- Neonatal mortality
- Under-five status
- Prolonged hospital stay
- Length of hospital stay

### Important Data Disclaimer

The dataset used in this project is illustrative/simulated and is intended for demonstrating analytical methods, dashboard development, statistical modelling and machine learning workflows.

It does not represent verified patient records, official Kenya Ministry of Health statistics, or nationally representative MNCH estimates. Findings generated from this application must not be interpreted as actual population-level health estimates or used to guide clinical decisions.

## 6. Repository Structure

```text
Kenya-Maternal-Child-Health-Dashboard/
│
├── app.R
│
├── kenya_mnch_hospital_dataset.csv
│
├── README.md
│
└── .gitignore
```

## 7. Installation and Local Deployment

You can run the dashboard locally by following these instructions.

### Prerequisites

- R (https://cran.r-project.org/)
- RStudio (https://posit.co/download/rstudio-desktop/)
- Required R packages.

### Step 1: Clone the repository

```bash
git clone https://github.com/Biosticianenoch/Kenya-Maternal-Child-Health-Dashboard.git
```

### Step 2: Navigate to the project directory

```bash
cd Kenya-Maternal-Child-Health-Dashboard
```

### Step 3: Install required packages

Run the following in R:

```r
packages <- c(
  "shiny",
  "shinydashboard",
  "dplyr",
  "ggplot2",
  "plotly",
  "DT",
  "randomForest",
  "pROC",
  "broom",
  "scales",
  "tidyr",
  "lubridate"
)

installed <- rownames(installed.packages())

for (pkg in packages) {
  if (!pkg %in% installed) {
    install.packages(pkg)
  }
}
```

Install any additional packages required by your application if they are not included above.

### Step 4: Launch the application

```r
shiny::runApp()
```

The dashboard will become available through your local web browser.

## 8. Access the Live Dashboard

The application is publicly accessible through Shiny hosting.

**Live Dashboard:**

https://enochosen.shinyapps.io/kenya-mnch-intelligence-dashboard/

## 9. Analytical and Research Applications

The dashboard demonstrates the practical application of health data science in:

- Maternal and child health indicator monitoring.
- Exploratory analysis of healthcare records.
- Identification of patterns in health outcomes.
- Investigation of factors associated with selected outcomes.
- Logistic regression modelling.
- Machine learning-based classification.
- Predictive model performance assessment.
- Data visualization for healthcare research.
- Evidence-informed public health analysis.

## 10. Limitations

- The dataset is illustrative/simulated and does not represent verified Kenyan health facility records.
- Model performance is dependent on the dataset structure, outcome distribution and selected predictors.
- Predictive performance should not be interpreted as evidence of clinical validity.
- Statistical associations do not establish causality.
- The dashboard is an analytical demonstration and is not a clinical decision-support system.

## 11. Future Development

Potential areas for further development include:

- Integration of verified and appropriately governed MNCH datasets.
- Advanced survival analysis of maternal and child health outcomes.
- Bayesian statistical modelling.
- Geospatial analysis of maternal and child health indicators.
- Advanced machine learning algorithms.
- Model calibration and external validation.
- Expanded forecasting and time-series analytics.
- Automated reporting and downloadable analytical summaries.

## 12. Author and Project Information

**Enock Bereka**  
Health Data Scientist | Epidemiologist | Biostatistician  
Founder, DataQuest Solutions

I specialize in the application of statistical computing, epidemiology, biostatistics, machine learning and data visualization to transform complex data into meaningful insights that support better decision-making.

**Professional Links**

- GitHub: https://github.com/Biosticianenoch
- LinkedIn: https://www.linkedin.com/in/enock-bereka/
- Website: https://dataquestsolutions.co.ke/
- DataQuest Solutions: https://dataquestsolutions.co.ke/

## 13. Acknowledgement

This project demonstrates the use of open-source statistical computing and interactive visualization technologies in public health analytics.

It was developed as part of the broader effort to demonstrate how data science, biostatistics and machine learning can contribute to health research, analytical capacity and evidence-informed decision-making.

---

<p align="center">
  <strong>Enock Bereka – Data Scientist</strong>
  <br>
  <em>I Teach. I Analyze. I Empower Decisions.</em>
  <br><br>
  <strong>DataQuest Solutions</strong>
  <br>
  Turning Data into Meaningful Insights.
</p>
