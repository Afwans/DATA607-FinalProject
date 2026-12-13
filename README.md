# The Relationship Between Mortgage Interest Rates and U.S. Housing Prices

### A Data-Driven Analysis (2000-2025)

![R](https://img.shields.io/badge/Language-R-276DC3)
![Shiny](https://img.shields.io/badge/Dashboard-Shiny-blue)
![Data Science](https://img.shields.io/badge/Project-Data%20Science-teal)
![Status](https://img.shields.io/badge/Analysis-Completed-success)

## Author

**Mohd Afwan Shaikh**

- CUNY School of Professional Studies
- Master of Science in Data Science
- DATA 607: Data Science in Context
- Fall 2026

## Project Overview

This project investigates the relationship between mortgage
interest rates, U.S. housing values, and housing affordability
from 2000 through 2025.

Using economic data from the Federal Reserve Economic Data
(FRED) API and housing data from Zillow, the project examines
whether rising mortgage rates are associated with slower
housing value growth, whether these relationships appear
after a delay, and how borrowing costs affect affordability.

The final analytical dataset contains 310 monthly observations
covering March 2000 through December 2025.

## Research Questions

1. Are higher mortgage rates associated with slower housing
   value growth?
2. Does the housing market respond to mortgage rate changes
   after a delay?
3. How do inflation, unemployment, housing construction,
   and economic periods influence these relationships?
4. How do mortgage rates affect monthly payments and
   home purchasing power?

## Data Sources

| Dataset | Source | Frequency | Acquisition |
|---|---|---|---|
| 30-Year Fixed Mortgage Rate | Freddie Mac / FRED | Weekly | JSON API |
| Zillow Home Value Index | Zillow Research | Monthly | CSV |
| Consumer Price Index | BLS / FRED | Monthly | JSON API |
| Unemployment Rate | BLS / FRED | Monthly | JSON API |
| Housing Starts | Census Bureau / FRED | Monthly | JSON API |

### Original Sources

- [Mortgage Interest Rates](https://fred.stlouisfed.org/series/MORTGAGE30US)
- [Zillow Research Data](https://www.zillow.com/research/data/)
- [Consumer Price Index](https://fred.stlouisfed.org/series/CPIAUCSL)
- [Unemployment Rate](https://fred.stlouisfed.org/series/UNRATE)
- [Housing Starts](https://fred.stlouisfed.org/series/HOUST)

## Methodology

The project follows the OSEMN data science framework.

| Stage | Description |
|---|---|
| Obtain | Collect economic and housing data from APIs and CSV files |
| Scrub | Clean, transform, validate, and combine datasets |
| Explore | Analyze historical trends and descriptive statistics |
| Model | Perform regression and time-series analysis |
| Interpret | Evaluate findings and housing affordability |

### Statistical Techniques

- Descriptive statistics
- Pearson and Spearman correlation
- Multiple linear regression
- Newey-West HAC standard errors
- Lagged regression analysis
- Distributed lag modeling
- Holm multiple-testing correction
- Stationarity testing
- Multicollinearity analysis
- Chronological holdout validation
- Mortgage payment decomposition

## Key Findings

| Metric | Result |
|---|---:|
| Monthly observations | 310 |
| Starting typical home value | $122,463 |
| Ending typical home value | $361,856 |
| Nominal home value growth | 195.5% |
| Inflation-adjusted home value growth | 55.0% |
| Mortgage payment increase, 2000-2025 | 140.9% |
| Mortgage payment increase, 2019-2025 | 95.0% |
| Purchasing power reduction, 3% to 7% mortgage rate | 36.6% |

### Research Conclusions

- Higher mortgage rates were not consistently associated
  with lower immediate housing value growth.
- Some delayed negative relationships appeared, but individual
  lag results did not survive multiple-testing correction.
- Economic conditions and model specifications influenced
  the estimated relationships.
- Higher mortgage rates substantially reduced purchasing power.
- Mortgage rates and home values both contributed to rising
  monthly financing costs.

The statistical relationships are observational and should
not be interpreted as proof of causation.

## Research Visualizations

### Historical Mortgage Rates and Housing Values

![Historical Trends](figures/03_mortgage_housing_comparison.png)

### Nominal and Inflation-Adjusted Housing Values

![Housing Values](figures/04_nominal_vs_real_home_values.png)

### Correlation Analysis

![Correlation Heatmap](figures/07_correlation_heatmap.png)

### Regression Analysis

![Regression Results](figures/09_regression_coefficients.png)

### Time-Series Analysis

![Lagged Relationships](figures/14_lag_regression_coefficients.png)

### Historical Mortgage Payments

![Mortgage Payments](figures/17_historical_mortgage_payments.png)

### Mortgage Purchasing Power

![Purchasing Power](figures/21_mortgage_purchasing_power.png)

### Mortgage Payment Decomposition

![Payment Decomposition](figures/22_payment_change_decomposition.png)

## Interactive Shiny Dashboard

**[Launch the Interactive Dashboard](https://mohdafwan.shinyapps.io/data607-housing-final-project/)**

The dashboard contains four interactive sections:

| Section | Features |
|---|---|
| Market Overview | Historical housing values, mortgage rates, monthly payments, and interactive date filtering |
| Housing Affordability | Compare any two years from 2000 to 2025, financing costs, purchasing power, and payment decomposition |
| Mortgage Calculator | Interactive mortgage payments, household income, available savings, monthly budget, and loan-term comparisons |
| Data & Methodology | Data sources, acquisition methods, preprocessing, research methodology, and project documentation |

The mortgage calculator automatically updates the monthly budget
based on household income and the selected income allocation.

Purchasing power considers both monthly payment capacity and
available down payment savings.

Detailed statistical and time-series analyses are available
in the full research report and presentation.

## Project Deliverables

- [Final Research Report - PDF](DATA607_Housing_Final_Project.pdf)
- [Final Research Report - RMarkdown](DATA607_Housing_Final_Project.Rmd)
- [Presentation - RMarkdown](DATA607_Housing_Presentation.Rmd)
- [Presentation - HTML](DATA607_Housing_Presentation.html)
- [Shiny Dashboard Source Code](app.R)
- [Research Figures](figures/)
- [Statistical Results](data/results/)

### Published Project Links

| Deliverable | Access |
|---|---|
| GitHub Repository | [View Repository](https://github.com/Afwans/DATA607-FinalProject) |
| Research Report | [View on RPubs](https://rpubs.com/AfwanS/DATA607-Housing-FinalProject) |
| Presentation | [View on RPubs](https://rpubs.com/AfwanS/DATA607-Housing-Presentation) |
| Interactive Dashboard | [Launch Shiny Application](https://mohdafwan.shinyapps.io/data607-housing-final-project/) |

## Project Structure

```text
DATA607-FinalProject/
|
|-- 01_Data_Acquisition.R
|-- 02_Data_Preprocessing.R
|-- 03_Exploratory_Analysis.R
|-- 04_Statistical_Analysis.R
|-- 05_Time_Series_Analysis.R
|-- 06_Housing_Affordability.R
|
|-- data/
|   |-- raw/
|   |-- processed/
|   |-- results/
|
|-- figures/
|
|-- app.R
|-- DATA607_Housing_Final_Project.Rmd
|-- DATA607_Housing_Final_Project.html
|-- DATA607_Housing_Final_Project.pdf
|-- DATA607_Housing_Presentation.Rmd
|-- DATA607_Housing_Presentation.html
|-- presentation_style.css
|-- DATA 607 Final Project.Rproj
|-- README.md
|-- .gitignore
```

## Technologies

- R
- RStudio
- RMarkdown
- Reveal.js
- Shiny
- Plotly
- ggplot2
- Tidyverse
- FRED API
- Git and GitHub

## Reproducing the Project

Clone the repository:

```bash
git clone https://github.com/Afwans/DATA607-FinalProject.git
cd DATA607-FinalProject
```

Install the required R packages:

```r
install.packages(c(
  "tidyverse",
  "fredr",
  "httr2",
  "jsonlite",
  "lubridate",
  "broom",
  "lmtest",
  "sandwich",
  "forecast",
  "tseries",
  "scales",
  "patchwork",
  "rmarkdown",
  "knitr",
  "kableExtra",
  "revealjs",
  "shiny",
  "bslib",
  "plotly",
  "DT"
))
```

### Data Acquisition

Obtain a free FRED API key:

https://fred.stlouisfed.org/docs/api/api_key.html

Create a local `.Renviron` file containing:

```text
FRED_API_KEY=your_api_key_here
```

Never commit your API key to GitHub.

Restart R after configuring the environment file.

### Execute the Analysis

Run the following scripts in order from the project root:

```r
source("01_Data_Acquisition.R")
source("02_Data_Preprocessing.R")
source("03_Exploratory_Analysis.R")
source("04_Statistical_Analysis.R")
source("05_Time_Series_Analysis.R")
source("06_Housing_Affordability.R")
```

Source datasets may be revised by their providers over time.

### Generate the Research Report

```r
rmarkdown::render("DATA607_Housing_Final_Project.Rmd")
```

### Generate the Presentation

```r
rmarkdown::render("DATA607_Housing_Presentation.Rmd")
```

### Launch the Dashboard

```r
shiny::runApp()
```

## Limitations

- National housing values do not capture regional differences.
- Zillow Home Value Index represents typical home values,
  rather than individual transaction prices.
- Observational regression does not establish causation.
- Time-series relationships may change across economic periods.
- Mortgage calculations exclude property taxes, insurance,
  PMI, HOA fees, and closing costs.
- Affordability estimates assume a 30-year fixed-rate mortgage
  and a 20% down payment unless otherwise specified.

## Data Attribution

All third-party datasets remain subject to their original
providers' terms and conditions.

This repository does not claim ownership of third-party data.

## Acknowledgments

This project was completed as part of DATA 607:
Data Science in Context at the CUNY School of Professional Studies.

Special acknowledgment is given to FRED, Freddie Mac,
Zillow Research, the Bureau of Labor Statistics, and the
U.S. Census Bureau for providing the underlying research data.

## Author Contact

GitHub: [Afwans](https://github.com/Afwans)

---

Academic research project | Fall 2026

## Data Availability

Government economic datasets are included in this repository.

Certain third-party raw and processed datasets are retained
locally as a precaution regarding redistribution permissions.

To regenerate these datasets, configure your FRED API key
and execute scripts 01 through 06 in order, as described in the reproduction instructions.

Historical source data may be revised by the original providers.

## PDF Generation Requirements

The PDF research report requires a LaTeX distribution
with XeLaTeX support. TinyTeX is recommended.

Install TinyTeX from the R console if needed:

```r
install.packages("tinytex")
tinytex::install_tinytex()
```

LaTeX is not required for the HTML report,
Reveal.js presentation, or Shiny dashboard.


## PDF Generation Requirements

The PDF research report requires a LaTeX distribution
with XeLaTeX support. TinyTeX is recommended.

Install TinyTeX from the R console if needed:

```r
install.packages("tinytex")
tinytex::install_tinytex()
```

LaTeX is not required for the HTML report,
Reveal.js presentation, or Shiny dashboard.

