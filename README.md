# U.S. Healthcare Expenditure and Utilization Analysis

### Predictive Modeling, Business Intelligence, and Data Visualization

## Project Overview

This project examines healthcare expenditures and healthcare service utilization using the 2022 Medical Expenditure Panel Survey (MEPS). The analysis investigates relationships between demographic characteristics, insurance coverage, socioeconomic factors, healthcare utilization, and total healthcare expenditures.

The project combines statistical analysis, machine learning, and interactive data visualization to identify expenditure patterns and provide insights that can inform healthcare organizations' strategic planning and decision-making.

Developed through two academic projects completed in Fall 2026, this repository integrates business intelligence, predictive modeling, and data storytelling into a comprehensive healthcare analytics project.

## Business Objectives

- Identify factors associated with higher healthcare expenditures.
- Examine expenditure differences across demographic and insurance coverage groups.
- Analyze relationships between healthcare service utilization and expenditures.
- Develop and evaluate predictive models for healthcare expenditures.
- Communicate analytical findings through an interactive business intelligence dashboard.
- Provide recommendations to support further investigation, resource planning, and healthcare decision-making.

## Dataset

The dataset was obtained from the Agency for Healthcare Research and Quality (AHRQ) through the 2022 Medical Expenditure Panel Survey (MEPS).

- **Dataset:** HC-243: 2022 Full Year Consolidated Data File
- **Original sample size:** 22,431 respondents
- **Unit of analysis:** Individual survey respondents
- **Target variable:** Total healthcare expenditures
- **Data source:** [AHRQ Medical Expenditure Panel Survey](https://meps.ahrq.gov/mepsweb/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243)

Selected variables include age, sex, race and ethnicity, geographic region, family income, insurance coverage, health status, hospital discharges, office-based visits, emergency room visits, outpatient visits, dental visits, and prescription fills.

## Tools and Technologies

- **R and RStudio:** Data preparation, statistical analysis, predictive modeling, and model evaluation.
- **Tableau:** Interactive dashboard development, exploratory visualization, and business intelligence.
- **Microsoft Excel:** Dataset preparation and inspection.
- **Microsoft PowerPoint:** Presentation of analytical findings and business recommendations.

## Analytical Methodology

### Data Preparation and Exploratory Analysis

- Data cleaning and missing-value handling
- Variable selection and categorization
- Descriptive statistical analysis
- Outlier identification
- Expenditure distribution and skewness analysis
- Exploratory data visualization

### Statistical Analysis and Predictive Modeling

- Regression analysis
- Random forest regression
- Feature selection
- Target variable transformation
- Model validation and performance evaluation
- Variable importance analysis

### Business Intelligence and Visualization

An interactive Tableau dashboard was developed to explore healthcare expenditure and utilization patterns across multiple demographic and healthcare-related dimensions.

The dashboard includes key performance indicators, average and median expenditure comparisons, hospital discharge analysis, healthcare utilization visualizations, and interactive demographic filters.

## Model Performance

The selected random forest model used 300 decision trees and 14 predictors, with 22,050 eligible respondents available for modeling.

| Evaluation Metric | Result |
|---|---:|
| R² — Log-transformed scale | 86.6% |
| R² — Original dollar scale | 29.1% |
| Mean Absolute Error (MAE) | $4,425 |
| Root Mean Squared Error (RMSE) | $15,168 |

The model captured substantial variation in log-transformed expenditures but demonstrated more limited predictive performance when evaluated in actual dollars. High-cost cases and the highly skewed distribution of healthcare expenditures remain important modeling challenges.

## Key Findings

- Healthcare expenditures are highly right-skewed, with a relatively small proportion of respondents accounting for exceptionally high expenditures.
- Healthcare utilization measures, including prescription fills and office-based visits, are associated with healthcare expenditures.
- Average expenditures can be heavily influenced by high-cost cases, making median expenditures an important complementary measure.
- Predicting exact healthcare expenditures remains challenging because individual healthcare needs, treatment complexity, and service utilization vary considerably.

## Business Recommendations

Healthcare organizations should investigate high-cost cases and service utilization patterns to better understand the factors associated with elevated expenditures.

Monitoring both average and median expenditures can provide a more balanced understanding of expenditure patterns. Additional investigation into treatment complexity, patient characteristics, and service demand may help inform resource planning and operational decisions.

The findings should serve as a starting point for further analysis using organization-specific data rather than as direct evidence of local healthcare costs, hospital revenues, or profitability.

## Project Deliverables

- Interactive Tableau dashboard
- Business intelligence presentation
- Statistical analysis and predictive modeling presentation
- Comprehensive analytical report
- R scripts and supporting documentation

## Limitations

The dataset contains national survey data rather than records from a specific healthcare organization. Healthcare expenditures should not be interpreted as hospital revenue or profit.

The analysis examines associations rather than establishing causal relationships. Additionally, models incorporating same-year healthcare utilization are intended to estimate expenditures within the observed period and should not be interpreted as validated forecasts of future patient expenditures.

## Academic Background

This project integrates work completed as part of the Data Management and Analysis degree program:

- **MKTG462:** Business intelligence and data visualization project
- **DATA485:** Healthcare analytics capstone project

The DATA485 capstone was developed within the context of Cascadia Health Alliance, a hypothetical healthcare organization.

## Acknowledgments

Data provided by the Agency for Healthcare Research and Quality (AHRQ) through the Medical Expenditure Panel Survey (MEPS).
