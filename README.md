# U.S. Healthcare Expenditure and Utilization Analysis

### Predictive Modeling, Business Intelligence, and Data Visualization

## Project Overview

This project examines healthcare expenditures and healthcare service utilization using the 2022 Medical Expenditure Panel Survey (MEPS). The analysis investigates relationships between demographic characteristics, insurance coverage, socioeconomic factors, healthcare utilization, and total healthcare expenditures.

The project combines statistical analysis, machine learning, and interactive data visualization to identify expenditure patterns and provide insights that can inform healthcare organizations' strategic planning and decision-making.

Developed through two academic projects completed in Fall 2026, this repository integrates business intelligence, predictive modeling, and data storytelling into a comprehensive healthcare analytics project.

## Highlights

| Metric | Reported result |
|---|---:|
| Cleaned survey respondents | 22,431 |
| Mean annual expenditure | $7,639 |
| Median annual expenditure | $1,605 |
| Eligible respondents after excluding education as a predictor | 22,050 |

These descriptive figures are unweighted summaries of the analyzed respondents.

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

The selected random forest (Model E) used 300 decision trees, 14 predictors, `mtry = 3`, and `min.node.size = 5`. Removing `Years_Education` increased the eligible sample from 20,544 to 22,050 without imputing missing values. The expanded training set contained 17,639 respondents; the table below reports the final capstone's results on the common 4,109-record test set. A further 302 newly eligible respondents were evaluated separately.

| Evaluation Metric | Result |
|---|---:|
| R² — Log-transformed scale | 86.6% |
| R² — Original dollar scale | 29.1% |
| Mean Absolute Error (MAE) | $4,425 |
| Root Mean Squared Error (RMSE) | $15,168 |

Model E achieved the lowest dollar-scale MAE among Models A–F. Model F achieved lower RMSE and higher dollar-scale R², illustrating the trade-off between typical absolute errors and larger errors. The previously examined test observations were reused during development, so these are not independently validated final estimates.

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

## Repository Contents

| Script | Purpose |
|---|---|
| [01 – Exploratory analysis](scripts/01_exploratory_analysis.R) | Missingness, distributions, correlations and diagnostics |
| [02 – Baseline regression](scripts/02_baseline_regression.R) | Initial numerical predictors |
| [03 – Transformed regression](scripts/03_transformed_regression.R) | Log-transformed utilization counts |
| [04 – Expanded regression](scripts/04_expanded_regression.R) | Categorical predictors, test split and cross-validation |
| [05 – Initial random forest](scripts/05_initial_random_forest.R) | Earlier 15-predictor model |
| [06 – Selection and retransformation](scripts/06_selection_and_retransformation_analysis.R) | Complete-case selection and smearing sensitivity checks |
| [07 – Random forest model comparison](scripts/07_random_forest_model_comparison.R) | Models A–F, selected Model E, expanded sample and subgroup errors |
| [08 – Model E hyperparameter tuning](scripts/08_model_e_hyperparameter_tuning.R) | 12 parameter combinations, five-fold CV ranked by dollar MAE |
| [09 – Single-dimension analysis](scripts/09_single_dimension_analysis.R) | Insurance and region comparisons, one-factor regression/ANOVA |

The academic deliverables also include an interactive Tableau workbook, an individual business intelligence presentation and data brief, and a collaborative capstone presentation and report. Binary deliverables are pending upload.

## Reproducing the Analysis

1. Obtain the study's prepared 17-column workbook as described in [data/README.md](data/README.md).
2. Place it at `data/h243_Cleaned.xlsx` or set the environment variable `MEPS_DATA_PATH` to its location.
3. Open RStudio with the repository root as the working directory. The scripts install missing packages and retain the original workbook unchanged.
4. Run the relevant script (for example, `source("scripts/07_random_forest_model_comparison.R")` for the final six-model comparison). Run script 08 for the separate tuning experiment.

The scripts preserve the original random seeds and analytical methods. Their portability edits have not yet been validated by rerunning the models. Generated person-level outputs should remain local.

## My Contributions

**Danny Liu — Project Manager / Lead Analyst (DATA485):** data preparation, regression, random forest, validation and model selection.

**Individual project (MKTG462):** designed the Tableau dashboard, selected and communicated expenditure/utilization KPIs, and developed the business intelligence presentation and data brief.

The capstone was a collaborative project with Valeria Ceban (independent statistical investigations), Bethany Dailey (BI planning and visualizations), and Vincent Tu (BI dashboard development and visualizations).

## Limitations

The dataset contains national survey data rather than records from a specific healthcare organization. Healthcare expenditures should not be interpreted as hospital revenue or profit.

Descriptive summaries and fitted models are unweighted; they are not nationally representative population estimates. The analysis examines associations rather than establishing causal relationships. Additionally, models incorporating same-year healthcare utilization are intended to estimate expenditures within the observed period and should not be interpreted as validated forecasts of future patient expenditures.

## Academic Background

This project integrates work completed as part of the Data Management and Analysis degree program:

- **MKTG462:** Business intelligence and data visualization project
- **DATA485:** Healthcare analytics capstone project

The DATA485 capstone was developed within the context of Cascadia Health Alliance, a hypothetical healthcare organization.

## Acknowledgments

Data provided by the Agency for Healthcare Research and Quality (AHRQ) through the Medical Expenditure Panel Survey (MEPS).
