# U.S. Healthcare Expenditure and Utilization Analysis

**R · Tableau · Predictive Modeling · Business Intelligence**

A healthcare analytics portfolio project examining annual healthcare expenditures, service utilization, and factors associated with spending using the 2022 Medical Expenditure Panel Survey (MEPS).

Completed at Bellevue College in Fall 2026, this project combines an individual data visualization project (MKTG462) with a collaborative data analytics capstone (DATA485). The goal was to identify spending patterns, evaluate expenditure-estimation models, and communicate findings that could guide healthcare planning.

## Project deliverables

| Deliverable | Description |
|---|---|
| [Interactive Tableau dashboard](dashboard/healthcare_dashboard.twbx) | Individual BI dashboard with KPIs, expenditure comparisons, utilization measures, and demographic filters. Download and open in Tableau. |
| [Healthcare Spending Insights](presentations/healthcare_spending_insights.pdf) | Individual presentation communicating findings and business implications. |
| [Business Intelligence Data Brief](reports/business_intelligence_data_brief.pdf) | Individual project objectives, audience, methodology and visualization plan. |
| [Capstone Presentation](presentations/capstone_presentation.pdf) | Team presentation covering predictive modeling, BI and recommendations. |
| [Capstone Final Report](reports/capstone_final_report.pdf) | Detailed team methodology, findings, model evaluation and supporting evidence. |
| [R analysis scripts](scripts/) | Nine scripts documenting the analytical workflow and model development. |

## Tableau visualization previews

The executive overview and selected chart exports showcase the individual MKTG462 Tableau project. Download the [packaged Tableau workbook](dashboard/healthcare_dashboard.twbx) to explore the interactive dashboard, or view the [final presentation](presentations/healthcare_spending_insights.pdf) for the business interpretation.

### Executive dashboard overview

![Healthcare Spending Insights executive dashboard showing expenditure KPIs, insurance comparisons, service utilization, and age-by-insurance heatmap](visuals/healthcare_dashboard_overview.png)

The executive overview combines mean and median annual expenditures, ER visits, hospital discharges, service utilization, and spending comparisons by insurance and age. The screenshot is static; interactive analysis selections and filters are available in the Tableau workbook.

### Selected chart exports

### Expenditures by age and insurance coverage

![Heatmap of average annual healthcare expenditures by age group and insurance coverage](visuals/age_and_insurance.jpg)

### Regional expenditure comparisons

![Average and median annual healthcare expenditures by region](visuals/regional_expenditures.jpg)

### Hospital discharges and annual expenditures

![Average total annual healthcare expenditures by hospital discharge count](visuals/hospital_discharges.jpg)

All views describe unweighted 2022 MEPS respondent data. Higher spending among groups is an observed association, not a causal effect or evidence of hospital profitability. The seven-discharge group is particularly small (0.01% of respondents).

## Key findings

| Metric | Result |
|---|---:|
| Cleaned survey respondents | 22,431 |
| Mean annual expenditure | $7,639 |
| Median annual expenditure | $1,605 |
| Eligible respondents for final model | 22,050 |

- Mean expenditure was 4.76 times the median, reflecting the influence of high-cost cases.
- The capstone reported that 2.83% of respondents accounted for 36.3% of expenditures.
- Spending differed across insurance groups, age groups and geographic regions. Office-based visits and prescription fills were associated with expenditures.
- Removing years of education as a model predictor increased the eligible sample from 20,544 to 22,050 without imputing missing values.

These are unweighted summaries of the analyzed survey respondents, not nationally representative estimates.

## Analytical approach

The project progressed through data preparation, missing-value and outlier analysis, single-factor regression/ANOVA, multiple regression, and random forest regression. Six utilization predictors were transformed in revised regression experiments; later forest models compared predictor sets, sample inclusion and log versus dollar targets. Selection bias and retransformation sensitivity were investigated before the final model comparison.

### Final model performance

Model E used 14 predictors, 300 trees, `mtry = 3`, and `min.node.size = 5`. The expanded training sample contained 17,639 respondents. The capstone reported the following results on the common 4,109-record test set:

| Evaluation metric | Result |
|---|---:|
| R² — log-transformed expenditures | 86.6% |
| R² — actual dollars | 29.1% |
| Mean absolute error (MAE) | $4,425 |
| Root mean squared error (RMSE) | $15,168 |

An additional 302 newly eligible respondents were evaluated separately. Model E had the lowest dollar-scale MAE among Models A–F; Model F had lower RMSE and higher dollar-scale R². The distinction matters because the preferred model depends on which types of errors are most consequential.

A separate hyperparameter tuning experiment compared 12 configurations using five-fold cross-validation on training data. Previously examined test sets were reused during development and are not fully independent final validation data.

## Business intelligence and recommendations

The individual Tableau dashboard allows users to explore mean and median expenditure, hospital discharges, and other utilization metrics across demographic groups. The accompanying presentation translates those comparisons into business questions.

For healthcare organizations, the findings suggest monitoring mean and median spending together and investigating high-cost cases, treatment complexity, service demand and patient characteristics using local data.

The capstone's Cascadia Health Alliance is a hypothetical organization. MEPS expenditures are not hospital revenue, operating cost or profit; the results inform further investigation rather than direct local resource allocation decisions.

## Code and reproducibility

| Script | Purpose |
|---|---|
| [01 – Exploratory analysis](scripts/01_exploratory_analysis.R) | Missingness, distributions, correlations and diagnostics |
| [02 – Baseline regression](scripts/02_baseline_regression.R) | Initial numerical predictors |
| [03 – Transformed regression](scripts/03_transformed_regression.R) | Log-transformed utilization counts |
| [04 – Expanded regression](scripts/04_expanded_regression.R) | Categorical predictors, test split and cross-validation |
| [05 – Initial random forest](scripts/05_initial_random_forest.R) | Earlier 15-predictor model |
| [06 – Selection and retransformation](scripts/06_selection_and_retransformation_analysis.R) | Complete-case selection and smearing sensitivity checks |
| [07 – Random forest model comparison](scripts/07_random_forest_model_comparison.R) | Models A–F, selected Model E, expanded sample and subgroup errors |
| [08 – Model E hyperparameter tuning](scripts/08_model_e_hyperparameter_tuning.R) | 12 configurations, five-fold CV ranked by dollar MAE |
| [09 – Single-dimension analysis](scripts/09_single_dimension_analysis.R) | Insurance and region, one-factor regression and ANOVA |

**Data:** AHRQ [2022 MEPS HC-243 Full Year Consolidated Data File](https://meps.ahrq.gov/mepsweb/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243). The team's prepared workbook contains 22,431 respondents and 17 columns. See [data documentation](data/README.md) for the expected schema and missing-value handling.

To run the scripts, place the prepared workbook at `data/h243_Cleaned.xlsx` (or set `MEPS_DATA_PATH` to its location), then use the repository root as the working directory in R/RStudio. For example:

```r
source("scripts/07_random_forest_model_comparison.R")
```

Scripts install missing R packages as needed, preserve the source workbook, and retain the original seeds. The prepared workbook and generated respondent-level outputs are not committed as standalone data files. The raw-to-cleaned preparation code is not included, and the portability edits have not been validated by rerunning the models. The reported results are from the original academic analysis.

## My contributions

**Danny Liu — Project Manager / Lead Analyst, DATA485:** data preparation, regression, random forest, validation and model selection.

**MKTG462 (individual):** Tableau dashboard design, KPI selection, data visualization, business interpretation, data brief and presentation.

**Capstone team:** Valeria Ceban (independent statistical investigations), Bethany Dailey (BI planning and visualizations), and Vincent Tu (BI dashboard development and visualizations).

## Limitations

- The analyses are unweighted and observational; associations and predictor importance do not establish causality.
- Same-year utilization is used to estimate same-year expenditures, not to forecast spending before care occurs.
- Log-target models can underestimate dollar expenditures, especially for unusually high-cost respondents.
- The dataset reflects 2022 survey data, not current local hospital operations.
- Additional independent validation and organization-specific clinical and financial information are needed before operational use.

## Tools and data credit

R / RStudio (readxl, ranger, dplyr, ggplot2, car, corrplot, e1071), Tableau, Excel and PowerPoint.

Data provided by the Agency for Healthcare Research and Quality (AHRQ), Medical Expenditure Panel Survey.
