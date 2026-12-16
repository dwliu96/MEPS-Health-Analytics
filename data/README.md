# Data source and input

The analysis uses the AHRQ [2022 MEPS HC-243 Full Year Consolidated Data File](https://meps.ahrq.gov/mepsweb/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243). Review the source documentation and data-use terms before redistributing data.

The scripts expect the project team's prepared Excel workbook, `h243_Cleaned.xlsx`, worksheet `Cleaned Data`, with 22,431 rows and 17 columns. The original public-use file is not a drop-in replacement: it needs the team's variable selection, renaming and recoding. A raw-to-cleaned preparation script is not included in the supplied project materials.

Place the prepared workbook in this directory or set `MEPS_DATA_PATH` to its location. The workbook has not been committed. Keep respondent-level output files local.

## Expected fields

| Field | Description |
|---|---|
| Person_ID | Survey respondent identifier; not a model predictor |
| Total_Healthcare_Expenditures | Annual expenditures in US dollars |
| Region | Geographic region |
| Sex | Sex category |
| Race_Ethnicity | Race and ethnicity category |
| Insurance_Coverage | Insurance coverage category |
| Age | Age in years |
| Family_Income | Family income in US dollars |
| Years_Education | Years of education; omitted from Model E |
| Office_Based_Visits | Annual office-based visit count |
| Outpatient_Visits | Annual outpatient visit count |
| ER_Visits | Annual emergency room visit count |
| Dental_Visits | Annual dental visit count |
| Prescription_Fills | Annual prescription fill count |
| Hospital_Discharges | Annual hospital discharge count |
| Physical_Health_Status | Physical health status category |
| Mental_Health_Status | Mental health status category |

Blank cells, NA and N/A are read as missing. Earlier models use complete cases on their required inputs; the final Model E excludes the education predictor to improve sample inclusion. No missing-value imputation is performed by the Model E script. Descriptive statistics are unweighted.
