# ============================================================================
# DATA 485 | 2022 MEPS HC-243 | REGRESSION ANALYSIS
# First Modeling
# ============================================================================
# NOTES
#   * This script only reads the Excel workbook; it does NOT change the file.
#   * Rows missing a model predictor are omitted by lm(), not deleted in Excel.
#   * This is an in-sample exploratory model, NOT a validated predictive model.
#   * Add categorical predictors and validation in future versions.
#
# TO TEAMMATES AND OTHER VIEWERS
#   Update file_path in Section 2 to your location of the workbook.
# ============================================================================

# 1. PACKAGES ----------------------------------------------------------------
packages <- c("readxl", "car")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))

# 2. IMPORT AND CHECK DATA ---------------------------------------------------
# CHANGE FILE PATH TO WHEREVER THE WORKBOOK IS LOCATED ON YOUR SYSTEM
file_path <- "C:/Users/dliu4/OneDrive/School/DATA485/Dataset/h243_Cleaned.xlsx"
meps <- readxl::read_excel(file_path, sheet = "Cleaned Data",
                           na = c("", "NA", "N/A"))

outcome <- "Total_Healthcare_Expenditures"
predictors <- c(
  "Age", "Family_Income", "Years_Education",
  "Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
  "Dental_Visits", "Prescription_Fills", "Hospital_Discharges"
)
required_columns <- c(outcome, predictors)
missing_columns <- setdiff(required_columns, names(meps))
if (length(missing_columns) > 0) {
  stop("Required column(s) missing: ", paste(missing_columns, collapse = ", "),
       ". Check that you are using the updated 17-column dataset.")
}

not_numeric <- required_columns[!vapply(meps[required_columns], is.numeric, logical(1))]
if (length(not_numeric) > 0) {
  stop("These model variables were not imported as numeric: ",
       paste(not_numeric, collapse = ", "))
}
if (any(meps[[outcome]] < 0, na.rm = TRUE)) {
  stop("Negative healthcare expenditures found. Check the dataset before modeling.")
}

cat("\n=== DATASET ===\n")
cat("Rows:", nrow(meps), " | Columns:", ncol(meps), "\n")
cat("Regression predictors:", paste(predictors, collapse = ", "), "\n")

# 3. PREPARE REGRESSION OUTCOME ----------------------------------------------
# In-memory transformation only; the Excel workbook is NOT modified.
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)

# 4. FIT BASELINE REGRESSION -------------------------------------------------
# lm() uses complete cases for the specified model variables.
# Demographic categories and health-status variables are NOT included yet.
model_formula <- reformulate(predictors, response = "Log10_Expenditures")
model_log <- lm(model_formula, data = meps, na.action = na.omit)

cat("\n=== BASELINE REGRESSION: NINE NUMERICAL PREDICTORS ===\n")
print(summary(model_log))
cat("\nTotal dataset observations:", nrow(meps), "\n")
cat("Observations used in regression:", nobs(model_log), "\n")
cat("Observations excluded due to missing model variables:",
    nrow(meps) - nobs(model_log), "\n")
cat("Adjusted R-squared:", round(summary(model_log)$adj.r.squared, 4), "\n")

# Coefficients are in log10(Expenditures + 1) units, NOT dollars.
# For a one-unit increase in a predictor, with other predictors held constant,
# 10^(coefficient) is the fitted multiplicative change in (Expenditures + 1).
coef_table <- data.frame(
  Predictor = names(coef(model_log))[-1],
  Coefficient = unname(coef(model_log)[-1]),
  Multiplier_of_Expenditures_Plus_1 = 10 ^ unname(coef(model_log)[-1]),
  row.names = NULL
)
cat("\n=== COEFFICIENTS: LOG10 SCALE AND MULTIPLIERS ===\n")
print(coef_table, row.names = FALSE, digits = 4)

# 5. REGRESSION MULTICOLLINEARITY CHECK --------------------------------------
cat("\n=== VIF FOR ALL NINE MODEL PREDICTORS ===\n")
print(round(car::vif(model_log), 3))

# 6. REGRESSION DIAGNOSTIC PLOTS ---------------------------------------------
# Displays four familiar lm() plots in the RStudio Plots pane.
# Check: residual patterns, Q-Q deviations, changing variance, influence.
old_par <- par(no.readonly = TRUE)
par(mfrow = c(2, 2))
plot(model_log)
par(old_par)

# 7. INVESTIGATE EXTREME FITS AND INFLUENTIAL ROWS ---------------------------
# model.frame() retains the original data row names used by lm().
# This matches the diagnostic values back to the correct spreadsheet rows.
used_rows <- as.integer(rownames(model.frame(model_log)))
if (anyNA(used_rows)) {
  stop("Could not match regression observations to original dataset row numbers.")
}

regression_checks <- data.frame(
  Excel_Row = used_rows + 1L,  # +1 for spreadsheet header row
  Person_ID = as.character(meps$Person_ID[used_rows]),
  Actual_Expenditures = meps[[outcome]][used_rows],
  Predicted_Log10 = unname(fitted(model_log)),
  Residual_Log10 = unname(residuals(model_log)),
  ER_Visits = meps$ER_Visits[used_rows],
  Hospital_Discharges = meps$Hospital_Discharges[used_rows],
  Prescription_Fills = meps$Prescription_Fills[used_rows],
  Cook_Distance = unname(cooks.distance(model_log)),
  Leverage = unname(hatvalues(model_log)),
  row.names = NULL
)

cat("\n=== TEN HIGHEST FITTED LOG10 EXPENDITURES ===\n")
print(head(regression_checks[order(-regression_checks$Predicted_Log10), ], 10),
      row.names = FALSE)

cat("\n=== TEN LARGEST COOK'S DISTANCES ===\n")
print(head(regression_checks[order(-regression_checks$Cook_Distance), ], 10),
      row.names = FALSE)

max_observed_log <- max(meps$Log10_Expenditures, na.rm = TRUE)
cooks_cutoff <- 4 / nobs(model_log)  # A screening rule, not a removal rule.
cat("\n=== MODEL DIAGNOSTIC COUNTS ===\n")
cat("Largest observed log10(expenditures + 1):",
    round(max_observed_log, 4), "\n")
cat("Predictions above the largest observed log10 expenditure:",
    sum(regression_checks$Predicted_Log10 > max_observed_log), "\n")
cat("Cook's-distance screening cutoff (4 / n):",
    signif(cooks_cutoff, 4), "\n")
cat("Observations above Cook's-distance screening cutoff:",
    sum(regression_checks$Cook_Distance > cooks_cutoff), "\n")

# 8. INVESTIGATE UNREALISTIC PREDICTIONS ----------------------------

# Identify the Excel rows we want to investigate
excel_rows <- c(21730, 8016, 7848, 19923, 10512)

# All nine predictors in our regression
predictor_columns <- c(
  "Age",
  "Family_Income",
  "Years_Education",
  "Office_Based_Visits",
  "Outpatient_Visits",
  "ER_Visits",
  "Dental_Visits",
  "Prescription_Fills",
  "Hospital_Discharges"
)

# 8A. Examine the complete predictor values ------------------------

cat("\n=== FULL RECORDS FOR UNUSUAL OBSERVATIONS ===\n")

unusual_records <- meps[
  excel_rows - 1,
  c("Person_ID", "Total_Healthcare_Expenditures",
    predictor_columns)
]

unusual_records$Excel_Row <- excel_rows

print(
  unusual_records[
    , c("Excel_Row", "Person_ID",
        "Total_Healthcare_Expenditures",
        predictor_columns)
  ],
  width = Inf
)


# 8B. Compare actual and predicted expenditures --------------------

cat("\n=== ACTUAL VS PREDICTED EXPENDITURES ===\n")

comparison <- regression_checks[
  match(excel_rows, regression_checks$Excel_Row),
]

comparison$Predicted_Dollars <-
  10 ^ comparison$Predicted_Log10 - 1

print(
  comparison[
    , c("Excel_Row",
        "Actual_Expenditures",
        "Predicted_Log10",
        "Predicted_Dollars",
        "Residual_Log10",
        "Cook_Distance",
        "Leverage")
  ],
  row.names = FALSE,
  digits = 5
)


# 8C. Check utilization distributions ------------------------------

cat("\n=== HEALTHCARE UTILIZATION PERCENTILES ===\n")

utilization_columns <- c(
  "Office_Based_Visits",
  "Outpatient_Visits",
  "ER_Visits",
  "Dental_Visits",
  "Prescription_Fills",
  "Hospital_Discharges"
)

utilization_percentiles <- sapply(
  meps[utilization_columns],
  function(x) quantile(
    x,
    probs = c(0.50, 0.90, 0.95, 0.99, 1.00),
    na.rm = TRUE
  )
)

print(utilization_percentiles)

