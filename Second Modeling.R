# ============================================================================
# DATA 485 | 2022 MEPS HC-243 | REVISED REGRESSION EXPERIMENT
# Second Modeling
# ============================================================================
# TO TEAMMATES AND OTHER VIEWERS
#   Update file_path in Section 2 to your location of the workbook.
# ============================================================================

# 1. PACKAGES ---------------------------------------------------------------
packages <- c("readxl", "car")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages)) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))

# 2. IMPORT AND VERIFY DATA --------------------------------------------------
file_path <- "C:/Users/dliu4/OneDrive/School/DATA485/Dataset/h243_Cleaned.xlsx"
meps <- readxl::read_excel(file_path, sheet = "Cleaned Data", na = c("", "NA", "N/A"))

outcome <- "Total_Healthcare_Expenditures"
other_predictors <- c("Age", "Family_Income", "Years_Education")
utilization_vars <- c(
  "Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
  "Dental_Visits", "Prescription_Fills", "Hospital_Discharges"
)
all_predictors <- c(other_predictors, utilization_vars)
required_columns <- c(outcome, all_predictors)
missing_columns <- setdiff(required_columns, names(meps))
if (length(missing_columns)) {
  stop("Missing columns: ", paste(missing_columns, collapse = ", "),
       ". Use the 17-column workbook with Hospital_Discharges.")
}
not_numeric <- required_columns[!vapply(meps[required_columns], is.numeric, logical(1))]
if (length(not_numeric)) stop("Expected numeric columns: ", paste(not_numeric, collapse = ", "))
if (any(meps[[outcome]] < 0, na.rm = TRUE)) stop("Negative expenditures: inspect dataset.")
for (v in utilization_vars) {
  if (any(meps[[v]] < 0, na.rm = TRUE)) stop("Negative count in ", v, ": inspect dataset.")
}

cat("\n=== DATASET ===\n")
cat("Rows:", nrow(meps), " | Columns:", ncol(meps), "\n")

# 3. PREPARE TRANSFORMATIONS (IN MEMORY ONLY) ---------------------------------
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)
# log1p(x) is natural log(x + 1). It works with zero counts.
# New R-only columns begin with Log_. The Excel workbook stays unchanged.
for (v in utilization_vars) {
  meps[[paste0("Log_", v)]] <- log1p(meps[[v]])
}
transformed_predictors <- c(other_predictors, paste0("Log_", utilization_vars))

# 4. FIT THE REVISED REGRESSION ----------------------------------------------
revised_formula <- reformulate(transformed_predictors, response = "Log10_Expenditures")
model_revised <- lm(revised_formula, data = meps, na.action = na.omit)

cat("\n=== REVISED REGRESSION: LOG1P UTILIZATION PREDICTORS ===\n")
print(summary(model_revised))
cat("\nModel sample:", nobs(model_revised), "observations;",
    nrow(meps) - nobs(model_revised), "omitted for missing model inputs.\n")
cat("Adjusted R-squared:", round(summary(model_revised)$adj.r.squared, 4), "\n")

# NOTE: Log_ predictors are natural-log(count+1), while the outcome is base-10
# log(expenditure+1). The regression coefficients are not dollars and cannot
# be read as the effect of ONE additional visit without considering count.

# 5. VIF ---------------------------------------------------------------------
cat("\n=== VIF: REVISED MODEL ===\n")
print(round(car::vif(model_revised), 3))

# 6. OPTIONAL LIKE-FOR-LIKE FIT COMPARISON -----------------------------------
# Both model specifications include Hospital_Discharges. The original workbook
# and all nine original predictors are retained in the baseline specification.
# The transformed and untransformed models have the SAME required variables,
# so the complete-case samples should match. This is NOT cross-validation.
model_baseline_check <- lm(
  reformulate(all_predictors, response = "Log10_Expenditures"),
  data = meps, na.action = na.omit
)
if (nobs(model_baseline_check) != nobs(model_revised)) {
  stop("The models do not use equal-size samples; check missing values.")
}
if (!identical(rownames(model.frame(model_baseline_check)),
               rownames(model.frame(model_revised)))) {
  stop("The models use different cases; a direct comparison would be misleading.")
}

max_actual_log <- max(meps$Log10_Expenditures, na.rm = TRUE)
comparison <- data.frame(
  Model = c("Original nine-predictor baseline", "Revised transformed-utilization"),
  Adjusted_R2 = c(summary(model_baseline_check)$adj.r.squared,
                  summary(model_revised)$adj.r.squared),
  Residual_SE_Log10 = c(summary(model_baseline_check)$sigma,
                        summary(model_revised)$sigma),
  Fitted_Above_Observed_Max = c(
    sum(fitted(model_baseline_check) > max_actual_log),
    sum(fitted(model_revised) > max_actual_log)
  ),
  Largest_Fitted_Log10 = c(max(fitted(model_baseline_check)),
                           max(fitted(model_revised)))
)
cat("\n=== IN-SAMPLE COMPARISON: BOTH MODELS INCLUDE HOSPITAL DISCHARGES ===\n")
print(comparison, row.names = FALSE, digits = 5)
cat("Note: These are TRAINING-SAMPLE fit statistics, not out-of-sample accuracy.\n")

# 7. IDENTIFY THE MOST EXTREME FITS ------------------------------------------
used_rows <- as.integer(rownames(model.frame(model_revised)))
if (anyNA(used_rows)) stop("Could not recover original row numbers.")
revised_checks <- data.frame(
  Excel_Row = used_rows + 1L,
  Person_ID = as.character(meps$Person_ID[used_rows]),
  Actual_Expenditures = meps[[outcome]][used_rows],
  Predicted_Log10 = unname(fitted(model_revised)),
  Predicted_Dollars_Direct_Backtransform = 10^unname(fitted(model_revised)) - 1,
  Residual_Log10 = unname(residuals(model_revised)),
  Office_Based_Visits = meps$Office_Based_Visits[used_rows],
  Outpatient_Visits = meps$Outpatient_Visits[used_rows],
  ER_Visits = meps$ER_Visits[used_rows],
  Prescription_Fills = meps$Prescription_Fills[used_rows],
  Hospital_Discharges = meps$Hospital_Discharges[used_rows],
  Cook_Distance = unname(cooks.distance(model_revised)),
  Leverage = unname(hatvalues(model_revised)),
  row.names = NULL
)
cat("\n=== TEN HIGHEST REVISED FITTED LOG10 VALUES ===\n")
print(head(revised_checks[order(-revised_checks$Predicted_Log10), ], 10),
      row.names = FALSE)
cat("\n=== TEN LARGEST REVISED COOK'S DISTANCES ===\n")
print(head(revised_checks[order(-revised_checks$Cook_Distance), ], 10),
      row.names = FALSE)
cat("\nRevised predictions above observed maximum:",
    sum(revised_checks$Predicted_Log10 > max_actual_log), "\n")
cat("Note: The direct back-transformation is NOT automatically an unbiased\n",
    "prediction of average expenditures in dollars.\n")

# 8. REGRESSION DIAGNOSTIC PLOTS ----------------------------------------------
# This opens the same four plots as the baseline R script for visual review.
old_par <- par(no.readonly = TRUE)
par(mfrow = c(2, 2))
plot(model_revised)
par(old_par)

