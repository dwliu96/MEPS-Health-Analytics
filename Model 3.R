# ============================================================================
# DATA 485 | 2022 MEPS HC-243 | MODEL 3
# ============================================================================

# 1. PACKAGES ----------------------------------------------------------------
packages <- c("readxl", "car")
to_install <- setdiff(packages, rownames(installed.packages()))
if (length(to_install) > 0) install.packages(to_install)
invisible(lapply(packages, library, character.only = TRUE))

# 2. LOAD AND VALIDATE DATA ---------------------------------------------------
file_path <- "C:/Users/dliu4/OneDrive/School/DATA485/Dataset/h243_Cleaned.xlsx"
meps <- as.data.frame(readxl::read_excel(file_path, sheet = "Cleaned Data",
                                         na = c("", "NA", "N/A")))
outcome <- "Total_Healthcare_Expenditures"
unchanged_numeric <- c("Age", "Family_Income", "Years_Education")
utilization <- c("Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
                 "Dental_Visits", "Prescription_Fills", "Hospital_Discharges")
categorical <- c("Region", "Sex", "Race_Ethnicity", "Insurance_Coverage",
                 "Physical_Health_Status", "Mental_Health_Status")
required <- c(outcome, unchanged_numeric, utilization, categorical)
missing_cols <- setdiff(required, names(meps))
if (length(missing_cols)) stop("Missing columns: ", paste(missing_cols, collapse = ", "),
                               ". Make sure the updated workbook has Hospital_Discharges.")
numeric_cols <- c(outcome, unchanged_numeric, utilization)
invalid <- numeric_cols[!vapply(meps[numeric_cols], is.numeric, logical(1))]
if (length(invalid)) stop("These columns must be numeric: ", paste(invalid, collapse = ", "))
if (any(meps[[outcome]] < 0, na.rm = TRUE) ||
    any(vapply(meps[utilization], function(x) any(x < 0, na.rm = TRUE), logical(1)))) {
  stop("Negative expenditures or utilization counts were found; check data coding.")
}

# 3. PREPARE DATA (IN MEMORY, NOT IN EXCEL) -----------------------------------
# Here health-status ratings are treated as categories, not interval-scale values.
for (v in categorical) meps[[v]] <- as.factor(meps[[v]])
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)
for (v in utilization) meps[[paste0("Log_", v)]] <- log1p(meps[[v]])
transformed_utilization <- paste0("Log_", utilization)
model_inputs <- c("Log10_Expenditures", unchanged_numeric,
                  transformed_utilization, categorical)
keep <- complete.cases(meps[model_inputs])
data_model <- droplevels(meps[keep, , drop = FALSE])
if (nrow(data_model) < 100) stop("Too few complete records to fit the model.")
cat("\n=== DATA USED ===\n")
cat("Entire cleaned dataset:", nrow(meps), "rows\n")
cat("Complete cases for expanded modeling:", nrow(data_model), "rows\n")
cat("Temporarily excluded due to missing selected variables:", sum(!keep), "rows\n")
cat("Note: No rows have been deleted from the Excel workbook.\n")

# 4. IDENTICAL TRAIN/TEST SPLIT FOR REGRESSION AND RANDOM FOREST -------------
set.seed(485)
train_idx <- sort(sample.int(nrow(data_model), size = floor(0.80 * nrow(data_model))))
train <- droplevels(data_model[train_idx, , drop = FALSE])
test <- data_model[-train_idx, , drop = FALSE]
cat("\nTraining rows:", nrow(train), "| Test rows:", nrow(test), "\n")

# 5. FIT EXPANDED MULTIPLE LINEAR REGRESSION ---------------------------------
predictors <- c(unchanged_numeric, transformed_utilization, categorical)
formula_expanded <- reformulate(predictors, response = "Log10_Expenditures")
model_expanded <- lm(formula_expanded, data = train)
cat("\n=== EXPANDED REGRESSION: TRAINING-SET SUMMARY ===\n")
print(summary(model_expanded))
cat("\nImportant: Coefficients describe LOG10(expenditures + 1), not dollars.\n")
cat("All categories are dummy-coded relative to an R-selected reference level.\n")
cat("Use levels() and contrasts() to identify the references.\n")
for (v in categorical) {
  cat("Reference for ", v, ": ", levels(train[[v]])[1], "\n", sep = "")
}

# 6. COLLINEARITY: VIF FOR NUMERIC, ADJUSTED GVIF FOR FACTORS -----------------
cat("\n=== VIF / GENERALIZED VIF CHECK ===\n")
vif_result <- car::vif(model_expanded)
print(round(vif_result, 3))
if (is.matrix(vif_result)) {
  cat("Multi-level factors use GVIF; read GVIF^(1/(2*Df)), not raw GVIF,\n")
  cat("on the comparable adjusted scale. Do not compare raw GVIF to 5.\n")
}

# 7. TEST PERFORMANCE (NEVER USED TO FIT COEFFICIENTS) ------------------------
# For apples-to-apples comparisons, Random Forest uses the same test rows.
# Directly converting log predictions to dollars is NOT a bias-corrected mean.
# We clip only negative dollar predictions to zero (expenditures cannot be < 0).
metrics <- function(actual, predicted) {
  c(MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    R2 = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2))
}
pred_test_log <- as.numeric(predict(model_expanded, newdata = test))
true_test_log <- test$Log10_Expenditures
pred_test_dollars <- pmax(0, 10^pred_test_log - 1)
true_test_dollars <- test[[outcome]]
cat("\n=== HELD-OUT TEST PERFORMANCE ===\n")
cat("Log10-scale (MAE, RMSE, R2):\n")
print(round(metrics(true_test_log, pred_test_log), 4))
cat("Dollar-scale DIRECT back-transform (MAE, RMSE, R2):\n")
print(round(metrics(true_test_dollars, pred_test_dollars), 2))
cat("Dollar predictions are direct back-transforms, not unbiased mean-spending forecasts.\n")

# 8. SAME FIVE CROSS-VALIDATION FOLDS AS RANDOM FOREST (TRAINING ONLY) -------
# Validation here is on log10 scale; test set remains untouched until Section 7.
set.seed(486)
fold_id <- sample(rep(1:5, length.out = nrow(train)))
cv <- matrix(NA_real_, nrow = 5, ncol = 3,
             dimnames = list(paste0("Fold_", 1:5), c("MAE", "RMSE", "R2")))
for (k in 1:5) {
  fit_k <- lm(formula_expanded, data = droplevels(train[fold_id != k, , drop = FALSE]))
  valid <- train[fold_id == k, , drop = FALSE]
  prediction <- predict(fit_k, newdata = valid)
  cv[k, ] <- metrics(valid$Log10_Expenditures, as.numeric(prediction))
}
cat("\n=== FIVE-FOLD CROSS-VALIDATION (TRAINING ROWS, LOG10 SCALE) ===\n")
print(round(cv, 4))
cat("Mean across folds:\n")
print(round(colMeans(cv), 4))

# 9. DIAGNOSTIC PLOTS + EXAMPLES OF INACCURATE TEST PREDICTIONS --------------
# These four plots are for TRAINING residuals; not test-set diagnostics.
old_par <- par(no.readonly = TRUE)
par(mfrow = c(2, 2))
plot(model_expanded)
par(old_par)

if ("Person_ID" %in% names(test)) {
  examples <- data.frame(Person_ID = as.character(test$Person_ID),
                         Actual_Dollars = true_test_dollars,
                         Predicted_Dollars_Direct = pred_test_dollars,
                         Absolute_Error_Dollars = abs(true_test_dollars - pred_test_dollars))
  cat("\n=== TEN LARGEST TEST-SET ABSOLUTE DOLLAR ERRORS ===\n")
  print(head(examples[order(-examples$Absolute_Error_Dollars), ], 10),
        row.names = FALSE)
}
cat("\nNext: Compare test and CV results against DATA485_Random_Forest.R.\n")
cat("Future work: investigate missing education among children and robust inference.\n")
# ============================================================================
