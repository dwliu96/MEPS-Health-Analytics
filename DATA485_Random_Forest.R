# ============================================================================
# DATA 485 | 2022 MEPS HC-243 | RANDOM FOREST REGRESSION
# ============================================================================

# 1. PACKAGES ----------------------------------------------------------------
packages <- c("readxl", "ranger")
to_install <- setdiff(packages, rownames(installed.packages()))
if (length(to_install) > 0) install.packages(to_install)
invisible(lapply(packages, library, character.only = TRUE))

# 2. LOAD AND VERIFY ---------------------------------------------------------
file_path <- "C:/Users/dliu4/OneDrive/School/DATA485/Dataset/h243_Cleaned.xlsx"
meps <- as.data.frame(readxl::read_excel(file_path, sheet = "Cleaned Data",
                                         na = c("", "NA", "N/A")))
outcome <- "Total_Healthcare_Expenditures"
other_numeric <- c("Age", "Family_Income", "Years_Education")
utilization <- c("Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
                 "Dental_Visits", "Prescription_Fills", "Hospital_Discharges")
categorical <- c("Region", "Sex", "Race_Ethnicity", "Insurance_Coverage",
                 "Physical_Health_Status", "Mental_Health_Status")
predictors <- c(other_numeric, utilization, categorical)
required <- c(outcome, predictors)
missing_cols <- setdiff(required, names(meps))
if (length(missing_cols)) stop("Missing columns: ", paste(missing_cols, collapse = ", "),
                               ". Check for Hospital_Discharges in updated Excel.")
numeric_cols <- c(outcome, other_numeric, utilization)
invalid <- numeric_cols[!vapply(meps[numeric_cols], is.numeric, logical(1))]
if (length(invalid)) stop("Numeric columns incorrectly imported: ",
                          paste(invalid, collapse = ", "))
if (any(meps[[outcome]] < 0, na.rm = TRUE) ||
    any(vapply(meps[utilization], function(x) any(x < 0, na.rm = TRUE), logical(1)))) {
  stop("Negative expenditures or healthcare utilization counts detected.")
}

# 3. PREPARE THE SAME MODELING SAMPLE AS EXPANDED REGRESSION ------------------
for (v in categorical) meps[[v]] <- as.factor(meps[[v]])
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)
needed <- c("Log10_Expenditures", predictors)
keep <- complete.cases(meps[needed])
data_model <- droplevels(meps[keep, , drop = FALSE])
if (nrow(data_model) < 100) stop("Too few complete cases for modeling.")
cat("\n=== DATA USED ===\n")
cat("All dataset rows:", nrow(meps), "\n")
cat("Complete rows used for this comparison:", nrow(data_model), "\n")
cat("Rows temporarily excluded due to missing model inputs:", sum(!keep), "\n")

# 4. IDENTICAL TRAIN/TEST SPLIT AS EXPANDED REGRESSION ------------------------
set.seed(485)
train_idx <- sort(sample.int(nrow(data_model), size = floor(0.80 * nrow(data_model))))
train <- droplevels(data_model[train_idx, , drop = FALSE])
test <- data_model[-train_idx, , drop = FALSE]
cat("Training rows:", nrow(train), "| Test rows:", nrow(test), "\n")

# 5. FIT RANDOM FOREST -------------------------------------------------------
# ranger is faster than the older randomForest package on larger datasets.
# permutation importance: larger values mean shuffling a predictor hurts
# predictive accuracy more; values are not causal effects or p-values.
forest_formula <- reformulate(predictors, response = "Log10_Expenditures")
set.seed(487)
rf_model <- ranger::ranger(
  formula = forest_formula,
  data = train,
  num.trees = 300,
  min.node.size = 5,
  importance = "permutation",
  respect.unordered.factors = "partition",
  seed = 487
)
cat("\n=== RANDOM FOREST MODEL ===\n")
print(rf_model)
cat("Trees:", rf_model$num.trees, "\n")
cat("Note: Out-of-bag prediction error is on the LOG10 outcome scale.\n")

# 6. VARIABLE IMPORTANCE -----------------------------------------------------
importance <- sort(ranger::importance(rf_model), decreasing = TRUE)
cat("\n=== PERMUTATION VARIABLE IMPORTANCE (TRAINING / OOB) ===\n")
print(round(importance, 5))
cat("Predictive importance does NOT establish causality.\n")
old_par <- par(no.readonly = TRUE)
par(mar = c(9, 4, 3, 1))
barplot(importance, names.arg = names(importance), las = 2,
        cex.names = 0.8, main = "Random Forest Variable Importance",
        ylab = "Permutation importance")
par(old_par)

# 7. HELD-OUT TEST PERFORMANCE -----------------------------------------------
metrics <- function(actual, predicted) {
  c(MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    R2 = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2))
}
pred_test_log <- as.numeric(predict(rf_model, data = test)$predictions)
actual_log <- test$Log10_Expenditures
actual_dollars <- test[[outcome]]
pred_test_dollars <- pmax(0, 10^pred_test_log - 1)
cat("\n=== HELD-OUT RANDOM FOREST TEST PERFORMANCE ===\n")
cat("Log10 scale (MAE, RMSE, R2):\n")
print(round(metrics(actual_log, pred_test_log), 4))
cat("Dollar scale, direct back-transform (MAE, RMSE, R2):\n")
print(round(metrics(actual_dollars, pred_test_dollars), 2))
cat("Direct back-transformation is NOT necessarily an unbiased mean-spending forecast.\n")

# 8. FIVE-FOLD CROSS-VALIDATION ON TRAINING SET ONLY -------------------------
# This uses the exact same folds as DATA485_Expanded_Regression.R.
# Five RF fits can take several minutes on some computers. Set to FALSE if
# you want to run the basic fit first; rerun with TRUE for full evaluation.
run_cross_validation <- TRUE
if (run_cross_validation) {
  set.seed(486)
  fold_id <- sample(rep(1:5, length.out = nrow(train)))
  cv <- matrix(NA_real_, nrow = 5, ncol = 3,
               dimnames = list(paste0("Fold_", 1:5), c("MAE", "RMSE", "R2")))
  for (k in 1:5) {
    cat("Training Random Forest CV fold", k, "of 5...\n")
    set.seed(487 + k)
    rf_k <- ranger::ranger(
      formula = forest_formula,
      data = droplevels(train[fold_id != k, , drop = FALSE]),
      num.trees = 150,
      min.node.size = 5,
      importance = "none",
      respect.unordered.factors = "partition",
      seed = 487 + k
    )
    valid <- train[fold_id == k, , drop = FALSE]
    prediction <- predict(rf_k, data = valid)$predictions
    cv[k, ] <- metrics(valid$Log10_Expenditures, as.numeric(prediction))
  }
  cat("\n=== FIVE-FOLD RANDOM FOREST CROSS-VALIDATION (LOG10 SCALE) ===\n")
  print(round(cv, 4))
  cat("Mean across folds:\n")
  print(round(colMeans(cv), 4))
}

# 9. VISUAL CHECK OF PREDICTIONS AND LARGEST ERRORS ---------------------------
plot(actual_log, pred_test_log,
     xlab = "Actual log10(expenditures + 1)",
     ylab = "Predicted log10(expenditures + 1)",
     main = "Random Forest: Held-out Test Predictions",
     pch = 16, cex = 0.4, col = rgb(0, 0, 0, alpha = 0.16))
abline(a = 0, b = 1, lty = 2, col = "red")

if ("Person_ID" %in% names(test)) {
  examples <- data.frame(Person_ID = as.character(test$Person_ID),
                         Actual_Dollars = actual_dollars,
                         Predicted_Dollars_Direct = pred_test_dollars,
                         Absolute_Error_Dollars = abs(actual_dollars - pred_test_dollars))
  cat("\n=== TEN LARGEST RANDOM FOREST TEST ERRORS (DOLLARS) ===\n")
  print(head(examples[order(-examples$Absolute_Error_Dollars), ], 10),
        row.names = FALSE)
}
cat("\nNext: Compare held-out MAE, RMSE and R2 with expanded regression,\n")
cat("then investigate missing-data handling and model stability.\n")
# ============================================================================
