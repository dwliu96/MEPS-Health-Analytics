# =============================================================================
# DATA 485 | MODELING ATTEMPT 5
# =============================================================================
# IMPORTANT LIMITATIONS:
#   - Dropping Years_Education does not restore records with missing Age, Region,
#     Health Status or other REQUIRED inputs. No imputation is performed here.
#   - Directly back-transforming log predictions is NOT an unbiased estimate of
#     mean dollar spending. It is included as the historical prediction baseline.
#   - A dollar-target forest can prioritize expensive cases at the expense of
#     typical cases; we evaluate both overall and by subgroup.
#   - Healthcare utilization was measured in the SAME year as spending: these
#     are expenditure-estimation models, not proven prospective forecasts.
#   - Observational associations / feature importance do NOT imply causation.
# =============================================================================

options(scipen = 99)

# ---- 1. Packages ------------------------------------------------------------
packages <- c("readxl", "ranger")
to_install <- setdiff(packages, rownames(installed.packages()))
if (length(to_install) > 0) install.packages(to_install)
invisible(lapply(packages, library, character.only = TRUE))

# ---- 2. Input and output locations -----------------------------------------
# Change this path if the file has moved. The sheet must contain
# Hospital_Discharges and all other original predictor columns.
file_path <- Sys.getenv("MEPS_DATA_PATH", unset = file.path("data", "h243_Cleaned.xlsx"))
if (!file.exists(file_path)) {
  stop("Could not find Excel workbook: ", file_path,
       "\nEdit file_path near the top of this script and re-run.")
}
output_dir <- file.path(getwd(), "DATA485_Modeling5_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
cat("\nOutput folder: ", normalizePath(output_dir, winslash = "/"), "\n", sep = "")

# ---- 3. Load and validate ---------------------------------------------------
meps <- as.data.frame(readxl::read_excel(
  file_path, sheet = "Cleaned Data", na = c("", "NA", "N/A")
))
outcome <- "Total_Healthcare_Expenditures"
base_numeric <- c("Age", "Family_Income", "Years_Education")
utilization <- c("Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
                 "Dental_Visits", "Prescription_Fills", "Hospital_Discharges")
categorical <- c("Region", "Sex", "Race_Ethnicity", "Insurance_Coverage",
                 "Physical_Health_Status", "Mental_Health_Status")
full_predictors <- c(base_numeric, utilization, categorical)     # 15 predictors
noedu_predictors <- setdiff(full_predictors, "Years_Education") # 14 predictors
needed <- c(outcome, full_predictors)
missing_cols <- setdiff(needed, names(meps))
if (length(missing_cols)) {
  stop("Workbook is missing columns: ", paste(missing_cols, collapse = ", "))
}
numeric_cols <- c(outcome, base_numeric, utilization)
invalid_numeric <- numeric_cols[!vapply(meps[numeric_cols], is.numeric, logical(1))]
if (length(invalid_numeric)) {
  stop("Numeric variables imported as text: ", paste(invalid_numeric, collapse = ", "))
}
if (any(meps[[outcome]] < 0, na.rm = TRUE)) {
  stop("Negative healthcare expenditure values found: inspect the workbook.")
}
if (any(vapply(meps[utilization], function(x) any(x < 0, na.rm = TRUE), logical(1)))) {
  stop("Negative healthcare utilization counts found: inspect the workbook.")
}
for (v in categorical) meps[[v]] <- factor(meps[[v]])
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)
# Original workbook order is preserved; row indices below refer to this import.
meps$.Original_Data_Row <- seq_len(nrow(meps))

# ---- 4. Assess which observations can be included --------------------------
complete_full <- complete.cases(meps[c(outcome, full_predictors)])
complete_noedu <- complete.cases(meps[c(outcome, noedu_predictors)])
if (!all(which(complete_full) %in% which(complete_noedu))) {
  stop("Internal consistency error: full complete cases not contained in no-education set.")
}
base_rows <- which(complete_full)
extra_rows <- which(complete_noedu & !complete_full)
excluded_still <- which(!complete_noedu)

# Children/adult counts are based on known ages only; missing age shown separately.
child <- !is.na(meps$Age) & meps$Age < 18
adult <- !is.na(meps$Age) & meps$Age >= 18
share_of <- function(a, b) if (sum(b) > 0) 100 * sum(a & b) / sum(b) else NA_real_
sample_counts <- data.frame(
  Group = c("Entire dataset", "Original complete cases: 15 predictors",
            "Complete without education: 14 predictors", "Newly eligible (education omitted)",
            "Still excluded without education"),
  N = c(nrow(meps), length(base_rows), sum(complete_noedu), length(extra_rows),
        length(excluded_still)),
  Children_Known_Age = c(sum(child), sum(child & complete_full),
                         sum(child & complete_noedu), sum(child[extra_rows]),
                         sum(child[excluded_still])),
  Adults_Known_Age = c(sum(adult), sum(adult & complete_full),
                       sum(adult & complete_noedu), sum(adult[extra_rows]),
                       sum(adult[excluded_still])),
  Median_Expenditures = c(
    median(meps[[outcome]], na.rm = TRUE),
    median(meps[[outcome]][base_rows], na.rm = TRUE),
    median(meps[[outcome]][complete_noedu], na.rm = TRUE),
    if (length(extra_rows)) median(meps[[outcome]][extra_rows], na.rm = TRUE) else NA_real_,
    if (length(excluded_still)) median(meps[[outcome]][excluded_still], na.rm = TRUE) else NA_real_
  )
)
cat("\n=== MISSING EDUCATION / SAMPLE INCLUSION ===\n")
print(sample_counts, row.names = FALSE, digits = 5)
cat("\nOriginal child exclusion rate (% of known-age children): ",
    round(100 * sum(child & !complete_full) / sum(child), 2), "%\n", sep = "")
cat("After dropping education (% of known-age children): ",
    round(100 * sum(child & !complete_noedu) / sum(child), 2), "%\n", sep = "")
cat("Newly eligible with missing Years_Education: ", length(extra_rows), "\n", sep = "")
cat("NOTE: Fewer excluded rows does NOT prove selection bias is eliminated.\n")
write.csv(sample_counts, file.path(output_dir, "01_Inclusion_and_Children.csv"), row.names = FALSE)

# ---- 5. Reproduce previous train/test split exactly -------------------------
# IMPORTANT: data_model was sorted in original Excel row order in old script.
# This reproduces sample.int() from 05_initial_random_forest.R.
set.seed(485)
base_train_positions <- sort(sample.int(length(base_rows),
                                        size = floor(0.80 * length(base_rows))))
base_train_rows <- base_rows[base_train_positions]
base_test_rows <- base_rows[-base_train_positions]

# Reserve an independent held-out set from the newly eligible people too.
set.seed(488)
extra_train_positions <- if (length(extra_rows)) {
  sort(sample.int(length(extra_rows), size = floor(0.80 * length(extra_rows))))
} else integer(0)
extra_train_rows <- extra_rows[extra_train_positions]
extra_test_rows <- extra_rows[-extra_train_positions]

# Data frame row order for base train/test agrees with old scripts.
base_train <- meps[base_train_rows, , drop = FALSE]
base_test  <- meps[base_test_rows, , drop = FALSE]
expanded_train <- meps[c(base_train_rows, extra_train_rows), , drop = FALSE]
expanded_test <- meps[c(base_test_rows, extra_test_rows), , drop = FALSE]
newly_eligible_test <- meps[extra_test_rows, , drop = FALSE]
stopifnot(!any(base_test$.Original_Data_Row %in% expanded_train$.Original_Data_Row))
stopifnot(!any(newly_eligible_test$.Original_Data_Row %in% expanded_train$.Original_Data_Row))

cat("\n=== SPLIT COUNTS ===\n")
cat("Original full-model train: ", nrow(base_train), " | test: ", nrow(base_test), "\n", sep = "")
cat("Newly eligible train: ", length(extra_train_rows), " | test: ",
    length(extra_test_rows), "\n", sep = "")
cat("Expanded no-education train: ", nrow(expanded_train),
    " | expanded test: ", nrow(expanded_test), "\n", sep = "")
cat("All models will be compared on EXACTLY the same original test rows.\n")

# ---- 6. Fit six Random Forest experiments ----------------------------------
# We do NOT tune parameters here. We isolate changes in predictors, sample,
# and outcome scale before considering parameter tuning.
settings <- list(num.trees = 300, mtry = 3, min.node.size = 5,
                 respect.unordered.factors = "partition")
fit_forest <- function(train_data, feature_names, response, seed, label) {
  cat("\nFitting: ", label, " [", nrow(train_data), " training observations]...\n", sep = "")
  fit_data <- train_data[c(response, feature_names)]
  if (anyNA(fit_data)) stop("Missing model input in ", label)
  ranger::ranger(
    formula = reformulate(feature_names, response = response),
    data = fit_data,
    num.trees = settings$num.trees,
    mtry = settings$mtry,
    min.node.size = settings$min.node.size,
    respect.unordered.factors = settings$respect.unordered.factors,
    importance = "none",
    seed = seed
  )
}
# Common sample: test the isolated effects of dropping education / dollar target.
models <- list()
models$A_Full15_LogTarget <- fit_forest(
  base_train, full_predictors, "Log10_Expenditures", 487,
  "A: Previous 15-predictor log-target baseline")
models$B_NoEdu14_LogTarget_SameRows <- fit_forest(
  base_train, noedu_predictors, "Log10_Expenditures", 487,
  "B: Drop education; SAME training rows; log target")
models$C_Full15_DollarTarget <- fit_forest(
  base_train, full_predictors, outcome, 487,
  "C: Keep education; SAME training rows; dollar target")
models$D_NoEdu14_DollarTarget_SameRows <- fit_forest(
  base_train, noedu_predictors, outcome, 487,
  "D: Drop education; SAME training rows; dollar target")
# Expanded sample: now benefit from retaining previously excluded observations.
models$E_NoEdu14_LogTarget_MoreRows <- fit_forest(
  expanded_train, noedu_predictors, "Log10_Expenditures", 487,
  "E: Drop education; ADD eligible records; log target")
models$F_NoEdu14_DollarTarget_MoreRows <- fit_forest(
  expanded_train, noedu_predictors, outcome, 487,
  "F: Drop education; ADD eligible records; dollar target")

# ---- 7. Evaluate all models on ONE COMMON held-out test set ----------------
metrics <- function(actual, predicted) {
  if (length(actual) != length(predicted) || any(!is.finite(predicted))) {
    stop("Invalid predictions supplied to metrics().")
  }
  denom <- sum((actual - mean(actual))^2)
  c(MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    R2 = if (denom > 0) 1 - sum((actual - predicted)^2) / denom else NA_real_,
    Mean_Error_PredMinusActual = mean(predicted - actual),
    Mean_Prediction = mean(predicted))
}

make_predictions <- function(fit, new_data, name) {
  # Subset to just the predictors used by this forest. In particular, newly
  # eligible records may have missing education, which is not an input to
  # 14-predictor forests. Do not pass unused NA-filled columns to ranger.
  required_inputs <- if (grepl("Full15", name, fixed = TRUE)) {
    full_predictors
  } else {
    noedu_predictors
  }
  p <- as.numeric(predict(fit, data = new_data[required_inputs])$predictions)
  if (grepl("LogTarget", name, fixed = TRUE)) {
    # Forest directly predicts log10(Y+1). The dollar conversion is direct,
    # not generally an unbiased mean-spending estimate.
    log_pred <- p
    dollar_pred <- pmax(0, 10^p - 1)
  } else {
    # A dollar-target forest directly predicts Y. Nonnegative leaves mean
    # theoretical dollar predictions should also be >= 0; clip for safety.
    dollar_pred <- pmax(0, p)
    log_pred <- log10(dollar_pred + 1)
  }
  list(log = log_pred, dollar = dollar_pred)
}

score_one <- function(name, fitted, dat, group) {
  p <- make_predictions(fitted, dat, name)
  m_log <- metrics(dat$Log10_Expenditures, p$log)
  m_dollar <- metrics(dat[[outcome]], p$dollar)
  data.frame(
    Model = name, Evaluation_Group = group, N_Test = nrow(dat),
    MAE_Log10 = unname(m_log["MAE"]), RMSE_Log10 = unname(m_log["RMSE"]),
    R2_Log10 = unname(m_log["R2"]),
    MAE_Dollars = unname(m_dollar["MAE"]),
    RMSE_Dollars = unname(m_dollar["RMSE"]), R2_Dollars = unname(m_dollar["R2"]),
    Mean_Error_Dollars = unname(m_dollar["Mean_Error_PredMinusActual"]),
    Mean_Predicted_Dollars = unname(m_dollar["Mean_Prediction"]),
    Mean_Actual_Dollars = mean(dat[[outcome]])
  )
}

common_performance <- do.call(rbind, lapply(names(models), function(nm) {
  score_one(nm, models[[nm]], base_test, "Original held-out complete cases")
}))
row.names(common_performance) <- NULL
cat("\n=== MODEL COMPARISON: SAME ORIGINAL HELD-OUT TEST ROWS ===\n")
print(common_performance, row.names = FALSE, digits = 5)
cat("NOTE: Compare every model using the SAME test observations above.\n")
write.csv(common_performance,
          file.path(output_dir, "02_All_Models_Original_Common_Test.csv"), row.names = FALSE)

# New test people were never used to fit the expanded forests; ONLY models E,F
# can be evaluated, because original 15-input models need Years_Education.
if (nrow(newly_eligible_test) > 0) {
  new_performance <- do.call(rbind, lapply(
    c("E_NoEdu14_LogTarget_MoreRows", "F_NoEdu14_DollarTarget_MoreRows"),
    function(nm) score_one(nm, models[[nm]], newly_eligible_test,
                           "Newly eligible held-out records")
  ))
  cat("\n=== PERFORMANCE: NEWLY ELIGIBLE HELD-OUT RECORDS ===\n")
  print(new_performance, row.names = FALSE, digits = 5)
  write.csv(new_performance,
            file.path(output_dir, "03_Expanded_Models_Newly_Eligible_Test.csv"),
            row.names = FALSE)
}
expanded_performance <- do.call(rbind, lapply(
  c("E_NoEdu14_LogTarget_MoreRows", "F_NoEdu14_DollarTarget_MoreRows"),
  function(nm) score_one(nm, models[[nm]], expanded_test,
                         "All eligible 14-predictor test records")
))
cat("\n=== EXPANDED SAMPLE: ALL ELIGIBLE HELD-OUT ROWS ===\n")
print(expanded_performance, row.names = FALSE, digits = 5)
write.csv(expanded_performance,
          file.path(output_dir, "04_Expanded_Models_All_Eligible_Test.csv"), row.names = FALSE)

# ---- 8. Error profiles: zero spenders and high-cost patients ----------------
# Threshold calculated on base TRAINING observations only (no test leakage).
high_cost_threshold <- unname(quantile(base_train[[outcome]], 0.95, na.rm = TRUE))
cat("\nHigh-cost threshold (95th percentile of ORIGINAL TRAINING costs): $",
    format(round(high_cost_threshold, 2), big.mark = ","), "\n", sep = "")
subgroups <- list(
  Zero_Expenditures = base_test[[outcome]] == 0,
  Positive_Expenditures = base_test[[outcome]] > 0,
  High_Cost_AtLeast_Train_P95 = base_test[[outcome]] >= high_cost_threshold,
  All_Common_Test = rep(TRUE, nrow(base_test))
)
subgroup_rows <- list()
for (nm in names(models)) {
  prediction <- make_predictions(models[[nm]], base_test, nm)$dollar
  for (group_name in names(subgroups)) {
    flag <- subgroups[[group_name]]
    if (!sum(flag)) next
    actual <- base_test[[outcome]][flag]
    pred <- prediction[flag]
    subgroup_rows[[length(subgroup_rows) + 1L]] <- data.frame(
      Model = nm, Group = group_name, N = sum(flag),
      MAE_Dollars = mean(abs(actual - pred)),
      Mean_Error_PredMinusActual = mean(pred - actual),
      Mean_Actual_Dollars = mean(actual),
      Mean_Predicted_Dollars = mean(pred)
    )
  }
}
subgroup_results <- do.call(rbind, subgroup_rows)
cat("\n=== SUBGROUP DOLLAR ERRORS: SAME ORIGINAL TEST RECORDS ===\n")
print(subgroup_results, row.names = FALSE, digits = 5)
write.csv(subgroup_results, file.path(output_dir, "05_Subgroup_Error_Profiles.csv"),
          row.names = FALSE)

# ---- 9. Identify worst test errors for two candidate direct-dollar models ----
top_errors <- function(name, model_fit, dat, n = 10) {
  predicted <- make_predictions(model_fit, dat, name)$dollar
  actual <- dat[[outcome]]
  tab <- data.frame(
    Model = name,
    Person_ID = if ("Person_ID" %in% names(dat)) as.character(dat$Person_ID)
                else as.character(dat$.Original_Data_Row),
    Data_Row = dat$.Original_Data_Row,
    Actual_Dollars = actual,
    Predicted_Dollars = predicted,
    Signed_Error_PredMinusActual = predicted - actual,
    Absolute_Error_Dollars = abs(predicted - actual)
  )
  head(tab[order(-tab$Absolute_Error_Dollars), ], n)
}
worst <- rbind(
  top_errors("A_Full15_LogTarget", models$A_Full15_LogTarget, base_test),
  top_errors("C_Full15_DollarTarget", models$C_Full15_DollarTarget, base_test),
  top_errors("F_NoEdu14_DollarTarget_MoreRows", models$F_NoEdu14_DollarTarget_MoreRows,
             base_test)
)
cat("\n=== TEN LARGEST ERRORS PER KEY MODEL (ORIGINAL COMMON TEST) ===\n")
print(worst, row.names = FALSE, digits = 7)
write.csv(worst, file.path(output_dir, "06_Largest_Absolute_Dollar_Errors.csv"),
          row.names = FALSE)

# ---- 10. Simple chart and exported predictions ------------------------------
png(file.path(output_dir, "Dollar_MAE_Common_Test_Comparison.png"),
    width = 1500, height = 750, res = 140)
old_par <- par(no.readonly = TRUE)
par(mar = c(11, 5, 4, 1))
barplot(common_performance$MAE_Dollars,
        names.arg = common_performance$Model, las = 2, cex.names = 0.72,
        ylab = "MAE in dollars (lower is better)",
        main = "Modeling Attempt 5: Common held-out test comparison")
par(old_par)
dev.off()

selected_names <- c("A_Full15_LogTarget", "C_Full15_DollarTarget",
                    "E_NoEdu14_LogTarget_MoreRows", "F_NoEdu14_DollarTarget_MoreRows")
predictions_csv <- data.frame(
  Person_ID = if ("Person_ID" %in% names(base_test)) as.character(base_test$Person_ID)
              else as.character(base_test$.Original_Data_Row),
  Original_Data_Row = base_test$.Original_Data_Row,
  Actual_Dollars = base_test[[outcome]]
)
for (nm in selected_names) {
  predictions_csv[[nm]] <- make_predictions(models[[nm]], base_test, nm)$dollar
}
write.csv(predictions_csv,
          file.path(output_dir, "07_Common_Test_Dollar_Predictions.csv"), row.names = FALSE)

# ---- 11. Guidance for interpreting findings --------------------------------
cat("\n=== HOW TO INTERPRET THESE EXPERIMENTS ===\n")
cat("A vs B: impact of removing Years_Education WITHOUT changing observations.\n")
cat("A vs C: impact of predicting DOLLARS rather than LOG10 on SAME observations.\n")
cat("B vs E: effect of INCLUDING more complete 14-predictor training records.\n")
cat("D vs F: effect of INCLUDING more records in dollar-target model.\n")
cat("E vs F: log-target vs direct-dollar target on SAME larger training sample.\n")
cat("Only common-test comparisons should be used for A-through-F head-to-head.\n")
cat("Higher dollar R2 / lower dollar MAE & RMSE indicate dollar-scale gains.\n")
cat("Check high-cost and zero-spending subgroup errors before calling a model best.\n")
cat("Do NOT claim removal of education eliminates selection bias.\n")
cat("Do NOT treat direct log back-transform as an unbiased mean forecast.\n")
cat("Do NOT choose final hyperparameters by repeatedly optimizing on the test set.\n")
cat("\n=== EXPORTED OUTPUTS ===\n")
cat("Folder: ", normalizePath(output_dir, winslash = "/"), "\n", sep = "")
cat("01_Inclusion_and_Children.csv\n")
cat("02_All_Models_Original_Common_Test.csv\n")
cat("03_Expanded_Models_Newly_Eligible_Test.csv (if newly eligible records exist)\n")
cat("04_Expanded_Models_All_Eligible_Test.csv\n")
cat("05_Subgroup_Error_Profiles.csv\n")
cat("06_Largest_Absolute_Dollar_Errors.csv\n")
cat("07_Common_Test_Dollar_Predictions.csv\n")
cat("Dollar_MAE_Common_Test_Comparison.png\n")
cat("Excel source file was NOT modified.\n")
# =============================================================================