# =============================================================================
# DATA 485 | PROGRESS LOG 4 |
# 1) Selection concern from excluding incomplete observations
# 2) Retransformation bias when converting log10(Y + 1) predictions to dollars
# =============================================================================

# 1. LOAD PACKAGES AND DATA ---------------------------------------------------
packages <- c("readxl", "ranger")
to_install <- setdiff(packages, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(packages, library, character.only = TRUE))

file_path <- Sys.getenv("MEPS_DATA_PATH", unset = file.path("data", "h243_Cleaned.xlsx"))
if (!file.exists(file_path)) {
  stop("File not found. Edit file_path at top of script to your updated 17-column Excel workbook.")
}
meps <- as.data.frame(readxl::read_excel(
  file_path, sheet = "Cleaned Data", na = c("", "NA", "N/A")
))

outcome <- "Total_Healthcare_Expenditures"
unchanged_numeric <- c("Age", "Family_Income", "Years_Education")
utilization <- c("Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
                 "Dental_Visits", "Prescription_Fills", "Hospital_Discharges")
categorical <- c("Region", "Sex", "Race_Ethnicity", "Insurance_Coverage",
                 "Physical_Health_Status", "Mental_Health_Status")
predictors <- c(unchanged_numeric, utilization, categorical)
required <- c(outcome, predictors)
absent <- setdiff(required, names(meps))
if (length(absent)) stop("Missing columns: ", paste(absent, collapse = ", "))
if (any(!vapply(meps[c(outcome, unchanged_numeric, utilization)],
                is.numeric, logical(1)))) {
  stop("Numeric columns were imported as text; inspect Excel column types.")
}
if (any(meps[[outcome]] < 0, na.rm = TRUE)) stop("Negative expenditures found.")
if (any(vapply(meps[utilization], function(z) any(z < 0, na.rm = TRUE),
               logical(1)))) stop("Negative utilization counts found.")

output_dir <- file.path(getwd(), "DATA485_Professor_Feedback_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 2. INVESTIGATE SELECTION BIAS RISK -----------------------------------------
# The earlier two expanded models used complete cases for this exact set of
# 15 predictors and one outcome. We compare these rows against excluded rows.
complete <- complete.cases(meps[required])
meps$Model_Group <- ifelse(complete, "Included", "Excluded")

pct <- function(condition) mean(condition, na.rm = TRUE) * 100
# Use denominator ALL rows within group (including missing Age), explicitly.
share <- function(condition) sum(condition, na.rm = TRUE) / length(condition) * 100
summarize_group <- function(dat, label) {
  y <- dat[[outcome]]
  data.frame(
    Group = label, N = nrow(dat),
    Mean_Age_Known = mean(dat$Age, na.rm = TRUE),
    Median_Age_Known = median(dat$Age, na.rm = TRUE),
    Age_Missing_N = sum(is.na(dat$Age)),
    Under18_Pct_All_Rows = share(dat$Age < 18),
    Expenditures_Mean = mean(y, na.rm = TRUE),
    Expenditures_Median = median(y, na.rm = TRUE),
    Zero_Expenditure_Pct = share(y == 0),
    High_Expenditure_Pct = share(y > 15632.5),
    Public_Only_Insurance_Pct = share(dat$Insurance_Coverage == "Public Only"),
    Any_Private_Insurance_Pct = share(dat$Insurance_Coverage == "Any Private")
  )
}
selection_summary <- rbind(
  summarize_group(meps[complete, , drop = FALSE], "Included"),
  summarize_group(meps[!complete, , drop = FALSE], "Excluded"),
  summarize_group(meps, "Entire Dataset")
)
cat("\n=== SELECTION BIAS INVESTIGATION: INCLUDED VS EXCLUDED ===\n")
print(selection_summary, row.names = FALSE, digits = 5)
cat("\nMissing values by required predictor:\n")
missing_by_variable <- data.frame(
  Variable = required,
  Missing_N = vapply(meps[required], function(z) sum(is.na(z)), integer(1))
)
missing_by_variable$Missing_Pct <- 100 * missing_by_variable$Missing_N / nrow(meps)
print(missing_by_variable[order(-missing_by_variable$Missing_N), ],
      row.names = FALSE, digits = 4)

known_child <- !is.na(meps$Age) & meps$Age < 18
known_adult <- !is.na(meps$Age) & meps$Age >= 18
child_excl_pct <- 100 * sum(known_child & !complete) / sum(known_child)
adult_excl_pct <- 100 * sum(known_adult & !complete) / sum(known_adult)
cat("\n=== AGE-DEPENDENT EXCLUSION ===\n")
cat("Known-age children under 18:", sum(known_child),
    "| excluded:", sum(known_child & !complete),
    "| excluded %:", round(child_excl_pct, 2), "\n")
cat("Known-age adults 18+:", sum(known_adult),
    "| excluded:", sum(known_adult & !complete),
    "| excluded %:", round(adult_excl_pct, 2), "\n")
cat("Missing education among known-age children:",
    sum(known_child & is.na(meps$Years_Education)), "\n")
cat("NOTE: This reveals systematic complete-case selection, not the exact\n",
    "amount or direction of bias in any one model coefficient.\n", sep = "")

write.csv(selection_summary,
          file.path(output_dir, "Selection_Included_vs_Excluded.csv"),
          row.names = FALSE)
write.csv(missing_by_variable,
          file.path(output_dir, "Missingness_By_Variable.csv"),
          row.names = FALSE)

png(file.path(output_dir, "Selection_Bias_Comparison.png"),
    width = 1150, height = 670, res = 125)
barplot(
  rbind(selection_summary$Under18_Pct_All_Rows[1:2],
        selection_summary$Zero_Expenditure_Pct[1:2],
        selection_summary$Public_Only_Insurance_Pct[1:2]),
  beside = TRUE,
  names.arg = c("Included", "Excluded"),
  legend.text = c("Under age 18", "Zero spending", "Public-only insurance"),
  args.legend = list(x = "topleft", bty = "n"),
  ylab = "Percent of group", ylim = c(0, 90),
  main = "Complete-case exclusion: differences between groups"
)
dev.off()

# 3. REPRODUCE THE SAME TRAIN/TEST COMPARISON AS PREVIOUS SCRIPTS -------------
# No missing-value imputation is done here. This isolates the retransformation
# comparison on the exact same complete-case sample used previously.
for (v in categorical) meps[[v]] <- factor(meps[[v]])
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)
for (v in utilization) meps[[paste0("Log_", v)]] <- log1p(meps[[v]])
model_data <- droplevels(meps[complete, , drop = FALSE])
set.seed(485)
train_idx <- sort(sample.int(nrow(model_data),
                             size = floor(0.80 * nrow(model_data))))
train <- droplevels(model_data[train_idx, , drop = FALSE])
test <- model_data[-train_idx, , drop = FALSE]
cat("\n=== MATCHED EVALUATION SAMPLE ===\n")
cat("Complete cases:", nrow(model_data), "| train:", nrow(train),
    "| held-out test:", nrow(test), "\n")

metrics <- function(actual, predicted) {
  if (any(!is.finite(predicted))) stop("Nonfinite predictions encountered.")
  c(MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    R2 = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2),
    Mean_Error = mean(predicted - actual),
    Average_Prediction = mean(predicted))
}
actual_dollars <- test[[outcome]]
log_to_dollars <- function(log_pred, smear = 1) pmax(0, (10^log_pred) * smear - 1)

# 4. MULTIPLE REGRESSION: DIRECT VS SMEARING ---------------------------------
reg_formula <- reformulate(
  c(unchanged_numeric, paste0("Log_", utilization), categorical),
  response = "Log10_Expenditures"
)
lm_fit <- lm(reg_formula, data = train)
lm_train_pred <- as.numeric(predict(lm_fit, newdata = train))
lm_test_pred <- as.numeric(predict(lm_fit, newdata = test))
reg_resid <- train$Log10_Expenditures - lm_train_pred

# Duan smearing, based on train-set residuals from log10(Y+1) fit.
reg_smear <- mean(10^reg_resid)
cat("\n=== RETRANSFORMATION: REGRESSION TRAINING SMEARING FACTOR ===\n")
cat("Smearing factor (mean(10^training_residual)):",
    format(reg_smear, digits = 8), "\n")
cat("Direct predicted dollars = max(0, 10^log_prediction - 1)\n")
cat("Smeared predicted dollars = max(0, 10^log_prediction * factor - 1)\n")
cat("Smearing addresses mean retransformation under assumptions;\n",
    "it can worsen dollar prediction errors and does not fix omitted variables.\n")

# Exploratory 5-bin conditional smearing: residual variability is not constant.
# Fit bins AND smearing factors using TRAIN ONLY, not test outcomes.
cutpoints <- unique(as.numeric(quantile(lm_train_pred,
                                         probs = c(.2, .4, .6, .8),
                                         na.rm = TRUE)))
train_bin <- findInterval(lm_train_pred, cutpoints) + 1L
test_bin <- findInterval(lm_test_pred, cutpoints) + 1L
k_bins <- length(cutpoints) + 1L
bin_smear <- vapply(seq_len(k_bins), function(b) {
  z <- 10^reg_resid[train_bin == b]
  if (length(z) >= 30) mean(z) else reg_smear
}, numeric(1))

# 5. RANDOM FOREST: DIRECT VS EXPLORATORY OOB SMEARING ------------------------
# A forest is not a simple log-linear error model. OOB-based global smearing is
# only a sensitivity check; it is NOT guaranteed to yield mean-unbiased dollars.
rf_formula <- reformulate(predictors, response = "Log10_Expenditures")
set.seed(487)
rf_fit <- ranger::ranger(
  formula = rf_formula, data = train,
  num.trees = 300, min.node.size = 5,
  importance = "none", respect.unordered.factors = "partition", seed = 487
)
rf_test_pred <- as.numeric(predict(rf_fit, data = test)$predictions)
rf_oob_pred <- as.numeric(rf_fit$predictions)
rf_oob_resid <- train$Log10_Expenditures - rf_oob_pred
rf_smear <- mean(10^rf_oob_resid, na.rm = TRUE)
cat("\n=== RETRANSFORMATION: RANDOM FOREST EXPLORATORY OOB FACTOR ===\n")
cat("OOB-derived factor:", format(rf_smear, digits = 8), "\n")
cat("This factor is exploratory: forest residual distributions can vary with X.\n")

candidates <- list(
  Regression_Direct = log_to_dollars(lm_test_pred),
  Regression_Global_Smearing = log_to_dollars(lm_test_pred, reg_smear),
  Regression_5Bin_Smearing = log_to_dollars(lm_test_pred, bin_smear[test_bin]),
  Random_Forest_Direct = log_to_dollars(rf_test_pred),
  Random_Forest_Exploratory_OOB_Smearing = log_to_dollars(rf_test_pred, rf_smear)
)
results <- do.call(rbind, lapply(names(candidates), function(method) {
  data.frame(Method = method,
             t(metrics(actual_dollars, candidates[[method]])),
             row.names = NULL)
}))

cat("\n=== HELD-OUT DOLLAR PERFORMANCE: RETRANSFORMATION METHODS ===\n")
cat("Actual mean expenditure in test set:", round(mean(actual_dollars), 2), "\n")
print(results, row.names = FALSE, digits = 6)
cat("\n=== REGRESSION CONDITIONAL SMEARING: TRAINING QUINTILES ===\n")
print(data.frame(Fitted_Bin = seq_len(k_bins),
                 Training_N = tabulate(train_bin, nbins = k_bins),
                 Smearing_Factor = bin_smear), row.names = FALSE, digits = 6)
cat("CAUTION: These factors may be unstable due to extreme expenditures.\n")

write.csv(results,
          file.path(output_dir, "Retransformation_Test_Comparison.csv"),
          row.names = FALSE)
write.csv(data.frame(
  Person_ID = if ("Person_ID" %in% names(test)) as.character(test$Person_ID)
              else seq_len(nrow(test)),
  Actual_Dollars = actual_dollars,
  Regression_Direct = candidates$Regression_Direct,
  Regression_Global_Smearing = candidates$Regression_Global_Smearing,
  Regression_5Bin_Smearing = candidates$Regression_5Bin_Smearing,
  Random_Forest_Direct = candidates$Random_Forest_Direct,
  Random_Forest_Exploratory_OOB_Smearing = candidates$Random_Forest_Exploratory_OOB_Smearing
), file.path(output_dir, "Retransformation_Test_Predictions.csv"), row.names = FALSE)

cat("\n=== OUTPUT FILES ===\n")
cat("Results folder:", normalizePath(output_dir, winslash = "/"), "\n")
cat("1. Selection_Included_vs_Excluded.csv\n")
cat("2. Missingness_By_Variable.csv\n")
cat("3. Selection_Bias_Comparison.png\n")
cat("4. Retransformation_Test_Comparison.csv\n")
cat("5. Retransformation_Test_Predictions.csv\n")
cat("No changes were made to the original Excel dataset.\n")