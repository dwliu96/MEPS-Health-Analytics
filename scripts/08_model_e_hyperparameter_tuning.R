# =============================================================================
# DATA 485 | MODELING 5: TUNE MODEL E (14-PREDICTOR LOG-TARGET RANDOM FOREST)
# =============================================================================
options(scipen = 99)

# ---- 1. Packages ------------------------------------------------------------
needed_packages <- c("readxl", "ranger")
missing_packages <- setdiff(needed_packages, rownames(installed.packages()))
if (length(missing_packages)) install.packages(missing_packages)

# ---- 2. Input ---------------------------------------------------------------
file_path <- Sys.getenv("MEPS_DATA_PATH", unset = file.path("data", "h243_Cleaned.xlsx"))
if (!file.exists(file_path)) {
  stop("Excel workbook not found. Edit file_path near the top of this script:\n",
       file_path)
}
output_dir <- file.path(getwd(), "DATA485_Modeling5_Tuning_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

meps <- as.data.frame(readxl::read_excel(
  file_path, sheet = "Cleaned Data", na = c("", "NA", "N/A")
))
outcome <- "Total_Healthcare_Expenditures"
base_numeric <- c("Age", "Family_Income", "Years_Education")
utilization <- c("Office_Based_Visits", "Outpatient_Visits", "ER_Visits",
                 "Dental_Visits", "Prescription_Fills", "Hospital_Discharges")
categorical <- c("Region", "Sex", "Race_Ethnicity", "Insurance_Coverage",
                 "Physical_Health_Status", "Mental_Health_Status")
full_predictors <- c(base_numeric, utilization, categorical)
predictors <- setdiff(full_predictors, "Years_Education")  # Model E = 14 predictors
required <- c(outcome, full_predictors)
missing_columns <- setdiff(required, names(meps))
if (length(missing_columns)) {
  stop("Missing columns: ", paste(missing_columns, collapse = ", "))
}
for (nm in categorical) meps[[nm]] <- factor(meps[[nm]])
if (any(meps[[outcome]] < 0, na.rm = TRUE)) stop("Negative expenditures found.")
meps$Log10_Expenditures <- log10(meps[[outcome]] + 1)
meps$.Original_Data_Row <- seq_len(nrow(meps))

# ---- 3. Reproduce Model E sample and splits ---------------------------------
full_rows <- which(complete.cases(meps[c(outcome, full_predictors)]))
noedu_rows <- which(complete.cases(meps[c(outcome, predictors)]))
extra_rows <- setdiff(noedu_rows, full_rows)

set.seed(485)
base_train_pos <- sort(sample.int(length(full_rows),
                                  size = floor(0.80 * length(full_rows))))
base_train_rows <- full_rows[base_train_pos]
base_test_rows <- full_rows[-base_train_pos]
set.seed(488)
extra_train_pos <- sort(sample.int(length(extra_rows),
                                   size = floor(0.80 * length(extra_rows))))
extra_train_rows <- extra_rows[extra_train_pos]
extra_test_rows <- extra_rows[-extra_train_pos]

train <- meps[c(base_train_rows, extra_train_rows), , drop = FALSE]
original_test <- meps[base_test_rows, , drop = FALSE]
new_test <- meps[extra_test_rows, , drop = FALSE]
stopifnot(!anyNA(train[c(outcome, predictors)]))
stopifnot(!any(train$.Original_Data_Row %in%
                 c(original_test$.Original_Data_Row, new_test$.Original_Data_Row)))
cat("\n=== MODEL E DATA CHECK ===\n")
cat("Number of predictors:", length(predictors), "\n")
cat("Expanded training observations:", nrow(train), "\n")
cat("Previously examined original test observations:", nrow(original_test), "\n")
cat("Previously examined newly eligible test observations:", nrow(new_test), "\n")
if (nrow(train) != 17639 || nrow(original_test) != 4109 || nrow(new_test) != 302) {
  warning("Counts differ from your previous Modeling 5 results. Check data file/sheet.")
}

# ---- 4. Reproducible five-fold cross-validation -----------------------------
# The fold assignment and the seed within each fold are SHARED across models.
# Train solely on four folds, evaluate on the fifth fold.
set.seed(5605)
fold_id <- sample(rep(seq_len(5), length.out = nrow(train)))
num_trees <- 300
num_threads <- 2L  # Set 1 for a less CPU-intensive run.
formula_rf <- stats::reformulate(predictors, response = "Log10_Expenditures")

# Baseline Model E is INCLUDED as mtry=3, min.node.size=5.
grid <- expand.grid(
  mtry = c(2L, 3L, 5L, 8L),
  min.node.size = c(3L, 5L, 10L),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
cat("\n=== CROSS-VALIDATION PLAN ===\n")
cat("Candidates:", nrow(grid), "| Folds: 5 | Trees per forest:", num_trees, "\n")
cat("Selection rule: Lowest mean DOLLAR-SCALE MAE across folds.\n")

fit_rf <- function(training, mtry, node_size, seed) {
  ranger::ranger(
    formula = formula_rf,
    data = training[c("Log10_Expenditures", predictors)],
    num.trees = num_trees,
    mtry = as.integer(mtry),
    min.node.size = as.integer(node_size),
    importance = "none",
    respect.unordered.factors = "partition",
    seed = as.integer(seed),
    num.threads = num_threads,
    verbose = FALSE
  )
}

calc_metrics <- function(actual, predicted) {
  stopifnot(length(actual) == length(predicted),
            !anyNA(actual), all(is.finite(predicted)))
  d <- sum((actual - mean(actual))^2)
  c(MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    R2 = if (d > 0) 1 - sum((actual - predicted)^2) / d else NA_real_)
}

fold_results <- vector("list", nrow(grid) * 5L)
ri <- 0L
for (gi in seq_len(nrow(grid))) {
  m <- grid$mtry[gi]
  node <- grid$min.node.size[gi]
  cat(sprintf("\nCandidate %d/%d: mtry=%d; min.node.size=%d\n",
              gi, nrow(grid), m, node))
  for (fold in 1:5) {
    cv_train <- train[fold_id != fold, , drop = FALSE]
    cv_valid <- train[fold_id == fold, , drop = FALSE]
    forest <- fit_rf(cv_train, m, node, seed = 487L + fold)
    pred_log <- as.numeric(predict(forest, data = cv_valid[predictors])$predictions)
    pred_dollars <- pmax(0, 10^pred_log - 1)
    dmet <- calc_metrics(cv_valid[[outcome]], pred_dollars)
    lmet <- calc_metrics(cv_valid$Log10_Expenditures, pred_log)
    ri <- ri + 1L
    fold_results[[ri]] <- data.frame(
      mtry = m, min.node.size = node, Fold = fold,
      N_Validation = nrow(cv_valid),
      Dollar_MAE = unname(dmet["MAE"]),
      Dollar_RMSE = unname(dmet["RMSE"]),
      Dollar_R2 = unname(dmet["R2"]),
      Log10_MAE = unname(lmet["MAE"]),
      Log10_RMSE = unname(lmet["RMSE"]),
      Log10_R2 = unname(lmet["R2"])
    )
    cat(sprintf("  Fold %d: dollar MAE $%.2f | log10 R2 %.4f\n",
                fold, dmet["MAE"], lmet["R2"]))
  }
}
fold_table <- do.call(rbind, fold_results)
write.csv(fold_table, file.path(output_dir, "01_Individual_CV_Folds.csv"),
          row.names = FALSE)

# Summarize all candidates, keeping the 5-fold average for each score.
group <- interaction(fold_table$mtry, fold_table$min.node.size, drop = TRUE)
cv_groups <- split(fold_table, group)
cv_summary <- do.call(rbind, lapply(cv_groups, function(g) {
  data.frame(
    mtry = g$mtry[1], min.node.size = g$min.node.size[1],
    Mean_Dollar_MAE = mean(g$Dollar_MAE),
    SD_Dollar_MAE = stats::sd(g$Dollar_MAE),
    Mean_Dollar_RMSE = mean(g$Dollar_RMSE),
    Mean_Dollar_R2 = mean(g$Dollar_R2),
    Mean_Log10_MAE = mean(g$Log10_MAE),
    Mean_Log10_RMSE = mean(g$Log10_RMSE),
    Mean_Log10_R2 = mean(g$Log10_R2)
  )
}))
row.names(cv_summary) <- NULL
cv_summary <- cv_summary[order(cv_summary$Mean_Dollar_MAE,
                               cv_summary$Mean_Dollar_RMSE), , drop = FALSE]

cat("\n=== FIVE-FOLD CV MODEL E TUNING RESULTS (SORTED BY DOLLAR MAE) ===\n")
print(cv_summary, row.names = FALSE, digits = 5)
write.csv(cv_summary, file.path(output_dir, "02_CV_Tuning_Rankings.csv"),
          row.names = FALSE)

baseline <- cv_summary[cv_summary$mtry == 3 & cv_summary$min.node.size == 5, , drop = FALSE]
best <- cv_summary[1, , drop = FALSE]
cv_compare <- rbind(
  data.frame(Model = "Baseline_E", baseline),
  data.frame(Model = "CV_Selected_E", best)
)
cat("\n=== BASELINE VS CV-SELECTED SETTINGS ===\n")
print(cv_compare, row.names = FALSE, digits = 5)
cat("\nSelected mtry:", best$mtry, "| selected min.node.size:",
    best$min.node.size, "| trees:", num_trees, "\n")
write.csv(cv_compare, file.path(output_dir, "03_CV_Baseline_vs_Selected.csv"),
          row.names = FALSE)

# ---- 5. Refit baseline and selected settings on expanded training set -------
# Only AFTER cross-validation chooses the settings do we inspect the reused
# holdout scores. We do not change the selected settings based on those scores.
fit_baseline <- fit_rf(train, 3L, 5L, seed = 487L)
fit_selected <- fit_rf(train, best$mtry, best$min.node.size, seed = 487L)

score_test <- function(fitted, which_model, dataset, group_name) {
  pred_log <- as.numeric(predict(fitted, data = dataset[predictors])$predictions)
  pred_dollar <- pmax(0, 10^pred_log - 1)
  md <- calc_metrics(dataset[[outcome]], pred_dollar)
  ml <- calc_metrics(dataset$Log10_Expenditures, pred_log)
  data.frame(
    Model = which_model, Group = group_name, N_Test = nrow(dataset),
    Dollar_MAE = unname(md["MAE"]), Dollar_RMSE = unname(md["RMSE"]),
    Dollar_R2 = unname(md["R2"]),
    Log10_MAE = unname(ml["MAE"]), Log10_RMSE = unname(ml["RMSE"]),
    Log10_R2 = unname(ml["R2"])
  )
}
check_results <- do.call(rbind, lapply(
  list(
    list(name = "Original_Common_Test_Already_Viewed", data = original_test),
    list(name = "Newly_Eligible_Test_Already_Viewed", data = new_test)
  ), function(g) {
    rbind(score_test(fit_baseline, "Baseline_E", g$data, g$name),
          score_test(fit_selected, "CV_Selected_E", g$data, g$name))
  }
))
cat("\n=== DESCRIPTIVE CHECKS ON PREVIOUSLY EXAMINED TEST ROWS ===\n")
print(check_results, row.names = FALSE, digits = 5)
cat("CAUTION: The holdouts were already examined in Modeling 5 and cannot\n")
cat("be described as completely untouched final test data after repeated selection.\n")
write.csv(check_results, file.path(output_dir, "04_Previously_Viewed_Holdout_Comparison.csv"),
          row.names = FALSE)

# ---- 6. Make a simple visualization of the CV dollar MAE ranking ------------
png(file.path(output_dir, "CV_Tuning_Dollar_MAE.png"),
    width = 1600, height = 950, res = 150)
oldpar <- par(no.readonly = TRUE)
par(mar = c(12, 5, 4, 1))
shown <- head(cv_summary, 12)
barplot(shown$Mean_Dollar_MAE,
        names.arg = paste0("mtry=", shown$mtry,
                           "\nnode=", shown$min.node.size),
        las = 2, cex.names = 0.8,
        ylab = "Five-fold mean dollar MAE (lower is better)",
        main = "Random Forest Model E — Hyperparameter Tuning")
par(oldpar)
dev.off()

cat("\n=== SAVED RESULTS ===\n")
cat(normalizePath(output_dir, winslash = "/"), "\n")
cat("01_Individual_CV_Folds.csv\n")
cat("02_CV_Tuning_Rankings.csv\n")
cat("03_CV_Baseline_vs_Selected.csv\n")
cat("04_Previously_Viewed_Holdout_Comparison.csv\n")
cat("CV_Tuning_Dollar_MAE.png\n")
cat("Source Excel workbook was NOT modified.\n")
# =============================================================================