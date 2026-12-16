# DATA485: REVISED PRELIMINARY ANALYSIS (includes Hospital_Discharges)
# Input must be the 17-column updated Cleaned Data worksheet.
# No values are modified or saved back to Excel.

# 1. PACKAGES -----------------------------------------------------
packages <- c("readxl", "dplyr", "ggplot2", "e1071", "corrplot", "car")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))

# 2. IMPORT DATA --------------------------------------------------
# Team members: update file_path to your local copy of the workbook.
file_path <- "C:/Users/dliu4/OneDrive/School/DATA485/Dataset/h243_Cleaned.xlsx"
meps <- read_excel(file_path, sheet = "Cleaned Data", na = c("", "NA", "N/A"))
if (!"Hospital_Discharges" %in% names(meps)) {
  stop("Hospital_Discharges not found. Check that you selected the updated 17-column workbook.")
}
if (nrow(meps) != 22431) warning("Record count differs from the previously checked 22,431 rows.")

cat("\n=== DATASET OVERVIEW ===\n")
cat("Observations:", nrow(meps), "\nVariables:", ncol(meps), "\n")

# 3. MISSING VALUES -----------------------------------------------
missing_summary <- data.frame(
  Variable = names(meps),
  Missing_Count = colSums(is.na(meps)),
  Missing_Percent = round(colMeans(is.na(meps)) * 100, 2)
)
cat("\n=== MISSING VALUES BY VARIABLE ===\n")
print(missing_summary, row.names = FALSE)
cat("Total missing cells:", sum(is.na(meps)), "\n")
cat("Rows with at least one missing value:", sum(!complete.cases(meps)), "\n")
cat("Complete rows:", sum(complete.cases(meps)), "\n")

# 4. NUMERICAL VARIABLES -----------------------------------------
numeric_data <- meps %>%
  select(
    Total_Healthcare_Expenditures, Age, Family_Income, Years_Education,
    Office_Based_Visits, Outpatient_Visits, ER_Visits,
    Dental_Visits, Prescription_Fills, Hospital_Discharges
  )

# 5. SKEWNESS -----------------------------------------------------
skewness_values <- sapply(
  numeric_data,
  function(x) e1071::skewness(x, na.rm = TRUE, type = 2)
)
skewness_table <- data.frame(
  Variable = names(skewness_values),
  Skewness = round(skewness_values, 3),
  Classification = ifelse(abs(skewness_values) > 1, "Highly skewed", "Not highly skewed")
)
cat("\n=== SKEWNESS ===\n")
print(skewness_table, row.names = FALSE)

# 6. CORRELATION MATRIX AND ALL UNIQUE PAIRS ---------------------
cor_matrix <- cor(numeric_data, use = "pairwise.complete.obs", method = "pearson")
cat("\n=== PEARSON CORRELATION MATRIX ===\n")
print(round(cor_matrix, 3))

cor_pairs <- as.data.frame(as.table(cor_matrix))
names(cor_pairs) <- c("Variable_1", "Variable_2", "Correlation")
cor_pairs <- cor_pairs %>%
  mutate(
    Variable_1 = as.character(Variable_1),
    Variable_2 = as.character(Variable_2)
  ) %>%
  filter(Variable_1 < Variable_2) %>%
  arrange(desc(abs(Correlation)))
cat("\n=== ALL UNIQUE CORRELATION PAIRS ===\n")
print(cor_pairs, row.names = FALSE)
cat("\n=== CORRELATION PAIRS WITH |r| >= 0.70 ===\n")
print(cor_pairs %>% filter(abs(Correlation) >= 0.70), row.names = FALSE)

# Original heatmap labels and settings, unchanged.
corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  order = "hclust",
  addCoef.col = "black",
  number.cex = 0.6,
  tl.col = "black",
  tl.srt = 45,
  diag = FALSE
)

# 7. INITIAL VIF CHECK --------------------------------------------
model_vif <- lm(
  Total_Healthcare_Expenditures ~ Age + Family_Income + Years_Education +
    Office_Based_Visits + Outpatient_Visits + ER_Visits +
    Dental_Visits + Prescription_Fills + Hospital_Discharges,
  data = meps
)
cat("\n=== INITIAL NUMERICAL-PREDICTOR VIF ===\n")
print(round(car::vif(model_vif), 3))
cat("Observations used for VIF model:", nobs(model_vif), "\n")

# 8. INVESTIGATE MISSING EDUCATION -------------------------------
cat("\n=== MISSING EDUCATION BY AGE ===\n")
education_by_age <- meps %>%
  filter(is.na(Years_Education)) %>%
  count(Age, sort = FALSE)
print(education_by_age, n = Inf)

cat("\n=== EDUCATION MISSINGNESS BY AGE GROUP ===\n")
education_age_summary <- meps %>%
  mutate(Age_Group = case_when(
    Age < 18 ~ "Under 18",
    Age >= 18 ~ "18 and older",
    TRUE ~ "Age missing"
  )) %>%
  group_by(Age_Group) %>%
  summarise(
    Total = n(),
    Missing_Education = sum(is.na(Years_Education)),
    Missing_Percent = round(mean(is.na(Years_Education)) * 100, 2),
    .groups = "drop"
  )
print(education_age_summary)
# Age groups above are for reporting only; no education values are recoded.

# 9. EXPENDITURE OUTLIERS AND ZERO VALUES ------------------------
x <- meps$Total_Healthcare_Expenditures
q1 <- unname(quantile(x, 0.25, na.rm = TRUE))
q3 <- unname(quantile(x, 0.75, na.rm = TRUE))
upper_limit <- q3 + 1.5 * (q3 - q1)
outliers <- meps %>% filter(Total_Healthcare_Expenditures > upper_limit)
cat("\n=== IQR OUTLIER CHECK ===\n")
cat("Upper IQR threshold ($):", upper_limit, "\n")
cat("Potential outliers:", nrow(outliers), "\n")
cat("Potential outliers (%):", round(100 * nrow(outliers) / nrow(meps), 2), "\n")
cat("\n=== TOP 20 EXPENDITURES ===\n")
print(meps %>%
        arrange(desc(Total_Healthcare_Expenditures)) %>%
        select(Person_ID, Total_Healthcare_Expenditures) %>%
        head(20))
cat("\n=== EXPENDITURE PERCENTILES ===\n")
print(quantile(x, probs = c(0.5, 0.75, 0.9, 0.95, 0.99, 0.999, 1), na.rm = TRUE))
cat("\n=== ZERO AND POSITIVE EXPENDITURES ===\n")
print(meps %>% summarise(
  Total_Observations = n(),
  Zero_Expenditures = sum(Total_Healthcare_Expenditures == 0, na.rm = TRUE),
  Positive_Expenditures = sum(Total_Healthcare_Expenditures > 0, na.rm = TRUE),
  Zero_Percent = round(mean(Total_Healthcare_Expenditures == 0, na.rm = TRUE) * 100, 2)
))

# 10. LOG10(EXPENDITURES + 1) ------------------------------------
# Add a column to R's in-memory data; the original Excel file is unchanged.
if (any(x < 0, na.rm = TRUE)) stop("Negative expenditures found: review before log transformation.")
meps$Log10_Expenditures <- log10(meps$Total_Healthcare_Expenditures + 1)
cat("\n=== ORIGINAL VS LOG10 SKEWNESS ===\n")
cat("Original:", e1071::skewness(x, na.rm = TRUE, type = 2), "\n")
cat("Log10(x + 1):", e1071::skewness(meps$Log10_Expenditures, na.rm = TRUE, type = 2), "\n")

print(ggplot(meps, aes(x = Total_Healthcare_Expenditures)) +
        geom_histogram(bins = 50, fill = "steelblue", color = "white") +
        labs(title = "Original Healthcare Expenditures",
             x = "Annual Expenditures ($)", y = "Number of Individuals") +
        theme_minimal())

print(ggplot(meps, aes(x = Log10_Expenditures)) +
        geom_histogram(bins = 50, fill = "steelblue", color = "white") +
        labs(title = "Log10-Transformed Healthcare Expenditures",
             x = "log10(Annual Expenditures + 1)", y = "Number of Individuals") +
        theme_minimal())

# 11. INITIAL MULTIPLE LINEAR REGRESSION -------------------------
# Exploratory model: numerical predictors only, no train/test split yet.
# lm() automatically omits rows with missing model predictors.
model_log <- lm(
  Log10_Expenditures ~ Age + Family_Income + Years_Education +
    Office_Based_Visits + Outpatient_Visits + ER_Visits +
    Dental_Visits + Prescription_Fills + Hospital_Discharges,
  data = meps
)
cat("\n=== INITIAL LOG10 REGRESSION ===\n")
print(summary(model_log))
cat("Total observations:", nrow(meps), "\n")
cat("Observations used:", nobs(model_log), "\n")
cat("Observations excluded:", nrow(meps) - nobs(model_log), "\n")

# 12. REGRESSION DIAGNOSTICS -------------------------------------
# These plots appear in RStudio's Plots pane.
old_par <- par(no.readonly = TRUE)
par(mfrow = c(2, 2))
plot(model_log)
par(old_par)

