# =============================================================================
# DATA 485 | SINGLE-DIMENSION ANALYSIS
# =============================================================================

options(scipen = 999)

# ---- 1. Install/load the two packages used ----------------------------------
packages <- c("readxl", "ggplot2")
needed_packages <- setdiff(packages, rownames(installed.packages()))
if (length(needed_packages) > 0) install.packages(needed_packages)
invisible(lapply(packages, library, character.only = TRUE))

# ---- 2. Choose the exact cleaned workbook used by our team ------------------
# Change file_path if needed. If the path doesn't exist, RStudio opens a picker.
file_path <- Sys.getenv("MEPS_DATA_PATH", unset = file.path("data", "h243_Cleaned.xlsx"))
if (!file.exists(file_path)) {
  message("Choose h243_Cleaned.xlsx in the file picker.")
  file_path <- file.choose()
}
if (!file.exists(file_path)) stop("Please select an existing Excel file.")

output_dir <- file.path(dirname(file_path), "DATA485_Single_Dimension_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
cat("\nOutput directory: ", normalizePath(output_dir, winslash = "/"), "\n", sep = "")

# ---- 3. Import only the fields needed for the dimension analysis ------------
raw <- as.data.frame(readxl::read_excel(
  file_path,
  sheet = "Cleaned Data",
  na = c("", "NA", "N/A")
))

required <- c("Total_Healthcare_Expenditures", "Insurance_Coverage", "Region")
missing_fields <- setdiff(required, names(raw))
if (length(missing_fields)) {
  stop("Missing columns: ", paste(missing_fields, collapse = ", "))
}

spending <- suppressWarnings(as.numeric(raw$Total_Healthcare_Expenditures))
if (any(spending < 0, na.rm = TRUE)) {
  stop("Found negative expenditure amounts; inspect the source workbook.")
}
if (all(is.na(spending))) stop("No valid numeric expenditure amounts found.")

clean_label <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "N/A")] <- NA_character_
  x
}
insurance <- clean_label(raw$Insurance_Coverage)
region <- clean_label(raw$Region)

# Compare the known dimension levels. Keep unknown / missing categories OUT of
# the statistical model, but report their counts so exclusions are transparent.
insurance_levels <- c("Any Private", "Public Only", "Uninsured")
region_levels <- c("Northeast", "Midwest", "South", "West")

# ---- 4. One function for each dimension ------------------------------------
analyze_dimension <- function(label, group_vector, allowed_levels, filename_tag) {
  eligible <- !is.na(spending) & group_vector %in% allowed_levels
  dat <- data.frame(
    Spending = spending[eligible],
    Group = factor(group_vector[eligible], levels = allowed_levels)
  )
  dat$Log10_Spending <- log10(dat$Spending + 1)
  if (nrow(dat) < 5 || nlevels(droplevels(dat$Group)) < 2) {
    stop("Too few valid observations for ", label)
  }
  dat$Group <- droplevels(dat$Group)

  # Descriptive results for slides: sample size, mean, median, zero share.
  group_summary <- do.call(rbind, lapply(levels(dat$Group), function(level) {
    y <- dat$Spending[dat$Group == level]
    data.frame(
      Dimension = label,
      Category = level,
      N = length(y),
      Average_USD = round(mean(y), 2),
      Median_USD = round(median(y), 2),
      Percent_Zero_Spending = round(100 * mean(y == 0), 2),
      stringsAsFactors = FALSE
    )
  }))
  rownames(group_summary) <- NULL

  # This is a ONE-DIMENSION regression/ANOVA: only Group predicts log10(Y+1).
  fit <- lm(Log10_Spending ~ Group, data = dat)
  fit_summary <- summary(fit)
  f_stat <- unname(fit_summary$fstatistic["value"])
  df1 <- unname(fit_summary$fstatistic["numdf"])
  df2 <- unname(fit_summary$fstatistic["dendf"])
  p_val <- pf(f_stat, df1, df2, lower.tail = FALSE)
  model_result <- data.frame(
    Dimension = label,
    Formula = paste0("log10(Expenditures + 1) ~ ", filename_tag),
    N = nrow(dat),
    Number_of_Groups = nlevels(dat$Group),
    R_Squared_Log10 = round(fit_summary$r.squared, 6),
    Adjusted_R_Squared_Log10 = round(fit_summary$adj.r.squared, 6),
    F_Statistic = round(f_stat, 4),
    DF_Numerator = df1,
    DF_Denominator = df2,
    P_Value = signif(p_val, 6),
    Residual_SE_Log10 = round(fit_summary$sigma, 6),
    stringsAsFactors = FALSE
  )

  # Save a plain-text statistical printout for the modeling appendix.
  sink(file.path(output_dir, paste0(filename_tag, "_Regression_Details.txt")))
  cat("DATA 485 | One-dimension statistical model: ", label, "\n\n", sep = "")
  cat("Outcome: log10(Total_Healthcare_Expenditures + 1)\n")
  cat("Only predictor: ", label, "\n", sep = "")
  cat("This is a one-factor regression (equivalent to a one-way ANOVA).\n\n")
  print(fit_summary)
  cat("\nANOVA table\n")
  print(anova(fit))
  cat("\nCategory reference level: ", levels(dat$Group)[1], "\n", sep = "")
  sink()

  write.csv(group_summary,
            file.path(output_dir, paste0(filename_tag, "_Group_Summary.csv")),
            row.names = FALSE)

  # Comparison of mean versus median: the same type of figure used in our BI
  # work; don't treat differences as causal or as national weighted estimates.
  chart_data <- rbind(
    data.frame(Category = group_summary$Category, Metric = "Average",
               USD = group_summary$Average_USD),
    data.frame(Category = group_summary$Category, Metric = "Median",
               USD = group_summary$Median_USD)
  )
  chart_data$Category <- factor(chart_data$Category,
                                levels = group_summary$Category)
  chart_data$Metric <- factor(chart_data$Metric,
                              levels = c("Average", "Median"))
  dollar_labels <- function(x) paste0("$", format(round(x), big.mark = ",",
                                                   trim = TRUE, scientific = FALSE))
  p <- ggplot2::ggplot(chart_data,
                       ggplot2::aes(x = Category, y = USD, fill = Metric)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72),
                      width = 0.64) +
    ggplot2::geom_text(
      ggplot2::aes(label = dollar_labels(USD)),
      position = ggplot2::position_dodge(width = 0.72),
      vjust = -0.35, size = 4
    ) +
    ggplot2::scale_fill_manual(values = c("Average" = "#4472C4",
                                          "Median" = "#ED7D31")) +
    ggplot2::scale_y_continuous(labels = dollar_labels,
                                expand = ggplot2::expansion(mult = c(0, 0.18))) +
    ggplot2::labs(
      title = paste("Annual Healthcare Expenditures by", label),
      subtitle = "2022 MEPS | Cleaned sample | Dollars per respondent",
      x = NULL, y = "Annual expenditures (USD)", fill = NULL,
      caption = "Unweighted sample summaries; only known groups included"
    ) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 18),
      plot.subtitle = ggplot2::element_text(size = 12),
      legend.position = "top",
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = 12),
      plot.caption = ggplot2::element_text(size = 9)
    )
  ggplot2::ggsave(file.path(output_dir, paste0(filename_tag, "_Slide_Chart.png")),
                  plot = p, width = 10, height = 5.5, dpi = 200, bg = "white")

  cat("\n=== ", toupper(label), " ===\n", sep = "")
  print(group_summary, row.names = FALSE)
  cat(sprintf("One-dimension regression: n=%s | log10 R2=%.4f | F(%.0f, %.0f)=%.2f | p=%s\n",
              format(nrow(dat), big.mark = ","), fit_summary$r.squared,
              df1, df2, f_stat, format.pval(p_val, digits = 3, eps = 0.0001)))
  excluded <- sum(!eligible)
  cat("Rows not in this comparison (missing spending, missing/unknown category): ",
      excluded, "\n", sep = "")
  list(summary = group_summary, model = model_result)
}

insurance_results <- analyze_dimension("Insurance Coverage", insurance,
                                       insurance_levels, "Insurance")
region_results <- analyze_dimension("Region", region,
                                    region_levels, "Region")

combined_models <- rbind(insurance_results$model, region_results$model)
combined_groups <- rbind(insurance_results$summary, region_results$summary)