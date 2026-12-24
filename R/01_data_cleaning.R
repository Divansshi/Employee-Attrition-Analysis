# Data cleaning for all four objectives.
# Input : data/employee_attrition.csv
# Output: data/employee_attrition_cleaned.csv
# Run from the project folder, before the other scripts.

library(tidyverse)
library(skimr)


# ============================================================================
# DATA IMPORT (SHARED)
# ============================================================================

cat("Data Import\n")

raw <- read.csv("data/employee_attrition.csv",
                stringsAsFactors = FALSE,
                na.strings        = c("", "NA", "N/A"))

cat("Raw dataset dimensions:", nrow(raw), "rows x", ncol(raw), "columns\n")
cat("\nFull dataset overview:\n")
skim(raw)


# ============================================================================
# ====== H1/H2 VARIABLES CLEANING ======
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("H1/H2 VARIABLES: Hypothesis 1 and 2 Cleaning\n")
cat("============================================================================\n\n")

# Subset only the columns needed for H1 and H2 (+ Attrition target variable)
h_vars <- c("Attrition",
            # H1
            "MonthlyIncome", "DailyRate", "PercentSalaryHike", "StockOptionLevel",
            # H2
            "JobSatisfaction", "EnvironmentSatisfaction",
            "RelationshipSatisfaction", "WorkLifeBalance")

df_raw <- raw[, h_vars]

cat("\nSubset dimensions:", nrow(df_raw), "rows x", ncol(df_raw), "columns\n")
cat("\nFirst 6 rows of raw subset:\n")
print(head(df_raw))

cat("\nInitial missing values:\n")
print(colSums(is.na(df_raw)))


# DATA CLEANING

cat("\nData Cleaning\n")

df <- df_raw   # preserve df_raw for reference


# Validate and encode Attrition column 
cat("\nValidate and encode Attrition column\n")
cat("Current Attrition values:\n")
print(table(df$Attrition, useNA = "always"))

# "yes", "YES", "Yes", "1"  -> "Yes"
# "no",  "NO",  "No",  "0"  -> "No"
# Dictionary-based mapping handles all variants
attrition_dict <- list(
  "Yes" = c("yes", "1"),
  "No"  = c("no",  "0")
)

df$Attrition <- tolower(trimws(as.character(df$Attrition)))

for (key in names(attrition_dict)) {
  df$Attrition[df$Attrition %in% attrition_dict[[key]]] <- key
}

# Any remaining non-conforming value -> NA
df$Attrition[!df$Attrition %in% c("Yes", "No")] <- NA

# Encode as binary factor (No = reference level)
df$Attrition <- factor(df$Attrition, levels = c("No", "Yes"))

cat("Attrition after standardisation:\n")
print(table(df$Attrition, useNA = "always"))

# Clean ordinal variables, remove stray characters
cat("\nClean ordinal variables (remove stray '?' and '_')\n")

ordinal_vars <- c("JobSatisfaction", "EnvironmentSatisfaction",
                  "RelationshipSatisfaction", "WorkLifeBalance",
                  "StockOptionLevel")

cat("Dirty entries per variable before cleaning:\n")
for (v in ordinal_vars) {
  n_dirty <- sum(grepl("[?_]", df[[v]]), na.rm = TRUE)
  cat(sprintf("  %-30s %d dirty entries\n", v, n_dirty))
}

# Cleaning function
to_int <- function(col) {
  as.integer(gsub("[?_]+$", "", col))
}

df[ordinal_vars] <- lapply(df[ordinal_vars], to_int)

cat("All ordinal variables cleaned and converted to integer.\n")


# Coerce continuous variables to numeric
# MonthlyIncome, DailyRate, PercentSalaryHike should be numeric
cat("\nCoerce continuous variables to numeric\n")

num_vars <- c("MonthlyIncome", "DailyRate", "PercentSalaryHike")

df[num_vars] <- lapply(df[num_vars], function(col) {
  suppressWarnings(as.numeric(col))
})

cat("Continuous variables coerced: MonthlyIncome, DailyRate, PercentSalaryHike\n")


# Out-of-range validation for ordinal variables
# Satisfaction variables -> 1, 2, 3, 4 (Low / Medium / High / Very High)
# StockOptionLevel -> 0, 1, 2, 3
# Any value outside the defined scale is invalid -> set to NA
cat("\nValidate ordinal value ranges\n")

ordinal_ranges <- list(
  JobSatisfaction          = 1:4,
  EnvironmentSatisfaction  = 1:4,
  RelationshipSatisfaction = 1:4,
  WorkLifeBalance          = 1:4,
  StockOptionLevel         = 0:3
)

for (v in names(ordinal_ranges)) {
  bad <- !df[[v]] %in% ordinal_ranges[[v]] & !is.na(df[[v]])
  if (sum(bad) > 0) {
    cat(sprintf("  %-30s %d out-of-range values -> NA\n", v, sum(bad)))
    df[[v]][bad] <- NA
  } else {
    cat(sprintf("  %-30s All values within valid range.\n", v))
  }
}


# Remove rows where Attrition is NA
cat("\nRemove rows with missing Attrition\n")
cat("Missing values per variable:\n")
print(colSums(is.na(df)))

rows_before <- nrow(df)

# Remember which raw rows are kept. kNN() resets the row names, so they can't be
# used later to match these rows to the H3/H4 columns.
kept_rows <- which(!is.na(df$Attrition))
df <- df[!is.na(df$Attrition), ]

cat(sprintf("\nRows removed (NA Attrition): %d | Remaining: %d\n",
            rows_before - nrow(df), nrow(df)))

cat("Remaining NAs in analysis variables:\n")
print(colSums(is.na(df)))

cat("\nKNN imputation (k = 5):\n")

vars_to_impute <- c(num_vars, ordinal_vars)

df <- VIM::kNN(df, variable = vars_to_impute, k = 5)

# Drop the indicator columns kNN adds (e.g. MonthlyIncome_imp)
df <- df[, !grepl("_imp$", names(df))]

cat("KNN imputation complete.\n")
cat("\nMissing values after imputation:\n")
print(colSums(is.na(df)))


# Check for and remove duplicate rows
cat("\nDuplicate row check\n")

n_dup <- sum(duplicated(df))
cat(sprintf("Duplicate rows found: %d\n", n_dup))
if (n_dup > 0) {
  kept_rows <- kept_rows[!duplicated(df)]
  df <- df[!duplicated(df), ]
  cat(sprintf("Duplicates removed. Remaining rows: %d\n", nrow(df)))
} else {
  cat("No duplicate rows: dataset integrity confirmed.\n")
}


# Encode ordinal variables as ordered factors
# Convert integer codes to labelled ordered factors 
cat("\nEncode ordinal variables as ordered factors\n")

df$JobSatisfaction <- factor(df$JobSatisfaction,
                             levels  = 1:4,
                             labels  = c("Low", "Medium", "High", "Very High"),
                             ordered = TRUE)

df$EnvironmentSatisfaction <- factor(df$EnvironmentSatisfaction,
                                     levels  = 1:4,
                                     labels  = c("Low", "Medium", "High", "Very High"),
                                     ordered = TRUE)

df$RelationshipSatisfaction <- factor(df$RelationshipSatisfaction,
                                      levels  = 1:4,
                                      labels  = c("Low", "Medium", "High", "Very High"),
                                      ordered = TRUE)

df$WorkLifeBalance <- factor(df$WorkLifeBalance,
                             levels  = 1:4,
                             labels  = c("Low", "Medium", "High", "Very High"),
                             ordered = TRUE)

df$StockOptionLevel <- factor(df$StockOptionLevel,
                              levels  = 0:3,
                              labels  = c("None", "Low", "Medium", "High"),
                              ordered = TRUE)

cat("Ordered factors created for all ordinal variables.\n")

cat("\nCleaned dataset structure:\n")
str(df)


# DATA VALIDATION

cat("\nData Validation\n")

# Confirm no missing values remain
cat("\nMissing values after full cleaning:\n")
na_check <- colSums(is.na(df))
print(na_check)
if (all(na_check == 0)) {
  cat("PASS: No missing values remaining.\n")
} else {
  cat("WARNING: Missing values still present. Review cleaning steps.\n")
}

# Attrition distribution
cat("\nAttrition distribution:\n")
print(table(df$Attrition))
cat(sprintf("Attrition rate: %.1f%%\n", mean(df$Attrition == "Yes") * 100))

# Continuous variable summaries by group
cat("\nContinuous variable summaries by Attrition group:\n")
for (v in num_vars) {
  cat(sprintf("\n  %s:\n", v))
  print(tapply(df[[v]], df$Attrition, summary))
}

# Ordinal variable range check
cat("\nOrdinal variable level distributions:\n")
for (v in ordinal_vars) {
  cat(sprintf("\n  %s:\n", v))
  print(table(df[[v]], useNA = "always"))
}

# Cross-tabulation of ordinal vars x Attrition
cat("\nOrdinal variables cross-tabulated with Attrition:\n")
for (v in c(ordinal_vars)) {
  cat(sprintf("\n  %s x Attrition:\n", v))
  print(table(df[[v]], df$Attrition, dnn = c(v, "Attrition")))
}

# Cleaning Summary
cat("\nCleaning Summary\n")
cat(sprintf("  Original rows              : %d\n", nrow(df_raw)))
cat(sprintf("  Final rows                 : %d\n", nrow(df)))
cat(sprintf("  Final columns              : %d\n", ncol(df)))
cat(sprintf("  Attrition handling         : encoded as factor (No / Yes)\n"))
cat(sprintf("  Ordinal vars cleaned       : stray '?' and '_' removed\n"))
cat(sprintf("  vars imputed               : knnimputation \n"))
cat(sprintf("  Duplicates removed         : %d\n", n_dup))
cat("\nCleaned dataset (H1/H2) is ready. Object name: df\n")


# ============================================================================
# ====== H3/H4 VARIABLES CLEANING ======
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("H3/H4 VARIABLES: Hypothesis 3 and 4 Cleaning\n")
cat("============================================================================\n\n")

#check for whats going wrong
unique(raw$DistanceFromHome)
unique(raw$OverTime)
unique(raw$YearsWithCurrManager)
unique(raw$NumCompaniesWorked)
unique(raw$JobInvolvement)
unique(raw$JobLevel)
unique(raw$YearsSinceLastPromotion)
unique(raw$TrainingTimesLastYear)

#include all var to clean (with ? and _ -> assumption made x? and x_ just means x)
vars_to_clean <- c(
  "DistanceFromHome",
  "YearsWithCurrManager",
  "NumCompaniesWorked",
  "JobInvolvement",
  "JobLevel",
  "YearsSinceLastPromotion",
  "TrainingTimesLastYear"
)

#clean all the ? and _
raw[vars_to_clean] <- lapply(raw[vars_to_clean], function(x) {
  x <- gsub("\\?", "", x)
  x <- gsub("_", "", x)
  x
})

#now whats left is No and Yes for overtime
#standardise to lower (there is No no and NO)
raw$OverTime <- trimws(tolower(raw$OverTime))

#convert all no and yes to 1 and 0
raw$OverTime[raw$OverTime %in% c("1", "yes")] <- "2"
raw$OverTime[raw$OverTime %in% c("0", "no")]  <- "1"

#converts numerical into factor according to the doc
raw$OverTime <- factor(
  raw$OverTime,
  levels = c("1", "2"),
  labels = c("No", "Yes")
)

raw$JobInvolvement <- factor(
  as.numeric(raw$JobInvolvement),
  levels = c(1, 2, 3, 4),
  labels = c("Low", "Medium", "High", "Very High")
)

#converts numerical variables to numeric
raw$DistanceFromHome        <- as.numeric(raw$DistanceFromHome)
raw$YearsWithCurrManager    <- as.numeric(raw$YearsWithCurrManager)
raw$NumCompaniesWorked      <- as.numeric(raw$NumCompaniesWorked)
raw$JobLevel                <- as.numeric(raw$JobLevel)
raw$YearsSinceLastPromotion <- as.numeric(raw$YearsSinceLastPromotion)
raw$TrainingTimesLastYear   <- as.numeric(raw$TrainingTimesLastYear)

#check missing values
selected_vars <- c(
  "DistanceFromHome",
  "OverTime",
  "YearsWithCurrManager",
  "NumCompaniesWorked",
  "JobInvolvement",
  "JobLevel",
  "YearsSinceLastPromotion",
  "TrainingTimesLastYear"
)

print(colSums(is.na(raw[selected_vars])))

cat("\nKNN imputation (k = 5):\n")

vars_to_impute_h3h4 <- c(selected_vars)

raw <- VIM::kNN(raw, variable = vars_to_impute_h3h4, k = 5)

raw <- raw[, !grepl("_imp$", names(raw))]

cat("KNN imputation complete.\n")
print(colSums(is.na(raw[selected_vars])))

#check unique to be safe
unique(raw$DistanceFromHome)
unique(raw$OverTime)
unique(raw$YearsWithCurrManager)
unique(raw$NumCompaniesWorked)
unique(raw$JobInvolvement)
unique(raw$JobLevel)
unique(raw$YearsSinceLastPromotion)
unique(raw$TrainingTimesLastYear)

#check cleaned structure
str(raw[, c(
  "DistanceFromHome",
  "OverTime",
  "YearsWithCurrManager",
  "NumCompaniesWorked",
  "JobInvolvement",
  "JobLevel",
  "YearsSinceLastPromotion",
  "TrainingTimesLastYear"
)])

#check cleaned summary
summary(raw[, c(
  "DistanceFromHome",
  "YearsWithCurrManager",
  "NumCompaniesWorked",
  "JobLevel",
  "YearsSinceLastPromotion",
  "TrainingTimesLastYear"
)])


# ============================================================================
# MERGE AND EXPORT (CLEANED VARIABLES ONLY)
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("MERGING AND EXPORT\n")
cat("============================================================================\n\n")

# Extract only the cleaned variables from H3/H4
h3h4_vars <- c(
  "DistanceFromHome",
  "OverTime",
  "YearsWithCurrManager",
  "NumCompaniesWorked",
  "JobInvolvement",
  "JobLevel",
  "YearsSinceLastPromotion",
  "TrainingTimesLastYear"
)

# Extract corresponding rows from raw for the H3/H4 variables
raw_cleaned <- raw[kept_rows, h3h4_vars]

# Stop if the two halves don't describe the same employees
raw_attrition <- tolower(trimws(raw$Attrition[kept_rows]))
stopifnot(all((raw_attrition %in% c("yes", "1")) == (df$Attrition == "Yes")))

# Combine df (H1/H2 cleaned) with raw_cleaned (H3/H4 cleaned)
final_dataset <- cbind(df, raw_cleaned)

cat("Final cleaned dataset dimensions:", nrow(final_dataset), "rows x", ncol(final_dataset), "columns\n")
cat("\nFinal cleaned variables:\n")
cat("  From H1/H2 :", paste(names(df), collapse = ", "), "\n")
cat("  From H3/H4 :", paste(h3h4_vars, collapse = ", "), "\n")

cat("\nFinal dataset structure:\n")
str(final_dataset)

# Save cleaned dataset with only cleaned variables
write.csv(final_dataset, "data/employee_attrition_cleaned.csv", row.names = FALSE)
cat("\nCleaned dataset saved: data/employee_attrition_cleaned.csv\n")
cat("Contains ONLY cleaned variables from all hypotheses (H1, H2, H3, H4).\n")

cat("\n============================================================================\n")
cat("PROCESSING COMPLETE\n")
cat("============================================================================\n")
