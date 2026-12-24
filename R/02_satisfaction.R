# Author: Anisha Wong Yu Xin

# Objective 1:
# To investigate whether employees' satisfaction levels, including
# job satisfaction, environment satisfaction, relationship satisfaction,
# and work-life balance, have a significant impact on employee attrition.
#
# Analysis 1-1:
# What is the overall distribution of employee attrition and satisfaction levels?

# Analysis 1-2:
# Which satisfaction dimension has the strongest influence on employee attrition?
#
# Analysis 1-3:
# Is there a significant difference in satisfaction levels between employees
# who left and those who stayed?
#
# Analysis 1-4:
# Which combination of low satisfaction dimensions most strongly predicts
# an employee's decision to leave the company?
#
# Analysis 1-5:
# Do employees with consistently low scores across all four satisfaction
# dimensions have a significantly higher attrition rate compared to those
# who score low in only one dimension?


# Load libraries
library(dplyr)
library(ggplot2)
library(tidyr)
library(broom)
library(randomForest)
library(stringr)

# With Rscript, save every chart to outputs/figures instead of Rplots.pdf
if (!interactive()) {
  png("outputs/figures/satisfaction_%02d.png", width = 1500, height = 1000, res = 150)
}

# Import cleaned dataset
data <- read.csv("data/employee_attrition_cleaned.csv", stringsAsFactors = FALSE)

# Validate cleaned dataset
str(data)
summary(data)
colSums(is.na(data))
sum(duplicated(data))

# Data Transformation for Analysis
# Changing the cleaned dataset into a format that is easier for analysis
analysis_data <- data %>%
  mutate(
    # Convert Attrition into binary
    # Yes = 1 means employee left
    # No = 0 means employee stayed
    AttritionBinary = case_when(
      Attrition == "Yes" ~ 1,
      Attrition == "No" ~ 0
    ),
    
    # Convert satisfaction levels into numeric scores
    JobSatScore = case_when(
      JobSatisfaction == "Low" ~ 1,
      JobSatisfaction == "Medium" ~ 2,
      JobSatisfaction == "High" ~ 3,
      JobSatisfaction == "Very High" ~ 4
    ),
    
    EnvSatScore = case_when(
      EnvironmentSatisfaction == "Low" ~ 1,
      EnvironmentSatisfaction == "Medium" ~ 2,
      EnvironmentSatisfaction == "High" ~ 3,
      EnvironmentSatisfaction == "Very High" ~ 4
    ),
    
    RelSatScore = case_when(
      RelationshipSatisfaction == "Low" ~ 1,
      RelationshipSatisfaction == "Medium" ~ 2,
      RelationshipSatisfaction == "High" ~ 3,
      RelationshipSatisfaction == "Very High" ~ 4
    ),
    
    WlbScore = case_when(
      WorkLifeBalance == "Low" ~ 1,
      WorkLifeBalance == "Medium" ~ 2,
      WorkLifeBalance == "High" ~ 3,
      WorkLifeBalance == "Very High" ~ 4
    ),
    
    # Low satisfaction indicators
    LowJobSat = ifelse(JobSatScore == 1, 1, 0),
    LowEnvSat = ifelse(EnvSatScore == 1, 1, 0),
    LowRelSat = ifelse(RelSatScore == 1, 1, 0),
    LowWLB = ifelse(WlbScore == 1, 1, 0),
    
    # Count number of low satisfaction dimensions
    LowSatisfactionCount = LowJobSat + LowEnvSat + LowRelSat + LowWLB
  )

# ============================================================
# Analysis 1-1:
# What is the overall distribution of employee attrition and satisfaction levels?
# ============================================================

# Summary statistics for satisfaction dimensions
summary(analysis_data[, c(
  "JobSatisfaction",
  "EnvironmentSatisfaction",
  "RelationshipSatisfaction",
  "WorkLifeBalance"
)])

# Mean and standard deviation
data.frame(
  Dimension = c(
    "Job Satisfaction",
    "Environment Satisfaction",
    "Relationship Satisfaction",
    "Work-Life Balance"
  ),
  Mean = c(
    mean(analysis_data$JobSatScore),
    mean(analysis_data$EnvSatScore),
    mean(analysis_data$RelSatScore),
    mean(analysis_data$WlbScore)
  ),
  SD = c(
    sd(analysis_data$JobSatScore),
    sd(analysis_data$EnvSatScore),
    sd(analysis_data$RelSatScore),
    sd(analysis_data$WlbScore)
  )
)

# Frequency
table(analysis_data$Attrition)

# Percentage
prop.table(
  table(analysis_data$Attrition)
) * 100

# Satisfaction Score Frequency
table(analysis_data$JobSatisfaction)

table(analysis_data$EnvironmentSatisfaction)

table(analysis_data$RelationshipSatisfaction)

table(analysis_data$WorkLifeBalance)

# Attrition Distribution Bar Chart: shows the distribution of employee attrition 
#in the company
attrition_summary <- as.data.frame(
  table(analysis_data$Attrition)
)

colnames(attrition_summary) <- c("Attrition", "Count")

ggplot(attrition_summary,
       aes(x = "", y = Count, fill = Attrition)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(
    title = "Employee Attrition Distribution"
  ) +
  theme_void()

# Satisfaction Score Distribution Bar Chart: presents the frequency distribution 
#of satisfaction scores across the four satisfaction dimensions
sat_long <- data %>%
  pivot_longer(
    cols = c(
      JobSatisfaction,
      EnvironmentSatisfaction,
      RelationshipSatisfaction,
      WorkLifeBalance
    ),
    names_to = "Dimension",
    values_to = "Score"
  )

ggplot(
  sat_long,
  aes(
    x = factor(Score)
  )
) +
  geom_bar() +
  facet_wrap(~Dimension) +
  labs(
    title = "Distribution of Satisfaction Scores",
    x = "Satisfaction Score",
    y = "Number of Employees"
  ) +
  theme_minimal()

# ============================================================
# Analysis 1-2:
# Which satisfaction dimension has the strongest influence on attrition?
# ============================================================

# Logistic Regression
model_1_1 <- glm(
  AttritionBinary ~ JobSatScore + EnvSatScore + RelSatScore + WlbScore,
  data = analysis_data,
  family = binomial
)

summary(model_1_1)


# Odds ratio result
odds_ratio_result <- exp(cbind(
  OddsRatio = coef(model_1_1),
  confint(model_1_1)
))

print(odds_ratio_result)

# Odds Ratio Table
odds_ratio_table <- data.frame(
  Dimension = c(
    "Job Satisfaction",
    "Environment Satisfaction",
    "Relationship Satisfaction",
    "Work-Life Balance"
  ),
  OddsRatio = c(
    odds_ratio_result["JobSatScore", "OddsRatio"],
    odds_ratio_result["EnvSatScore", "OddsRatio"],
    odds_ratio_result["RelSatScore", "OddsRatio"],
    odds_ratio_result["WlbScore", "OddsRatio"]
  ),
  LowerCI = c(
    odds_ratio_result["JobSatScore", "2.5 %"],
    odds_ratio_result["EnvSatScore", "2.5 %"],
    odds_ratio_result["RelSatScore", "2.5 %"],
    odds_ratio_result["WlbScore", "2.5 %"]
  ),
  UpperCI = c(
    odds_ratio_result["JobSatScore", "97.5 %"],
    odds_ratio_result["EnvSatScore", "97.5 %"],
    odds_ratio_result["RelSatScore", "97.5 %"],
    odds_ratio_result["WlbScore", "97.5 %"]
  )
)

print(odds_ratio_table)

# Odds Ratio Plot: shows how each satisfaction dimension affects the odds of employee attrition
ggplot(odds_ratio_table, aes(x = OddsRatio, y = reorder(Dimension, OddsRatio))) +
  geom_point(size = 3) +
  geom_errorbarh(
    aes(xmin = LowerCI, xmax = UpperCI),
    height = 0.2
  ) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(
    title = "Odds Ratio Plot of Satisfaction Dimensions on Employee Attrition",
    x = "Odds Ratio with 95% Confidence Interval",
    y = "Satisfaction Dimension"
  ) +
  theme_minimal()

# Predicted Probability Plot: To show how attrition probability changes when 
#satisfaction increases
# Create prediction data from satisfaction score 1 to 4
score_range <- seq(1, 4, by = 1)

# Use mean values for other satisfaction dimensions
mean_job <- mean(analysis_data$JobSatScore, na.rm = TRUE)
mean_env <- mean(analysis_data$EnvSatScore, na.rm = TRUE)
mean_rel <- mean(analysis_data$RelSatScore, na.rm = TRUE)
mean_wlb <- mean(analysis_data$WlbScore, na.rm = TRUE)

# Create prediction data for each satisfaction dimension
pred_data <- bind_rows(
  data.frame(
    Dimension = "Job Satisfaction",
    Score = score_range,
    JobSatScore = score_range,
    EnvSatScore = mean_env,
    RelSatScore = mean_rel,
    WlbScore = mean_wlb
  ),
  data.frame(
    Dimension = "Environment Satisfaction",
    Score = score_range,
    JobSatScore = mean_job,
    EnvSatScore = score_range,
    RelSatScore = mean_rel,
    WlbScore = mean_wlb
  ),
  data.frame(
    Dimension = "Relationship Satisfaction",
    Score = score_range,
    JobSatScore = mean_job,
    EnvSatScore = mean_env,
    RelSatScore = score_range,
    WlbScore = mean_wlb
  ),
  data.frame(
    Dimension = "Work-Life Balance",
    Score = score_range,
    JobSatScore = mean_job,
    EnvSatScore = mean_env,
    RelSatScore = mean_rel,
    WlbScore = score_range
  )
)

# Predict probability of attrition
pred_data$Predicted_Probability <- predict(
  model_1_1,
  newdata = pred_data,
  type = "response"
)

# Predicted probability plot
ggplot(pred_data, aes(x = Score, y = Predicted_Probability, color = Dimension)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  labs(
    title = "Predicted Probability of Attrition by Satisfaction Dimension",
    x = "Satisfaction Score",
    y = "Predicted Probability of Attrition",
    color = "Satisfaction Dimension"
  ) +
  theme_minimal()

# ============================================================
# Additional Feature 1-2:
# Satisfaction Dimension Ranking Lollipop Chart
# helps rank the satisfaction dimensions clearly from strongest to weakest.
# ============================================================
ranking_table <- odds_ratio_table %>%
  mutate(
    ReductionPercent = (1 - OddsRatio) * 100,
    Significant = ifelse(LowerCI > 1 | UpperCI < 1, "Yes", "No")
  ) %>%
  arrange(desc(ReductionPercent))

print(ranking_table)

ggplot(
  ranking_table,
  aes(x = reorder(Dimension, -ReductionPercent), y = ReductionPercent)
) +
  geom_segment(
    aes(
      x = reorder(Dimension, -ReductionPercent),
      xend = reorder(Dimension, -ReductionPercent),
      y = 0,
      yend = ReductionPercent
    )
  ) +
  geom_point(size = 5) +
  geom_text(
    aes(label = round(ReductionPercent, 2)),
    vjust = -1
  ) +
  labs(
    title = "Satisfaction Dimension Ranking by Reduction in Attrition Odds",
    x = "Satisfaction Dimension",
    y = "Reduction in Attrition Odds (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1)
  )


# ============================================================
# Analysis 1-3:
# Is there a significant difference in satisfaction levels between
# employees who left and those who stayed?
# ============================================================

# Wilcoxon Rank-Sum Test
wilcox_job <- wilcox.test(JobSatScore ~ Attrition, data = analysis_data)
wilcox_env <- wilcox.test(EnvSatScore ~ Attrition, data = analysis_data)
wilcox_rel <- wilcox.test(RelSatScore ~ Attrition, data = analysis_data)
wilcox_wlb <- wilcox.test(WlbScore ~ Attrition, data = analysis_data)

wilcox_results <- data.frame(
  SatisfactionDimension = c(
    "Job Satisfaction",
    "Environment Satisfaction",
    "Relationship Satisfaction",
    "Work-Life Balance"
  ),
  P_Value = c(
    wilcox_job$p.value,
    wilcox_env$p.value,
    wilcox_rel$p.value,
    wilcox_wlb$p.value
  )
)

wilcox_results$Significant <- ifelse(wilcox_results$P_Value < 0.05, "Yes", "No")

print(wilcox_results)


# Mean satisfaction table
long_satisfaction <- analysis_data %>%
  select(
    Attrition,
    JobSatScore,
    EnvSatScore,
    RelSatScore,
    WlbScore
  ) %>%
  pivot_longer(
    cols = c(JobSatScore, EnvSatScore, RelSatScore, WlbScore),
    names_to = "SatisfactionDimension",
    values_to = "Score"
  ) %>%
  mutate(
    SatisfactionDimension = recode(
      SatisfactionDimension,
      JobSatScore = "Job Satisfaction",
      EnvSatScore = "Environment Satisfaction",
      RelSatScore = "Relationship Satisfaction",
      WlbScore = "Work-Life Balance"
    )
  )

# Descriptive Statistic
mean_comparison <- long_satisfaction |> 
  group_by(Attrition, SatisfactionDimension) |> 
  summarise(
    MeanScore = mean(Score),
    MedianScore = median(Score),
    .groups = "drop"
  )

print(mean_comparison)

# Mean Satisfaction Plot: shows the average satisfaction score fro each group
ggplot(mean_comparison, aes(x = SatisfactionDimension, y = MeanScore, fill = Attrition)) +
  geom_col(position = "dodge") +
  labs(
    title = "Mean Satisfaction Scores by Attrition Status",
    x = "Satisfaction Dimension",
    y = "Mean Satisfaction Score",
    fill = "Attrition"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# Boxplot: shows the distribution of satisfaction scores
ggplot(long_satisfaction, aes(x = Attrition, y = Score)) +
  geom_boxplot() +
  facet_wrap(~ SatisfactionDimension) +
  labs(
    title = "Satisfaction Score Distribution by Attrition Status",
    x = "Attrition Status",
    y = "Satisfaction Score"
  ) +
  theme_minimal()

# ============================================================
# Additional Feature 1-3:
# Satisfaction Gap Analysis
# shows the actual gap between the two groups
# ============================================================

satisfaction_gap <- mean_comparison %>%
  select(Attrition, SatisfactionDimension, MeanScore) %>%
  pivot_wider(
    names_from = Attrition,
    values_from = MeanScore
  ) %>%
  mutate(
    SatisfactionGap = No - Yes
  ) %>%
  arrange(desc(SatisfactionGap))

print(satisfaction_gap)

ggplot(satisfaction_gap, aes(y = reorder(SatisfactionDimension, SatisfactionGap))) +
  geom_segment(
    aes(x = Yes, xend = No, yend = SatisfactionDimension),
    linewidth = 1
  ) +
  geom_point(aes(x = Yes), size = 4) +
  geom_point(aes(x = No), size = 4) +
  geom_text(aes(x = Yes, label = round(Yes, 2)), hjust = 1.4, size = 3.5) +
  geom_text(aes(x = No, label = round(No, 2)), hjust = -0.4, size = 3.5) +
  labs(
    title = "Satisfaction Gap Between Employees Who Stayed and Left",
    x = "Mean Satisfaction Score",
    y = "Satisfaction Dimension"
  ) +
  theme_minimal()


# ============================================================
# Analysis 1-4:
# Which combination of low satisfaction dimensions most strongly predicts
# an employee's decision to leave?
# ============================================================

# Logistic Regression with Low Satisfaction Variables
analysis_data <- analysis_data %>%
  mutate(
    LowCombination = paste0(
      ifelse(LowJobSat == 1, "Job Low + ", ""),
      ifelse(LowEnvSat == 1, "Environment Low + ", ""),
      ifelse(LowRelSat == 1, "Relationship Low + ", ""),
      ifelse(LowWLB == 1, "Work-Life Balance Low + ", "")
    ),
    LowCombination = ifelse(LowCombination == "", "No Low Satisfaction", LowCombination),
    LowCombination = str_remove(LowCombination, " \\+ $")
  )

combination_summary <- analysis_data %>%
  group_by(LowCombination) %>%
  summarise(
    TotalEmployees = n(),
    EmployeesLeft = sum(AttritionBinary),
    AttritionRate = mean(AttritionBinary) * 100,
    .groups = "drop"
  ) %>%
  filter(TotalEmployees >= 5) %>%
  arrange(desc(AttritionRate))

print(combination_summary)

highest_risk_combination <- combination_summary$LowCombination[1]

cat("\nThe low satisfaction combination with the highest attrition rate is:\n",
    highest_risk_combination, "\n")

# Logistic regression with low satisfaction dimensions
model_1_3 <- glm(
  AttritionBinary ~ LowJobSat + LowEnvSat + LowRelSat + LowWLB,
  data = analysis_data,
  family = binomial
)

summary(model_1_3)


# Odds Ratio Table
low_flag_odds <- tidy(model_1_3, exponentiate = TRUE, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    Dimension = recode(
      term,
      LowJobSat = "Low Job Satisfaction",
      LowEnvSat = "Low Environment Satisfaction",
      LowRelSat = "Low Relationship Satisfaction",
      LowWLB = "Low Work-Life Balance"
    )
  ) %>%
  arrange(desc(estimate))

print(low_flag_odds)

# Odds Ratio Plot: Shows how strongly each individual low satisfaction factor 
#increases attrition odds
ggplot(low_flag_odds, aes(x = estimate, y = reorder(Dimension, estimate))) +
  geom_point(size = 3) +
  geom_errorbarh(
    aes(xmin = conf.low, xmax = conf.high),
    height = 0.2
  ) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(
    title = "Odds Ratio Plot of Low Satisfaction Dimensions",
    x = "Odds Ratio with 95% Confidence Interval",
    y = "Low Satisfaction Dimension"
  ) +
  theme_minimal()


# ============================================================
# Analysis 1-4: Random Forest Classification
# ============================================================

# Convert AttritionBinary into factor for classification
analysis_data$AttritionFactor <- as.factor(analysis_data$AttritionBinary)

# Set seed so the result can be reproduced
set.seed(123)

# Split data into training and testing sets
sample_index <- sample(
  1:nrow(analysis_data),
  size = 0.7 * nrow(analysis_data)
)

train_data <- analysis_data[sample_index, ]
test_data <- analysis_data[-sample_index, ]

# Random Forest Classification: Predicts attrition and ranks which low satisfaction 
#variables are most important
# Build Random Forest model
rf_model_1_3 <- randomForest(
  AttritionFactor ~ LowJobSat + LowEnvSat + LowRelSat + LowWLB,
  data = train_data,
  ntree = 500,
  importance = TRUE
)

# Print model output
print(rf_model_1_3)

# Predict using testing data
rf_prediction <- predict(rf_model_1_3, newdata = test_data)

# Confusion matrix
confusion_matrix <- table(
  Actual = test_data$AttritionFactor,
  Predicted = rf_prediction
)

print(confusion_matrix)

# Accuracy
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
print(accuracy)

# Variable importance values
importance_values <- importance(rf_model_1_3)
print(importance_values)

# Variable Importance Plot
varImpPlot(
  rf_model_1_3,
  main = "Variable Importance Plot of Low Satisfaction Dimensions"
)

# Low Satisfacton Combination: Directly shows which combination of low 
#satisfaction dimensions has the highest attrition rate
analysis_data <- analysis_data %>%
  mutate(
    LowCombination = paste0(
      ifelse(LowJobSat == 1, "Job Low + ", ""),
      ifelse(LowEnvSat == 1, "Environment Low + ", ""),
      ifelse(LowRelSat == 1, "Relationship Low + ", ""),
      ifelse(LowWLB == 1, "Work-Life Balance Low + ", "")
    ),
    LowCombination = ifelse(
      LowCombination == "",
      "No Low Satisfaction",
      LowCombination
    ),
    LowCombination = str_remove(LowCombination, " \\+ $")
  )


# Summarise attrition rate by low satisfaction combination
combination_summary <- analysis_data %>%
  group_by(LowCombination) %>%
  summarise(
    TotalEmployees = n(),
    EmployeesLeft = sum(AttritionBinary),
    AttritionRate = mean(AttritionBinary) * 100,
    .groups = "drop"
  ) %>%
  filter(TotalEmployees >= 5) %>%
  arrange(desc(AttritionRate))

print(combination_summary)

# Low Satisfaction Combination Bar Chart
ggplot(
  combination_summary,
  aes(x = reorder(LowCombination, AttritionRate), y = AttritionRate)
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Attrition Rate by Low Satisfaction Combination",
    x = "Low Satisfaction Combination",
    y = "Attrition Rate (%)"
  ) +
  theme_minimal()

# ============================================================
# Additional Feature 1-4:
# High-Risk Low Satisfaction Profile Heatmap
# Identifies risky low satisfaction combinations while considering employee count
# ============================================================
high_risk_profiles <- combination_summary %>%
  mutate(
    RiskLevel = case_when(
      AttritionRate >= 50 ~ "Very High Risk",
      AttritionRate >= 30 ~ "High Risk",
      AttritionRate >= 20 ~ "Moderate Risk",
      TRUE ~ "Low Risk"
    ),
    Label = paste0(round(AttritionRate, 1), "%\n(n=", TotalEmployees, ")")
  ) %>%
  arrange(desc(AttritionRate), desc(TotalEmployees))

print(high_risk_profiles)

ggplot(
  high_risk_profiles,
  aes(x = "Attrition Risk", y = reorder(LowCombination, AttritionRate), fill = AttritionRate)
) +
  geom_tile() +
  geom_text(aes(label = Label), size = 3.5) +
  labs(
    title = "Heatmap of High-Risk Low Satisfaction Profiles",
    x = "",
    y = "Low Satisfaction Combination",
    fill = "Attrition Rate (%)"
  ) +
  theme_minimal()


# ============================================================
# Analysis 1-5:
# Do employees with consistently low scores across all four satisfaction
# dimensions have a significantly higher attrition rate compared to those
# who score low in only one dimension?
# ============================================================

analysis_data <- analysis_data %>%
  mutate(
    LowSatisfactionGroup = case_when(
      LowSatisfactionCount == 0 ~ "No Low Satisfaction",
      LowSatisfactionCount == 1 ~ "Low in One Dimension",
      LowSatisfactionCount == 2 ~ "Low in Two Dimensions",
      LowSatisfactionCount == 3 ~ "Low in Three Dimensions",
      LowSatisfactionCount == 4 ~ "Low in All Four Dimensions"
    )
  )

# Descriptive Statistic
low_count_summary <- analysis_data %>%
  group_by(LowSatisfactionGroup) %>%
  summarise(
    TotalEmployees = n(),
    EmployeesLeft = sum(AttritionBinary),
    AttritionRate = mean(AttritionBinary) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(AttritionRate))

print(low_count_summary)

# Compare employees low in all four dimensions vs low in only one dimension
comparison_data <- analysis_data %>%
  filter(LowSatisfactionCount %in% c(1, 4)) %>%
  mutate(
    ComparisonGroup = ifelse(
      LowSatisfactionCount == 4,
      "Low in All Four Dimensions",
      "Low in One Dimension"
    )
  )

comparison_table <- table(comparison_data$ComparisonGroup, comparison_data$Attrition)

print(comparison_table)

# Chi-square test
chi_square_result <- chisq.test(comparison_table)

print(chi_square_result)

# Proportion test
employees_left <- comparison_data %>%
  group_by(ComparisonGroup) %>%
  summarise(
    EmployeesLeft = sum(AttritionBinary),
    TotalEmployees = n(),
    .groups = "drop"
  )

prop_test_result <- prop.test(
  x = employees_left$EmployeesLeft,
  n = employees_left$TotalEmployees
)

print(prop_test_result)

# Attrition Rate Bar Chart: shows which low satisfaction group has the highest attrition rate
ggplot(low_count_summary, aes(x = reorder(LowSatisfactionGroup, AttritionRate), y = AttritionRate)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Attrition Rate by Number of Low Satisfaction Dimensions",
    x = "Low Satisfaction Group",
    y = "Attrition Rate (%)"
  ) +
  theme_minimal()

# Proportion Stacked Bar Chart: Shows the proportion of employees who stayed and 
#left within each low satisfaction group
ggplot(
  analysis_data,
  aes(x = LowSatisfactionGroup, fill = Attrition)
) +
  geom_bar(position = "fill") +
  coord_flip() +
  labs(
    title = "Proportion of Attrition Status by Low Satisfaction Group",
    x = "Low Satisfaction Group",
    y = "Proportion of Employees",
    fill = "Attrition"
  ) +
  theme_minimal()

# ============================================================
# Additional Feature 1-5:
# Attrition Risk Index by Low Satisfaction Count
# shows how attrition risk increases as the number of low satisfaction 
# dimensions increases
# ============================================================
# Create ordered group for correct graph order
risk_index_summary <- low_count_summary %>%
  mutate(
    LowSatisfactionOrder = case_when(
      LowSatisfactionGroup == "No Low Satisfaction" ~ 0,
      LowSatisfactionGroup == "Low in One Dimension" ~ 1,
      LowSatisfactionGroup == "Low in Two Dimensions" ~ 2,
      LowSatisfactionGroup == "Low in Three Dimensions" ~ 3,
      LowSatisfactionGroup == "Low in All Four Dimensions" ~ 4
    )
  ) %>%
  arrange(LowSatisfactionOrder)

# Get baseline attrition rate
baseline_rate <- risk_index_summary %>%
  filter(LowSatisfactionGroup == "No Low Satisfaction") %>%
  pull(AttritionRate)

# Create risk index
risk_index_summary <- risk_index_summary %>%
  mutate(
    RiskIndex = AttritionRate / baseline_rate
  )

print(risk_index_summary)

# Risk Index Line Chart
ggplot(
  risk_index_summary,
  aes(x = LowSatisfactionOrder, y = RiskIndex)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 4) +
  geom_text(
    aes(label = round(RiskIndex, 2)),
    vjust = -1
  ) +
  scale_x_continuous(
    breaks = 0:4,
    labels = c(
      "No Low",
      "Low in 1",
      "Low in 2",
      "Low in 3",
      "Low in 4"
    )
  ) +
  labs(
    title = "Attrition Risk Index by Number of Low Satisfaction Dimensions",
    x = "Number of Low Satisfaction Dimensions",
    y = "Risk Index Compared to No Low Satisfaction"
  ) +
  theme_minimal()


if (!interactive()) dev.off()
