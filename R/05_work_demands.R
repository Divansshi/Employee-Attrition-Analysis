# Author: Tang Yong Heng
# Objective 4: Work demands and attrition
# Variables: OverTime, DistanceFromHome, YearsWithCurrManager, NumCompaniesWorked

library(readr)
library(dplyr)
library(ggplot2)
library(caret)
library(tidyr)

# With Rscript, save every chart to outputs/figures instead of Rplots.pdf
if (!interactive()) {
  png("outputs/figures/work_demands_%02d.png", width = 1500, height = 1000, res = 150)
}

df <- read_csv("data/employee_attrition_cleaned.csv")

# Ensure correct factor levels
df$Attrition <- factor(df$Attrition, levels = c("Yes", "No"))
df$OverTime <- factor(df$OverTime, levels = c("Yes", "No"))

# Minimal clean theme to reuse across all plots
clean_theme <- theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    axis.title = element_text(size = 11),
    legend.position = "top"
  )

# Analysis 1-1: Overall attrition rate distribution
attrition_dist <- df %>%
  group_by(Attrition) %>%
  summarise(Count = n()) %>%
  mutate(Pct = round(Count / sum(Count) * 100, 1),
         Label = paste0(Attrition, "\n", Count, " (", Pct, "%)"))

ggplot(attrition_dist, aes(x = "", y = Count, fill = Attrition)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = Label),
            position = position_stack(vjust = 0.5), size = 4) +
  scale_fill_manual(values = c("Yes" = "#E07B7B", "No" = "#7BAEE0")) +
  labs(title = "Overall Employee Attrition Rate") +
  clean_theme +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none"
  )

# Analysis 1-2: Overtime distribution among all employees
overtime_dist <- df %>%
  group_by(OverTime) %>%
  summarise(Count = n()) %>%
  mutate(Pct = round(Count / sum(Count) * 100, 1),
         Label = paste0(OverTime, "\n", Count, " (", Pct, "%)"))

ggplot(overtime_dist, aes(x = "", y = Count, fill = OverTime)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = Label),
            position = position_stack(vjust = 0.5), size = 4) +
  scale_fill_manual(values = c("Yes" = "#E07B7B", "No" = "#7BAEE0")) +
  labs(title = "Distribution of Overtime Among Employees") +
  clean_theme +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none"
  )

# Analysis 1-3: Combined distribution of the 3 numeric work demand variables

df_long <- df %>%
  select(DistanceFromHome, YearsWithCurrManager, NumCompaniesWorked) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  mutate(Variable = recode(Variable,
                           "DistanceFromHome"     = "Distance From Home",
                           "YearsWithCurrManager" = "Years With Current Manager",
                           "NumCompaniesWorked"   = "No. of Companies Worked"
  ))

ggplot(df_long, aes(x = Value)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white", alpha = 0.8) +
  facet_wrap(~ Variable, scales = "free", ncol = 3) +
  labs(
    title = "Distribution of Work Demand Variables",
    x = "Value", y = "Count"
  ) +
  clean_theme

# Additional
# Reshape to long format for faceting
library(ggridges)

df_long <- df %>%
  select(Attrition, DistanceFromHome, YearsWithCurrManager, NumCompaniesWorked) %>%
  pivot_longer(
    cols = c(DistanceFromHome, YearsWithCurrManager, NumCompaniesWorked),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  mutate(Variable = recode(Variable,
                           "DistanceFromHome"     = "Distance From Home",
                           "YearsWithCurrManager" = "Years With Current Manager",
                           "NumCompaniesWorked"   = "No. of Companies Worked"
  ))

ggplot(df_long, aes(x = Value, y = Variable, fill = Attrition)) +
  geom_density_ridges(alpha = 0.6, scale = 1.2,
                      rel_min_height = 0.01,
                      bandwidth = 1) +
  scale_fill_manual(values = c("Yes" = "#E07B7B", "No" = "#7BAEE0")) +
  labs(
    title = "Distribution of Work Demand Variables by Attrition Status",
    subtitle = "Ridge plot comparing employees who left (Yes) vs stayed (No)",
    x = "Value", y = NULL,
    fill = "Attrition"
  ) +
  clean_theme +
  theme(legend.position = "top")

# Create DistanceBand column
df$DistanceBand <- cut(df$DistanceFromHome,
                       breaks = c(0, 10, 20, 29),
                       labels = c("Near (1-10)", "Mid (11-20)", "Far (21-29)"),
                       include.lowest = TRUE)


# Create distance_summary first
distance_summary <- df %>%
  group_by(DistanceBand, Attrition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(DistanceBand) %>%
  mutate(Rate = round(Count / sum(Count) * 100, 1))

# Create manager_summary
manager_summary <- df %>%
  group_by(YearsWithCurrManager, Attrition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(YearsWithCurrManager) %>%
  mutate(Rate = round(Count / sum(Count) * 100, 1)) %>%
  filter(Attrition == "Yes")

# Create companies_summary
companies_summary <- df %>%
  group_by(NumCompaniesWorked, Attrition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(NumCompaniesWorked) %>%
  mutate(Rate = round(Count / sum(Count) * 100, 1)) %>%
  filter(Attrition == "Yes")

# Analysis 2-1: Attrition rate overview across all four work demand variables

overtime_rate <- df %>%
  group_by(Group = as.character(OverTime), Attrition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Group) %>%
  mutate(Rate = Count / sum(Count) * 100) %>%
  filter(Attrition == "Yes") %>%
  mutate(Variable = "OverTime")

distance_rate <- distance_summary %>%
  filter(Attrition == "Yes") %>%
  mutate(Variable = "DistanceFromHome", Group = as.character(DistanceBand)) %>%
  select(Group, Rate, Variable)

manager_rate <- manager_summary %>%
  mutate(Variable = "YearsWithCurrManager",
         Group = factor(as.character(YearsWithCurrManager),
                        levels = as.character(sort(unique(YearsWithCurrManager))))) %>%
  select(Group, Rate, Variable)

companies_rate <- companies_summary %>%
  mutate(Variable = "NumCompaniesWorked",
         Group = factor(as.character(NumCompaniesWorked),
                        levels = as.character(sort(unique(NumCompaniesWorked))))) %>%
  select(Group, Rate, Variable)

combined <- bind_rows(
  overtime_rate %>% select(Group, Rate, Variable),
  distance_rate, manager_rate, companies_rate
)

combined$Group <- ifelse(
  combined$Variable %in% c("YearsWithCurrManager", "NumCompaniesWorked"),
  as.character(as.numeric(combined$Group)),
  combined$Group
)

combined <- combined %>%
  group_by(Variable) %>%
  mutate(Group = factor(Group, levels = unique(Group[order(suppressWarnings(as.numeric(Group)))]))) %>%
  ungroup()
ggplot(combined, aes(x = Group, y = Rate, fill = Variable)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  facet_wrap(~ Variable, scales = "free_x", ncol = 2) +
  labs(
    title = "Attrition Rate Overview Across All Four Variables",
    x = "", y = "Attrition Rate (%)"
  ) +
  scale_fill_manual(values = c(
    "OverTime"             = "#E07B7B",
    "DistanceFromHome"     = "#7BAEE0",
    "YearsWithCurrManager" = "#85C785",
    "NumCompaniesWorked"   = "#F0C87A"
  )) +
  clean_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Analysis 2-2: Attrition rate by overtime using stacked percentage bar

overtime_summary <- df %>%
  group_by(OverTime, Attrition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(OverTime) %>%
  mutate(Rate = round(Count / sum(Count) * 100, 1))

ggplot(overtime_summary, aes(x = OverTime, y = Rate, fill = Attrition)) +
  geom_bar(stat = "identity", position = "stack", width = 0.5, alpha = 0.85) +
  geom_text(aes(label = paste0(Rate, "%")),
            position = position_stack(vjust = 0.5),
            size = 4, fontface = "bold", color = "white") +
  scale_fill_manual(values = c("Yes" = "#E07B7B", "No" = "#7BAEE0")) +
  labs(
    title = "Attrition Rate by Overtime Requirement",
    subtitle = "Percentage of employees who left vs stayed within each overtime group",
    x = "Overtime", y = "Percentage (%)",
    fill = "Attrition"
  ) +
  clean_theme

# Analysis 2-3: Distribution of numeric variables split by attrition

df_long_box <- df %>%
  select(Attrition, DistanceFromHome, YearsWithCurrManager, NumCompaniesWorked) %>%
  pivot_longer(
    cols = c(DistanceFromHome, YearsWithCurrManager, NumCompaniesWorked),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  mutate(Variable = recode(Variable,
                           "DistanceFromHome"     = "Distance From Home",
                           "YearsWithCurrManager" = "Years With Current Manager",
                           "NumCompaniesWorked"   = "No. of Companies Worked"
  ))

ggplot(df_long_box, aes(x = Attrition, y = Value, fill = Attrition)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 16, outlier.size = 1.5) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = c("Yes" = "#E07B7B", "No" = "#7BAEE0")) +
  labs(
    title = "Distribution of Numeric Work Demand Variables by Attrition",
    x = "Attrition", y = "Value"
  ) +
  clean_theme +
  theme(legend.position = "none")

# Additional Feature: Heatmap grid of all 6 variable pair combinations

# First bin the continuous variables into readable groups
df <- df %>%
  mutate(
    DistanceBand = cut(DistanceFromHome,
                       breaks = c(0, 10, 20, 29),
                       labels = c("Near\n(1-10)", "Mid\n(11-20)", "Far\n(21-29)"),
                       include.lowest = TRUE),
    ManagerBand = cut(YearsWithCurrManager,
                      breaks = c(-1, 2, 5, 17),
                      labels = c("Low\n(0-2)", "Mid\n(3-5)", "High\n(6+)"),
                      include.lowest = TRUE),
    CompaniesBand = cut(NumCompaniesWorked,
                        breaks = c(-1, 1, 4, 9),
                        labels = c("Low\n(0-1)", "Mid\n(2-4)", "High\n(5+)"),
                        include.lowest = TRUE)
  )

# Function to compute attrition rate for any two variables
get_heatmap_data <- function(data, var1, var2, label1, label2) {
  data %>%
    group_by(V1 = .data[[var1]], V2 = .data[[var2]], Attrition) %>%
    summarise(Count = n(), .groups = "drop") %>%
    group_by(V1, V2) %>%
    mutate(Rate = round(Count / sum(Count) * 100, 1)) %>%
    filter(Attrition == "Yes") %>%
    mutate(Var1Label = label1, Var2Label = label2,
           PairLabel = paste(label1, "×", label2))
}

# Generate all 6 combinations
h1 <- get_heatmap_data(df, "OverTime",      "DistanceBand",  "Overtime",        "Distance")
h2 <- get_heatmap_data(df, "OverTime",      "ManagerBand",   "Overtime",        "Manager Years")
h3 <- get_heatmap_data(df, "OverTime",      "CompaniesBand", "Overtime",        "Companies Worked")
h4 <- get_heatmap_data(df, "DistanceBand",  "ManagerBand",   "Distance",        "Manager Years")
h5 <- get_heatmap_data(df, "DistanceBand",  "CompaniesBand", "Distance",        "Companies Worked")
h6 <- get_heatmap_data(df, "ManagerBand",   "CompaniesBand", "Manager Years",   "Companies Worked")

# Combine all
heatmap_all <- bind_rows(h1, h2, h3, h4, h5, h6)

# Plot 6-grid heatmap
ggplot(heatmap_all, aes(x = V2, y = V1, fill = Rate)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0(Rate, "%")),
            size = 3, fontface = "bold") +
  scale_fill_gradient(low = "#D6EAF8", high = "#E07B7B",
                      name = "Attrition\nRate (%)") +
  facet_wrap(~ PairLabel, scales = "free", ncol = 3) +
  labs(
    title = "Attrition Rate Heatmap: All Variable Pair Combinations",
    subtitle = "Darker red indicates higher attrition rate",
    x = "", y = ""
  ) +
  clean_theme +
  theme(
    strip.text = element_text(face = "bold", size = 10),
    axis.text = element_text(size = 8)
  )

# Analysis 3-1: Chi-square test for OverTime vs Attrition
chisq_result <- chisq.test(table(df$OverTime, df$Attrition))
print(chisq_result)

# Contingency table for reference
print(table(df$OverTime, df$Attrition))

# Analysis 3-2: Mann-Whitney U test for each numeric variable
# Split by attrition group
attrition_yes <- df %>%  filter(Attrition == "Yes")
attrition_no  <- df %>%  filter(Attrition == "No")

# DistanceFromHome
mw_distance <- wilcox.test(attrition_yes$DistanceFromHome,
                           attrition_no$DistanceFromHome)

# YearsWithCurrManager
mw_manager <- wilcox.test(attrition_yes$YearsWithCurrManager,
                          attrition_no$YearsWithCurrManager)

# NumCompaniesWorked
mw_companies <- wilcox.test(attrition_yes$NumCompaniesWorked,
                            attrition_no$NumCompaniesWorked)

# Print individual results
print(mw_distance)
print(mw_manager)
print(mw_companies)

# Clean summary table of all Mann-Whitney results
mw_summary <- data.frame(
  Variable = c("Distance From Home", "Years With Current Manager", "No. of Companies Worked"),
  W_Statistic = c(mw_distance$statistic, mw_manager$statistic, mw_companies$statistic),
  P_Value = c(mw_distance$p.value, mw_manager$p.value, mw_companies$p.value)
) %>%
  mutate(
    Significant = ifelse(P_Value < 0.05, "Yes", "No"),
    P_Value = ifelse(P_Value < 0.001, "< 0.001", round(P_Value, 4))
  )

print(mw_summary)

# Additional Feature: Effect size to measure practical significance
library(rstatix)

# Cramer's V for OverTime (chi-square effect size)
cramers_v <- cramer_v(table(df$OverTime, df$Attrition))

# Rank-biserial correlation for numeric variables (Mann-Whitney effect size)
rb_distance  <- wilcox_effsize(df, DistanceFromHome ~ Attrition)
rb_manager   <- wilcox_effsize(df, YearsWithCurrManager ~ Attrition)
rb_companies <- wilcox_effsize(df, NumCompaniesWorked ~ Attrition)

# Combined effect size summary table
effect_summary <- data.frame(
  Variable = c("OverTime", "Distance From Home",
               "Years With Current Manager", "No. of Companies Worked"),
  Test = c("Chi-Square", "Mann-Whitney U",
           "Mann-Whitney U", "Mann-Whitney U"),
  Effect_Size = round(c(
    cramers_v,
    rb_distance$effsize,
    rb_manager$effsize,
    rb_companies$effsize
  ), 4),
  Magnitude = c(
    ifelse(cramers_v < 0.1, "Small", ifelse(cramers_v < 0.3, "Medium", "Large")),
    as.character(rb_distance$magnitude),
    as.character(rb_manager$magnitude),
    as.character(rb_companies$magnitude)
  )
)

print(effect_summary)

# Analysis 4: Predictive modeling using Logistic Regression
# Prepare data for modeling
library(themis)
library(caret)
library(pROC)

df_model <- df %>%
  select(Attrition, OverTime, DistanceFromHome, 
         YearsWithCurrManager, NumCompaniesWorked) %>%
  mutate(
    Attrition = factor(Attrition, levels = c("Yes", "No")),
    OverTime = factor(OverTime, levels = c("Yes", "No"))
  )

# Train/test split 70/30
set.seed(42)
train_index <- createDataPartition(df_model$Attrition, p = 0.7, list = FALSE)
train_data <- df_model[train_index, ]
test_data  <- df_model[-train_index, ]

# Train logistic regression model using caret
ctrl <- trainControl(
  method = "cv",
  number = 5,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  sampling = "smote"  # Add SMOTE to balance classes
)


glm_model <- train(
  Attrition ~ .,
  data = train_data,
  method = "glm",
  family = "binomial",
  trControl = ctrl,
  metric = "ROC"
)

# Model summary
summary(glm_model$finalModel)

# Predict on test data
glm_pred <- predict(glm_model, newdata = test_data)
glm_prob <- predict(glm_model, newdata = test_data, type = "prob")

# Confusion matrix
glm_cm <- confusionMatrix(glm_pred, test_data$Attrition, positive = "Yes")
print(glm_cm)

# ROC curve for logistic regression
glm_roc <- roc(as.numeric(test_data$Attrition == "Yes"),
               glm_prob$Yes)

plot_roc_data <- data.frame(
  Specificity = 1 - glm_roc$specificities,
  Sensitivity = glm_roc$sensitivities
)

ggplot(plot_roc_data, aes(x = Specificity, y = Sensitivity)) +
  geom_line(color = "#E07B7B", linewidth = 1) +
  geom_abline(linetype = "dashed", color = "grey50") +
  annotate("text", x = 0.75, y = 0.25,
           label = paste0("AUC = ", round(auc(glm_roc), 4)),
           size = 4, fontface = "bold") +
  labs(
    title = "ROC Curve - Logistic Regression",
    x = "1 - Specificity (False Positive Rate)",
    y = "Sensitivity (True Positive Rate)"
  ) +
  clean_theme

# Extract coefficients and compute odds ratios
# caret models the second level (No, stayed), so the signs are flipped to give the
# odds of leaving
glm_coef <- summary(glm_model$finalModel)$coefficients
odds_ratio <- data.frame(
  Variable = rownames(glm_coef)[-1],
  OddsRatio = exp(-glm_coef[-1, 1]),
  Lower = exp(-glm_coef[-1, 1] - 1.96 * glm_coef[-1, 2]),
  Upper = exp(-glm_coef[-1, 1] + 1.96 * glm_coef[-1, 2])
) %>%
  mutate(Variable = recode(Variable,
                           "OverTimeNo"           = "Overtime: No",
                           "DistanceFromHome"     = "Distance From Home",
                           "YearsWithCurrManager" = "Years With Current Manager",
                           "NumCompaniesWorked"   = "No. of Companies Worked"
  ))

ggplot(odds_ratio, aes(x = reorder(Variable, OddsRatio), 
                       y = OddsRatio)) +
  geom_point(color = "#E07B7B", size = 3) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper),
                width = 0.2, color = "#E07B7B") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  coord_flip() +
  labs(
    title = "Odds Ratios - Logistic Regression",
    subtitle = "Variables to the right of 1 increase attrition risk",
    x = "", y = "Odds Ratio (with 95% CI)"
  ) +
  clean_theme

# Additional Feature: Random Forest for comparison
library(randomForest)
library(tibble)

rf_model <- train(
  Attrition ~ .,
  data = train_data,
  method = "rf",
  trControl = ctrl,
  metric = "ROC",
  importance = TRUE
)

# Confusion matrix
rf_pred <- predict(rf_model, newdata = test_data)
rf_prob <- predict(rf_model, newdata = test_data, type = "prob")
rf_cm <- confusionMatrix(rf_pred, test_data$Attrition, positive = "Yes")
print(rf_cm)

# ROC curve
rf_roc <- roc(as.numeric(test_data$Attrition == "Yes"), rf_prob$Yes)

# Variable importance plot
rf_importance <- as.data.frame(varImp(rf_model)$importance)
rf_importance$Variable <- rownames(rf_importance)
rownames(rf_importance) <- NULL


rf_importance <- rf_importance %>%
  mutate(
    Importance = (Yes + No) / 2,  # Average of both classes
    Variable = recode(Variable,
                      "OverTimeNo"           = "Overtime: No",
                      "DistanceFromHome"     = "Distance From Home",
                      "YearsWithCurrManager" = "Years With Current Manager",
                      "NumCompaniesWorked"   = "No. of Companies Worked"
    )
  )

ggplot(rf_importance, aes(x = reorder(Variable, Importance), y = Importance)) +
  geom_bar(stat = "identity", fill = "#7BAEE0", alpha = 0.85) +
  coord_flip() +
  labs(
    title = "Variable Importance - Random Forest",
    x = "", y = "Importance Score"
  ) +
  clean_theme

# Model comparison summary
model_comparison <- data.frame(
  Model = c("Logistic Regression", "Random Forest"),
  Accuracy = c(round(glm_cm$overall["Accuracy"], 4),
               round(rf_cm$overall["Accuracy"], 4)),
  Kappa = c(round(glm_cm$overall["Kappa"], 4),
            round(rf_cm$overall["Kappa"], 4)),
  AUC = c(round(auc(glm_roc), 4),
          round(auc(rf_roc), 4))
)

print(model_comparison)

if (!interactive()) dev.off()
