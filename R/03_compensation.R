# Author: Divansshi Mukunthan

# ============================================================================
# OBJECTIVE 2: COMPENSATION & FINANCIAL REWARDS
# ============================================================================
# Objective : Examine whether MonthlyIncome, DailyRate, PercentSalaryHike,
#             and StockOptionLevel significantly differ between employees
#             who leave vs those who stay.
# H0        : No significant relationship between compensation/financial
#             rewards and likelihood of leaving.
# H1        : Employees who leave have significantly lower MonthlyIncome,
#             DailyRate, PercentSalaryHike, and fewer StockOptions.
# ============================================================================


# LOAD PACKAGES
library(tidyverse)
library(ggplot2)
library(coin)
library(rstatix)
library(ggpubr)
library(gridExtra)
library(grid)
library(caret)
library(pROC)


# ============================================================================
# DATA IMPORT
# ============================================================================

cat("Loading cleaned dataset...\n")

df <- read.csv("data/employee_attrition_cleaned.csv",
               stringsAsFactors = FALSE,
               na.strings        = c("", "NA", "N/A"))

# Re-encode Attrition as factor
df$Attrition <- factor(df$Attrition, levels = c("No", "Yes"))

# Re-encode StockOptionLevel as ordered factor
df$StockOptionLevel <- factor(df$StockOptionLevel,
                              levels  = c("None", "Low", "Medium", "High"),
                              ordered = TRUE)

cat("Dataset dimensions:", nrow(df), "rows x", ncol(df), "columns\n")
cat("\nAttrition distribution:\n")
print(table(df$Attrition))
cat(sprintf("Attrition rate: %.1f%%\n", mean(df$Attrition == "Yes") * 100))


# ============================================================================
# SPLIT GROUPS
# ============================================================================

left   <- df %>% filter(Attrition == "Yes")
stayed <- df %>% filter(Attrition == "No")

cat(sprintf("\nLeft: %d employees | Stayed: %d employees\n", nrow(left), nrow(stayed)))


# ============================================================================
# VARIABLES
# ============================================================================

pay_numeric  <- c("MonthlyIncome", "DailyRate", "PercentSalaryHike")
pay_ordinal  <- "StockOptionLevel"


# ============================================================================
# DESCRIPTIVE STATISTICS
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("DESCRIPTIVE STATISTICS\n")
cat("============================================================================\n\n")

for (v in pay_numeric) {
  cat(sprintf("Variable: %s\n", v))
  cat(sprintf("  %-10s  n=%-5d  mean=%-10.2f  median=%-10.2f  sd=%-10.2f\n",
              "Left",   nrow(left),   mean(left[[v]],   na.rm = TRUE),
              median(left[[v]],   na.rm = TRUE), sd(left[[v]],   na.rm = TRUE)))
  cat(sprintf("  %-10s  n=%-5d  mean=%-10.2f  median=%-10.2f  sd=%-10.2f\n",
              "Stayed", nrow(stayed), mean(stayed[[v]], na.rm = TRUE),
              median(stayed[[v]], na.rm = TRUE), sd(stayed[[v]], na.rm = TRUE)))
  cat("\n")
}

cat("Variable: StockOptionLevel\n")
cat("  Left:\n")
print(table(left$StockOptionLevel, useNA = "always"))
cat("  Stayed:\n")
print(table(stayed$StockOptionLevel, useNA = "always"))


# ============================================================================
# ASSUMPTION CHECK: NORMALITY (SHAPIRO-WILK)
# Shapiro-Wilk on a random sample of 200 per group 
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("ASSUMPTION CHECK: NORMALITY: SHAPIRO-WILK TEST\n")
cat("============================================================================\n\n")

set.seed(42)

for (v in pay_numeric) {
  
  sample_left   <- sample(left[[v]],   min(200, nrow(left)),   replace = FALSE)
  sample_stayed <- sample(stayed[[v]], min(200, nrow(stayed)), replace = FALSE)
  
  sw_left   <- shapiro.test(sample_left)
  sw_stayed <- shapiro.test(sample_stayed)
  
  cat(sprintf("Variable: %s\n", v))
  cat(sprintf("  Left  : W=%.4f, p=%.6f  %s\n",
              sw_left$statistic, sw_left$p.value,
              ifelse(sw_left$p.value < 0.05, "NOT normal", "Normal")))
  cat(sprintf("  Stayed: W=%.4f, p=%.6f  %s\n\n",
              sw_stayed$statistic, sw_stayed$p.value,
              ifelse(sw_stayed$p.value < 0.05, "NOT normal", "Normal")))
}

cat("Interpretation: If p < 0.05 for either group, normality assumption is violated.\n")
cat("Non-parametric test (Mann-Whitney U) will be used for continuous variables.\n")


# ============================================================================
# INFERENTIAL STATISTICS
# Continuous (MonthlyIncome, DailyRate, PercentSalaryHike) -> Mann-Whitney U
# Ordinal    (StockOptionLevel)                            -> Chi-Square + Cramér's V
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("INFERENTIAL STATISTICS\n")
cat("============================================================================\n\n")

# --- Mann-Whitney U (continuous variables) ---

cat("--- Mann-Whitney U Test (Wilcoxon Rank-Sum) ---\n\n")

cohen_d <- function(x1, x2) {
  pooled_sd <- sqrt((sd(x1, na.rm = TRUE)^2 + sd(x2, na.rm = TRUE)^2) / 2)
  (mean(x2, na.rm = TRUE) - mean(x1, na.rm = TRUE)) / pooled_sd
}

for (v in pay_numeric) {
  
  l <- left[[v]][!is.na(left[[v]])]
  s <- stayed[[v]][!is.na(stayed[[v]])]
  
  mw   <- wilcox.test(l, s, alternative = "two.sided", exact = FALSE)
  d    <- cohen_d(l, s)
  
  cat(sprintf("Variable: %s\n", v))
  cat(sprintf("  W statistic = %.2f\n", mw$statistic))
  cat(sprintf("  p-value     = %.6f  %s\n", mw$p.value,
              ifelse(mw$p.value < 0.05, "SIGNIFICANT (reject H0)", "Not significant (fail to reject H0)")))
  cat(sprintf("  Cohen's d   = %.4f  [%s effect]\n\n", d,
              ifelse(abs(d) < 0.2, "negligible",
                     ifelse(abs(d) < 0.5, "small",
                            ifelse(abs(d) < 0.8, "medium", "large")))))
}

# --- Chi-Square + Cramér's V (StockOptionLevel) ---

cat("--- Chi-Square Test of Independence (StockOptionLevel) ---\n\n")

ct <- table(df$StockOptionLevel, df$Attrition)

cat("Contingency Table:\n")
print(ct)
cat("\n")

ct_prop <- prop.table(ct, margin = 1) * 100
cat("Row percentages (% within each Stock Option Level):\n")
print(round(ct_prop, 2))
cat("\n")

chi_result <- chisq.test(ct)

cat(sprintf("Chi-square = %.4f\n",   chi_result$statistic))
cat(sprintf("df         = %d\n",     chi_result$parameter))
cat(sprintf("p-value    = %.6f  %s\n", chi_result$p.value,
            ifelse(chi_result$p.value < 0.05,
                   "SIGNIFICANT (reject H0)",
                   "Not significant (fail to reject H0)")))

n          <- sum(ct)
cramers_v  <- sqrt(chi_result$statistic / (n * (min(dim(ct)) - 1)))
cat(sprintf("Cramér's V = %.4f  [%s effect]\n\n", cramers_v,
            ifelse(cramers_v < 0.1, "negligible",
                   ifelse(cramers_v < 0.3, "small",
                          ifelse(cramers_v < 0.5, "medium", "large")))))


# ============================================================================
# RESULTS SUMMARY
# ============================================================================

cat("\n\n")
cat("============================================================================\n")
cat("RESULTS SUMMARY: OBJECTIVE 2: COMPENSATION & FINANCIAL REWARDS\n")
cat("============================================================================\n\n")

cat(sprintf("  %-25s  %-12s  %-10s  %-10s  %-8s\n",
            "Variable", "Test", "Statistic", "p-value", "Decision"))
cat(sprintf("  %-25s  %-12s  %-10s  %-10s  %-8s\n",
            "------------------------", "----------", "---------", "---------", "--------"))

results <- data.frame(
  Variable  = c("MonthlyIncome", "DailyRate", "PercentSalaryHike", "StockOptionLevel"),
  Test      = c("Mann-Whitney U", "Mann-Whitney U", "Mann-Whitney U", "Chi-Square"),
  stringsAsFactors = FALSE
)

for (i in 1:3) {
  v  <- pay_numeric[i]
  l  <- left[[v]][!is.na(left[[v]])]
  s  <- stayed[[v]][!is.na(stayed[[v]])]
  mw <- wilcox.test(l, s, alternative = "two.sided", exact = FALSE)
  cat(sprintf("  %-25s  %-12s  W=%-8.2f  %-10.6f  %s\n",
              v, "Mann-Whitney U", mw$statistic, mw$p.value,
              ifelse(mw$p.value < 0.05, "Reject H0", "Fail to reject")))
}

cat(sprintf("  %-25s  %-12s  X2=%-7.4f  %-10.6f  %s\n",
            "StockOptionLevel", "Chi-Square",
            chi_result$statistic, chi_result$p.value,
            ifelse(chi_result$p.value < 0.05, "Reject H0", "Fail to reject")))

cat("\n")
p_values <- c(
  sapply(pay_numeric, function(v) wilcox.test(left[[v]], stayed[[v]], exact = FALSE)$p.value),
  StockOptionLevel = chi_result$p.value
)
cat("H0 rejected for    :", paste(names(p_values)[p_values < 0.05], collapse = ", "), "\n")
cat("H0 not rejected for:", paste(names(p_values)[p_values >= 0.05], collapse = ", "), "\n")

# Text for the table and chart subtitles, so they always match the tests above
format_p <- function(p) {
  if (p < 0.001) "p < 0.001 ***"
  else if (p < 0.05) sprintf("p = %.3f *", p)
  else sprintf("p = %.3f (ns)", p)
}
w_values <- sapply(pay_numeric, function(v) wilcox.test(left[[v]], stayed[[v]], exact = FALSE)$statistic)
d_values <- sapply(pay_numeric, function(v) cohen_d(left[[v]], stayed[[v]]))
mw_subtitle <- function(v) {
  sprintf("Mann-Whitney U, %s | Cohen's d = %.2f", format_p(p_values[[v]]), d_values[[v]])
}


# ============================================================================
# FIGURE 3.2.1.21: RESULTS SUMMARY TABLE (saved as PNG for report)
# ============================================================================

summary_data <- data.frame(
  Variable  = c("MonthlyIncome", "DailyRate", "PercentSalaryHike", "StockOptionLevel"),
  Test      = c("Mann-Whitney U", "Mann-Whitney U", "Mann-Whitney U", "Chi-Square"),
  Statistic = c(paste("W =", format(w_values, big.mark = ",", nsmall = 2, trim = TRUE)),
                sprintf("X2 = %.4f", chi_result$statistic)),
  p_value   = sub("^p (= )?", "", sapply(p_values, format_p)),
  Decision  = ifelse(p_values < 0.05, "Reject H0", "Fail to Reject H0"),
  stringsAsFactors = FALSE
)

colnames(summary_data) <- c("Variable", "Test", "Statistic", "p-value", "Decision")

tbl <- tableGrob(
  summary_data,
  rows = NULL,
  theme = ttheme_minimal(
    core    = list(bg_params  = list(fill = c("#EAF3FB", "white"), col = NA),
                   fg_params  = list(fontsize = 10, col = "black")),
    colhead = list(bg_params  = list(fill = "#2E74B5", col = NA),
                   fg_params  = list(fontsize = 10, col = "white", fontface = "bold"))
  )
)

title_grob <- textGrob(
  "Objective 2 results: Compensation & Financial Rewards",
  gp = gpar(fontsize = 13, fontface = "bold", col = "#2E74B5")
)

summary_plot <- arrangeGrob(title_grob, tbl, ncol = 1, heights = c(1, 6))

grid.arrange(summary_plot)

ggsave("outputs/figures/compensation_results_table.png", plot = summary_plot,
       width = 10, height = 3, dpi = 150, bg = "white")

cat("Results summary table saved: outputs/figures/compensation_results_table.png\n")


# ============================================================================
# VISUALISATIONS
# ============================================================================

cat("\n\nGenerating visualisations...\n")

theme_pay <- theme_minimal(base_size = 12) +
  theme(
    plot.background    = element_rect(fill = "#0F0F0F", colour = NA),
    panel.background   = element_rect(fill = "#1A1A2E", colour = NA),
    panel.grid.major   = element_line(colour = "#2E2E4E"),
    panel.grid.minor   = element_blank(),
    axis.text          = element_text(colour = "white"),
    axis.title         = element_text(colour = "#AAAAAA"),
    plot.title         = element_text(colour = "white", face = "bold", size = 13),
    plot.subtitle      = element_text(colour = "#AAAAAA", size = 10),
    legend.background  = element_rect(fill = "#1A1A2E", colour = NA),
    legend.text        = element_text(colour = "white"),
    legend.title       = element_text(colour = "white"),
    strip.text         = element_text(colour = "white")
  )

attrition_colours <- c("Yes" = "#E05C5C", "No" = "#5C8AE0")

# --- Plot 1: MonthlyIncome Boxplot ---
p1 <- ggplot(df, aes(x = Attrition, y = MonthlyIncome, fill = Attrition)) +
  geom_boxplot(alpha = 0.85, outlier.colour = "#888888", outlier.size = 0.8) +
  scale_fill_manual(values = attrition_colours) +
  labs(
    title    = "Monthly Income by Attrition",
    subtitle = mw_subtitle("MonthlyIncome"),
    x        = "Attrition",
    y        = "Monthly Income (USD)"
  ) +
  theme_pay +
  theme(legend.position = "none")

# --- Plot 2: DailyRate Boxplot ---
p2 <- ggplot(df, aes(x = Attrition, y = DailyRate, fill = Attrition)) +
  geom_boxplot(alpha = 0.85, outlier.colour = "#888888", outlier.size = 0.8) +
  scale_fill_manual(values = attrition_colours) +
  labs(
    title    = "Daily Rate by Attrition",
    subtitle = mw_subtitle("DailyRate"),
    x        = "Attrition",
    y        = "Daily Rate"
  ) +
  theme_pay +
  theme(legend.position = "none")

# --- Plot 3: PercentSalaryHike Boxplot ---
p3 <- ggplot(df, aes(x = Attrition, y = PercentSalaryHike, fill = Attrition)) +
  geom_boxplot(alpha = 0.85, outlier.colour = "#888888", outlier.size = 0.8) +
  scale_fill_manual(values = attrition_colours) +
  labs(
    title    = "Percent Salary Hike by Attrition",
    subtitle = mw_subtitle("PercentSalaryHike"),
    x        = "Attrition",
    y        = "% Salary Hike"
  ) +
  theme_pay +
  theme(legend.position = "none")

# --- Plot 4: StockOptionLevel Grouped Bar Chart ---
sol_pct <- df %>%
  count(StockOptionLevel, Attrition) %>%
  group_by(StockOptionLevel) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

p4 <- ggplot(sol_pct, aes(x = StockOptionLevel, y = pct, fill = Attrition)) +
  geom_col(position = "dodge", alpha = 0.85) +
  scale_fill_manual(values = attrition_colours) +
  geom_text(aes(label = sprintf("%.1f%%", pct)),
            position = position_dodge(width = 0.9),
            vjust = -0.4, size = 3, colour = "white") +
  labs(
    title    = "Stock Option Level vs Attrition (%)",
    subtitle = sprintf("Chi-Square, %s | Cramér's V = %.4f",
                       format_p(p_values[["StockOptionLevel"]]), cramers_v),
    x        = "Stock Option Level",
    y        = "% within Level",
    fill     = "Attrition"
  ) +
  theme_pay

# --- Display individual plots in RStudio Plots pane ---
print(p1)
print(p2)
print(p3)
print(p4)

# --- Combine and save ---
combined <- ggarrange(p1, p2, p3, p4, ncol = 2, nrow = 2)

combined <- annotate_figure(
  combined,
  top = text_grob(
    "Compensation and financial rewards by attrition",
    color = "white", face = "bold", size = 15
  )
)

print(combined)

ggsave("outputs/figures/compensation_charts.png", plot = combined,
       width = 14, height = 10, dpi = 150, bg = "#0F0F0F")

cat("Plot saved: outputs/figures/compensation_charts.png\n")

# ============================================================================
# PREDICTIVE ANALYSIS: LOGISTIC REGRESSION
# ============================================================================

model_df <- df %>%
  select(Attrition, MonthlyIncome, DailyRate, PercentSalaryHike, StockOptionLevel) %>%
  filter(!is.na(StockOptionLevel))

# Treat stock option level as nominal, with None as the reference level
model_df$StockOptionLevel <- factor(model_df$StockOptionLevel,
                                    levels = c("None", "Low", "Medium", "High"),
                                    ordered = FALSE)

# 70/30 split that keeps the same share of leavers in both sets
set.seed(42)
train_index <- createDataPartition(model_df$Attrition, p = 0.7, list = FALSE)
train_data  <- model_df[train_index, ]
test_data   <- model_df[-train_index, ]
cat(sprintf("Training set: %d rows | Test set: %d rows\n\n", nrow(train_data), nrow(test_data)))

log_model <- glm(Attrition ~ MonthlyIncome + DailyRate + PercentSalaryHike + StockOptionLevel,
                 data = train_data, family = binomial(link = "logit"))
print(summary(log_model))

cat("\nOdds ratios:\n")
print(round(exp(coef(log_model)), 4))

test_data$predicted_prob  <- predict(log_model, newdata = test_data, type = "response")
test_data$predicted_class <- factor(ifelse(test_data$predicted_prob >= 0.5, "Yes", "No"),
                                    levels = c("No", "Yes"))
print(confusionMatrix(test_data$predicted_class, test_data$Attrition, positive = "Yes"))

roc_obj <- roc(response = test_data$Attrition, predictor = test_data$predicted_prob,
               levels = c("No", "Yes"), direction = "<")
cat(sprintf("AUC = %.4f\n", auc(roc_obj)))

roc_df <- data.frame(fpr = 1 - roc_obj$specificities, tpr = roc_obj$sensitivities)
p_roc <- ggplot(roc_df[order(roc_df$fpr, roc_df$tpr), ], aes(x = fpr, y = tpr)) +
  geom_path(colour = "#5C8AE0", linewidth = 1) +
  geom_abline(linetype = "dashed", colour = "#888888") +
  coord_equal() +
  labs(
    title    = "ROC Curve: Compensation Model",
    subtitle = sprintf("AUC = %.3f on the test set", auc(roc_obj)),
    x        = "False Positive Rate",
    y        = "True Positive Rate"
  ) +
  theme_pay

ggsave("outputs/figures/compensation_roc_curve.png", plot = p_roc,
       width = 7, height = 7, dpi = 150, bg = "#0F0F0F")


cat("\n============================================================================\n")
cat("OBJECTIVE 2 COMPLETE\n")
cat("============================================================================\n")
