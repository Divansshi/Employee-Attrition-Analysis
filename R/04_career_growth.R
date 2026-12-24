# =============================================================================
# Author  : Mak Wei Lin
# Section : 3.3: Objective 3: Career Growth & Job Engagement (H3)
# Dataset : data/employee_attrition_cleaned.csv (shared cleaned dataset)
#
# H0: No significant relationship between career growth and job engagement
#     factors and employee attrition.
# H1: Employees who leave have significantly lower job levels, lower job
#     involvement, longer gaps since last promotion, and fewer training
#     opportunities compared to those who remain.
#
# Variables: JobLevel, JobInvolvement, YearsSinceLastPromotion,
#            TrainingTimesLastYear
#
# Structure:
#   PART A: Data Loading & Cleaning
#   PART B: Analysis 3-1: Descriptive
#   PART C: Analysis 3-2: Diagnostic
#   PART D: Analysis 3-3: Predictive (Logistic Regression + Decision Tree)
#   PART E: Analysis 3-4: Prescriptive
# =============================================================================

# =============================================================================
# PACKAGES
# =============================================================================
library(tidyverse)
library(gridExtra)
library(rpart)
library(rpart.plot)

# =============================================================================
# PART A: DATA LOADING
# =============================================================================
cat("=== PART A: Data Loading ===\n")

raw <- read.csv("data/employee_attrition_cleaned.csv",
                stringsAsFactors = FALSE)

# Select H3 variables only
df <- raw[, c("Attrition", "JobLevel", "JobInvolvement",
              "YearsSinceLastPromotion", "TrainingTimesLastYear")]

cat("Loaded:", nrow(df), "rows x", ncol(df), "columns\n")
cat("Source: data/employee_attrition_cleaned.csv\n")

# - Encode Attrition as factor -
df$Attrition <- factor(df$Attrition, levels = c("No", "Yes"))

# - Encode JobLevel as ordered factor -
df$JobLevel    <- as.integer(df$JobLevel)
df$JobLevelFac <- factor(df$JobLevel, levels = 1:5,
                         labels  = c("Junior (1)", "Mid (2)", "Senior (3)",
                                     "Lead (4)", "Executive (5)"),
                         ordered = TRUE)

# - Encode JobInvolvement as ordered factor -
ji_map <- c("Low" = 1L, "Medium" = 2L, "High" = 3L, "Very High" = 4L)
df$JobInvolvement    <- ji_map[df$JobInvolvement]   
df$JobInvolvementFac <- factor(df$JobInvolvement,
                               levels  = 1:4,
                               labels  = c("Low", "Medium", "High", "Very High"),
                               ordered = TRUE)

# - Ensure continuous variables are numeric -
df$YearsSinceLastPromotion <- as.numeric(df$YearsSinceLastPromotion)
df$TrainingTimesLastYear   <- as.integer(df$TrainingTimesLastYear)

# - Validation -
cat("\nMissing values:\n")
print(colSums(is.na(df[, c("Attrition","JobLevel","JobInvolvement",
                           "YearsSinceLastPromotion","TrainingTimesLastYear")])))
cat("\nAttrition: No:", sum(df$Attrition=="No"),
    "| Yes:", sum(df$Attrition=="Yes"),
    sprintf("| Rate: %.1f%%\n", mean(df$Attrition=="Yes")*100))

# - Shared helpers -
clr        <- c("No" = "#2196F3", "Yes" = "#F44336")
fac_to_int <- function(f) as.integer(f)

run_wilcox <- function(var, data, is_ordinal = FALSE) {
  dat      <- data[!is.na(data[[var]]), ]
  vals     <- if (is_ordinal) fac_to_int(dat[[var]]) else dat[[var]]
  yes_vals <- vals[dat$Attrition == "Yes"]
  no_vals  <- vals[dat$Attrition == "No"]
  wt  <- wilcox.test(yes_vals, no_vals, exact = FALSE)
  n   <- nrow(dat); z <- qnorm(wt$p.value / 2); r <- abs(z) / sqrt(n)
  sig <- ifelse(wt$p.value < 0.001, "***",
                ifelse(wt$p.value < 0.01,  "**",
                       ifelse(wt$p.value < 0.05,  "*", "ns")))
  med_yes <- median(yes_vals, na.rm = TRUE)
  med_no  <- median(no_vals,  na.rm = TRUE)
  direction <- ifelse(med_yes < med_no, "Leavers LOWER",
                      ifelse(med_yes > med_no, "Leavers HIGHER", "Same median"))
  effect_label <- ifelse(r >= 0.5, "Large",
                         ifelse(r >= 0.3, "Medium", "Small"))
  cat(sprintf("  %-28s W=%-9.0f p=%-8.4f %-4s | %-16s | r=%.3f (%s)\n",
              var, wt$statistic, wt$p.value, sig, direction, r, effect_label))
  invisible(list(W = wt$statistic, p = wt$p.value, sig = sig,
                 r = r, direction = direction))
}

get_roc <- function(prob, actual) {
  act <- as.integer(actual == "Yes")
  do.call(rbind, lapply(seq(0, 1, 0.01), function(t) {
    pred <- as.integer(prob >= t)
    tp <- sum(pred==1 & act==1); fp <- sum(pred==1 & act==0)
    tn <- sum(pred==0 & act==0); fn <- sum(pred==0 & act==1)
    data.frame(fpr = fp / max(fp+tn, 1), tpr = tp / max(tp+fn, 1))
  }))
}

get_auc <- function(roc_df) {
  s <- roc_df[order(roc_df$fpr), ]
  abs(sum(diff(s$fpr) * (head(s$tpr,-1) + tail(s$tpr,-1)) / 2))
}

calc_kappa <- function(cm) {
  acc <- sum(diag(cm)) / sum(cm)
  p_e <- (sum(cm[1,])*sum(cm[,1]) +
            sum(cm[2,])*sum(cm[,2])) / sum(cm)^2
  (acc - p_e) / (1 - p_e)
}

# =============================================================================
# PART B: ANALYSIS 3-1: DESCRIPTIVE
# =============================================================================
cat("\n=== PART B: Analysis 3-1: Descriptive ===\n")

for (v in c("YearsSinceLastPromotion", "TrainingTimesLastYear")) {
  cat(v, "by Attrition:\n")
  print(aggregate(df[[v]] ~ df$Attrition,
                  FUN = function(x) round(c(Median=median(x), Mean=mean(x),
                                            SD=sd(x), Min=min(x), Max=max(x)), 2)))
  cat("\n")
}

cat("JobLevel x Attrition:\n")
print(table(df$JobLevelFac, df$Attrition))
cat("\nJobInvolvement x Attrition:\n")
print(table(df$JobInvolvementFac, df$Attrition))

jl_pct <- df %>%
  group_by(JobLevelFac, Attrition) %>% summarise(n=n(), .groups="drop") %>%
  group_by(JobLevelFac) %>% mutate(pct = n/sum(n)*100)

figB1 <- ggplot(jl_pct, aes(x=JobLevelFac, y=pct, fill=Attrition)) +
  geom_bar(stat="identity", position="stack") +
  scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.1.1: Attrition Rate by Job Level",
       x="Job Level", y="Percentage (%)") +
  theme_bw() +
  theme(axis.text.x=element_text(angle=25, hjust=1), legend.position="bottom")

ji_pct <- df %>%
  group_by(JobInvolvementFac, Attrition) %>% summarise(n=n(), .groups="drop") %>%
  group_by(JobInvolvementFac) %>% mutate(pct = n/sum(n)*100)

figB2 <- ggplot(ji_pct, aes(x=JobInvolvementFac, y=pct, fill=Attrition)) +
  geom_bar(stat="identity", position="stack") +
  scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.1.2: Attrition Rate by Job Involvement",
       x="Job Involvement", y="Percentage (%)") +
  theme_bw() +
  theme(axis.text.x=element_text(angle=25, hjust=1), legend.position="bottom")

train_pct <- df %>%
  mutate(Training = as.factor(TrainingTimesLastYear)) %>%
  group_by(Training, Attrition) %>% summarise(n=n(), .groups="drop") %>%
  group_by(Training) %>% mutate(pct = n/sum(n)*100)

figB3 <- ggplot(train_pct, aes(x=Training, y=pct, fill=Attrition)) +
  geom_bar(stat="identity", position="dodge") +
  scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.1.3: Training Sessions vs Attrition",
       x="Training Times Last Year", y="Percentage (%)") +
  theme_bw() + theme(legend.position="bottom")

n_stay  <- sum(df$Attrition == "No")
n_leave <- sum(df$Attrition == "Yes")
overall_rate <- n_leave / nrow(df) * 100
pie_df <- data.frame(Group = c(sprintf("Stay (%.1f%%)", 100 - overall_rate),
                               sprintf("Leave (%.1f%%)", overall_rate)),
                     Count = c(n_stay, n_leave))
figB4 <- ggplot(pie_df, aes(x="", y=Count, fill=Group)) +
  geom_bar(stat="identity", width=1) + coord_polar("y") +
  scale_fill_manual(values=setNames(c("#2196F3", "#F44336"), pie_df$Group)) +
  labs(title="Figure 3.3.1.4: Overall Attrition Distribution") +
  theme_void() +
  theme(legend.position="bottom", plot.title=element_text(hjust=0.5))

png("outputs/figures/career_growth_Analysis1_Descriptive.png", width=1800, height=900, res=150)
grid.arrange(figB1, figB2, figB3, figB4, ncol=2,
             top="Analysis 3-1: Descriptive Analysis: H3 Career Growth & Job Engagement")
dev.off()
cat("Saved: career_growth_Analysis1_Descriptive.png\n")

# =============================================================================
# PART C: ANALYSIS 3-2: DIAGNOSTIC
# =============================================================================
cat("\n=== PART C: Analysis 3-2: Diagnostic ===\n")

cat("--- Wilcoxon Rank-Sum Tests ---\n")
cat(sprintf("  %-28s %-11s %-10s %-5s %-18s %s\n",
            "Variable","W","p-value","Sig","Direction","Effect (r)"))
cat(strrep("-", 88), "\n")
run_wilcox("JobLevel",               df, is_ordinal = TRUE)
run_wilcox("JobInvolvement",         df, is_ordinal = TRUE)
run_wilcox("YearsSinceLastPromotion",df, is_ordinal = FALSE)
run_wilcox("TrainingTimesLastYear",  df, is_ordinal = FALSE)

cat("\n--- Chi-Square Tests (ordinal distribution x Attrition) ---\n")
for (v in c("JobLevelFac", "JobInvolvementFac")) {
  ct <- table(df[[v]], df$Attrition)
  cs <- chisq.test(ct)
  cat(sprintf("  %-28s X²(%g)=%.3f  p=%.4f\n",
              gsub("Fac","",v), cs$parameter, cs$statistic, cs$p.value))
}

figC1 <- ggplot(df, aes(x=Attrition, y=fac_to_int(JobLevelFac), fill=Attrition)) +
  geom_boxplot(alpha=0.7) +
  scale_fill_manual(values=clr) +
  scale_y_continuous(breaks=1:5, labels=c("Junior","Mid","Senior","Lead","Executive")) +
  labs(title="Figure 3.3.2.1: Job Level by Attrition", x="Attrition", y="Job Level") +
  theme_bw() + theme(legend.position="none")

figC2 <- ggplot(df, aes(x=Attrition, y=fac_to_int(JobInvolvementFac), fill=Attrition)) +
  geom_violin(alpha=0.6, trim=FALSE) +
  geom_boxplot(width=0.15, fill="white", outlier.size=0.5) +
  scale_fill_manual(values=clr) +
  scale_y_continuous(breaks=1:4, labels=c("Low","Medium","High","Very High")) +
  labs(title="Figure 3.3.2.2: Job Involvement by Attrition\n(Violin + Boxplot)", x="Attrition", y="Job Involvement") +
  theme_bw() + theme(legend.position="none")

figC3 <- ggplot(df, aes(x=Attrition, y=YearsSinceLastPromotion, fill=Attrition)) +
  geom_boxplot(alpha=0.7) +
  scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.2.3: Years Since Last Promotion by Attrition", x="Attrition", y="Years Since Last Promotion") +
  theme_bw() + theme(legend.position="none")

figC4 <- ggplot(df, aes(x=Attrition, y=TrainingTimesLastYear, fill=Attrition)) +
  geom_boxplot(alpha=0.7) +
  scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.2.4: Training Times Last Year by Attrition", x="Attrition", y="Training Sessions") +
  theme_bw() + theme(legend.position="none")

png("outputs/figures/career_growth_Analysis2_Diagnostic.png", width=1800, height=900, res=150)
grid.arrange(figC1, figC2, figC3, figC4, ncol=2,
             top="Analysis 3-2: Diagnostic Analysis: H3 Variables vs Attrition")
dev.off()
cat("Saved: career_growth_Analysis2_Diagnostic.png\n")

# =============================================================================
# PART D: ANALYSIS 3-3: PREDICTIVE
# =============================================================================
cat("\n=== PART D: Analysis 3-3: Predictive ===\n")

df_ml <- data.frame(
  Attrition               = df$Attrition,
  JobLevel                = df$JobLevel,
  JobInvolvement          = df$JobInvolvement,
  YearsSinceLastPromotion = df$YearsSinceLastPromotion,
  TrainingTimesLastYear   = df$TrainingTimesLastYear
)

set.seed(42)
train_idx  <- sample(1:nrow(df_ml), size = 0.8 * nrow(df_ml))
train_data <- df_ml[train_idx, ]
test_data  <- df_ml[-train_idx, ]
cat("Train:", nrow(train_data), "| Test:", nrow(test_data), "\n\n")

n_no  <- sum(train_data$Attrition == "No")
n_yes <- sum(train_data$Attrition == "Yes")
lr_threshold <- n_yes / (n_no + n_yes)   
cat(sprintf("LR classification threshold set to: %.3f\n\n", lr_threshold))

# - Logistic Regression -
cat("--- Logistic Regression ---\n")
log_model <- glm(Attrition ~ ., data = train_data, family = binomial)
print(summary(log_model))

lr_prob  <- predict(log_model, newdata=test_data, type="response")
lr_class <- factor(ifelse(lr_prob >= lr_threshold,"Yes","No"), levels=c("No","Yes"))
lr_cm    <- table(Predicted=lr_class, Actual=test_data$Attrition)
lr_acc   <- sum(diag(lr_cm)) / sum(lr_cm)
lr_kappa <- calc_kappa(lr_cm)
lr_roc   <- get_roc(lr_prob, test_data$Attrition)
lr_auc   <- get_auc(lr_roc)

cat(sprintf("\nLogistic Regression: Accuracy: %.1f%%  Kappa: %.3f  AUC: %.4f\n",
            lr_acc*100, lr_kappa, lr_auc))

# - Decision Tree -
cat("\n--- Decision Tree (rpart) ---\n")
dt_model <- rpart(Attrition ~ ., data = train_data, method = "class",
                  parms  = list(prior = c(No=0.5, Yes=0.5)),
                  control = rpart.control(minsplit=10, cp=0.001))
printcp(dt_model)

dt_class <- predict(dt_model, newdata=test_data, type="class")
dt_prob  <- predict(dt_model, newdata=test_data, type="prob")[,"Yes"]
dt_cm    <- table(Predicted=dt_class, Actual=test_data$Attrition)
dt_acc   <- sum(diag(dt_cm)) / sum(dt_cm)
dt_kappa <- calc_kappa(dt_cm)
dt_roc   <- get_roc(dt_prob, test_data$Attrition)
dt_auc   <- get_auc(dt_roc)

cat(sprintf("\nDecision Tree: Accuracy: %.1f%%  Kappa: %.3f  AUC: %.4f\n",
            dt_acc*100, dt_kappa, dt_auc))

# - Comparison Summary -
cat("\n--- Model Comparison Summary ---\n")
cat(sprintf("  %-25s %-12s %-12s %s\n","Model","Accuracy","Kappa","AUC"))
cat(strrep("-", 60), "\n")
cat(sprintf("  %-25s %-12s %-12s %s\n","Logistic Regression", sprintf("%.1f%%",lr_acc*100), sprintf("%.3f",lr_kappa), sprintf("%.4f",lr_auc)))
cat(sprintf("  %-25s %-12s %-12s %s\n","Decision Tree", sprintf("%.1f%%",dt_acc*100), sprintf("%.3f",dt_kappa), sprintf("%.4f",dt_auc)))

# Plotting
best_cp   <- dt_model$cptable[which.min(dt_model$cptable[, "xerror"]), "CP"]
dt_pruned <- prune(dt_model, cp = best_cp)

png("outputs/figures/career_growth_DecisionTree_Plot.png", width=1800, height=1000, res=150)
rpart.plot(dt_pruned, type=4, extra=104, box.palette = list("Blues", "Reds"),
           main = "Figure 3.3.3.1: Decision Tree (Pruned): H3 Career Growth Variables", cex  = 0.75, tweak = 1.1)
dev.off()

coef_df <- data.frame(Variable = names(coef(log_model))[-1], Estimate = coef(log_model)[-1])
coef_df$Direction <- ifelse(coef_df$Estimate > 0, "Increases Risk", "Decreases Risk")

figD2 <- ggplot(coef_df, aes(x=reorder(Variable, Estimate), y=Estimate, fill=Direction)) +
  geom_bar(stat="identity") + geom_hline(yintercept=0, linetype="dashed") +
  scale_fill_manual(values=c("Increases Risk"="#F44336", "Decreases Risk"="#2196F3")) +
  coord_flip() + labs(title="Figure 3.3.3.2: Logistic Regression Coefficients", x="Variable", y="Coefficient") +
  theme_bw() + theme(legend.position="bottom")

lr_cm_df <- as.data.frame(lr_cm); names(lr_cm_df) <- c("Predicted","Actual","Count")
figD3 <- ggplot(lr_cm_df, aes(x=Actual, y=Predicted, fill=Count)) +
  geom_tile(color="white") + geom_text(aes(label=Count), size=6, fontface="bold") +
  scale_fill_gradient(low="white", high="#2196F3") + labs(title="Figure 3.3.3.3: Confusion Matrix: LR") +
  theme_bw() + theme(legend.position="none")

dt_cm_df <- as.data.frame(dt_cm); names(dt_cm_df) <- c("Predicted","Actual","Count")
figD4 <- ggplot(dt_cm_df, aes(x=Actual, y=Predicted, fill=Count)) +
  geom_tile(color="white") + geom_text(aes(label=Count), size=6, fontface="bold") +
  scale_fill_gradient(low="white", high="#9C27B0") + labs(title="Figure 3.3.3.4: Confusion Matrix: DT") +
  theme_bw() + theme(legend.position="none")

lr_roc$Model <- sprintf("Logistic Regression (AUC=%.3f)", lr_auc)
dt_roc$Model <- sprintf("Decision Tree (AUC=%.3f)",       dt_auc)
roc_all <- rbind(lr_roc, dt_roc)

figD5 <- ggplot(roc_all, aes(x=fpr, y=tpr, color=Model)) +
  geom_line(linewidth=1.2) + geom_abline(linetype="dashed", color="grey50") +
  scale_color_manual(values=c("#2196F3","#9C27B0")) +
  labs(title="Figure 3.3.3.5: ROC Curve Comparison", x="False Positive Rate", y="True Positive Rate") +
  theme_bw() + theme(legend.position="bottom")

compare_df <- tidyr::pivot_longer(
  data.frame(Model = c("Logistic Regression", "Decision Tree"), Accuracy = c(lr_acc, dt_acc), Kappa = c(lr_kappa, dt_kappa), AUC = c(lr_auc, dt_auc)),
  -Model, names_to="Metric", values_to="Value")
compare_df$Metric <- factor(compare_df$Metric, levels=c("Accuracy","AUC","Kappa"))

figD6 <- ggplot(compare_df, aes(x=Metric, y=Value, fill=Model)) +
  geom_bar(stat="identity", position="dodge") +
  geom_text(aes(label=round(Value,3)), position=position_dodge(0.9), vjust=-0.4, size=3.2) +
  scale_fill_manual(values=c("Logistic Regression"="#2196F3", "Decision Tree"="#9C27B0")) +
  scale_y_continuous(limits=c(0,1), labels=scales::percent_format(accuracy=1)) +
  labs(title="Figure 3.3.3.6: Model Comparison", x="Metric", y="Value") +
  theme_bw() + theme(legend.position="bottom")

png("outputs/figures/career_growth_Analysis3_Predictive.png", width=1800, height=1200, res=150)
grid.arrange(figD2, figD3, figD4, figD5, figD6,
             layout_matrix=rbind(c(1,2,3), c(4,4,5)),
             top="Analysis 3-3: Predictive Analysis: Logistic Regression vs Decision Tree")
dev.off()
cat("Saved: career_growth_Analysis3_Predictive.png\n")

# =============================================================================
# PART E: ANALYSIS 3-4: PRESCRIPTIVE
# =============================================================================
cat("\n=== PART E: Analysis 3-4: Prescriptive ===\n")

h3_num <- data.frame(
  JobLevel                = df$JobLevel,
  JobInvolvement          = df$JobInvolvement,
  YearsSinceLastPromotion = df$YearsSinceLastPromotion,
  TrainingTimesLastYear   = df$TrainingTimesLastYear,
  Attrition               = as.integer(df$Attrition) - 1
)
corr_mat <- round(cor(h3_num, use="complete.obs"), 2)
corr_df  <- as.data.frame(as.table(corr_mat))
names(corr_df) <- c("Var1","Var2","Correlation")

figE1 <- ggplot(corr_df, aes(x=Var1, y=Var2, fill=Correlation)) +
  geom_tile(color="white") + geom_text(aes(label=Correlation), size=3.5) +
  scale_fill_gradient2(low="#F44336", mid="white", high="#2196F3", midpoint=0, limits=c(-1,1)) +
  labs(title="Figure 3.3.4.1: Correlation Heatmap", x="", y="") +
  theme_bw() + theme(axis.text.x=element_text(angle=30, hjust=1))

figE2 <- ggplot(df, aes(x=YearsSinceLastPromotion, fill=Attrition)) +
  geom_density(alpha=0.5) + scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.4.2: Density: Years Since Last Promotion", x="Years Since Last Promotion", y="Density") +
  theme_bw() + theme(legend.position="bottom")

figE3 <- ggplot(df, aes(x=TrainingTimesLastYear, fill=Attrition)) +
  geom_density(alpha=0.5) + scale_fill_manual(values=clr) +
  labs(title="Figure 3.3.4.3: Density: Training Times Last Year", x="Training Times Last Year", y="Density") +
  theme_bw() + theme(legend.position="bottom")

jl_rate <- df %>%
  group_by(JobLevelFac) %>%
  summarise(total=n(), attrited=sum(Attrition=="Yes"), rate=attrited/total*100, .groups="drop")

figE4 <- ggplot(jl_rate, aes(x=JobLevelFac, y=rate)) +
  geom_col(fill="#2196F3", alpha=0.6) + geom_point(size=4, color="#F44336") +
  geom_hline(yintercept=overall_rate, linetype="dashed", color="darkred", linewidth=0.8) +
  annotate("text", x=1.5, y=overall_rate + 2, label=sprintf("Overall: %.1f%%", overall_rate), color="darkred", size=3.5) +
  labs(title="Figure 3.3.4.4: Attrition Rate by Job Level vs Benchmark", x="Job Level", y="Attrition Rate (%)") +
  theme_bw() + theme(axis.text.x=element_text(angle=25, hjust=1))

png("outputs/figures/career_growth_Analysis4_Prescriptive.png", width=1800, height=900, res=150)
grid.arrange(figE1, figE2, figE3, figE4, ncol=2,
             top="Analysis 3-4: Prescriptive Analysis: H3 Career Growth Variables")
dev.off()
cat("Saved: career_growth_Analysis4_Prescriptive.png\n")

cat("\n=== All analysis outputs saved ===\n")
cat("  career_growth_Analysis1_Descriptive.png\n")
cat("  career_growth_Analysis2_Diagnostic.png\n")
cat("  career_growth_DecisionTree_Plot.png\n")
cat("  career_growth_Analysis3_Predictive.png\n")
cat("  career_growth_Analysis4_Prescriptive.png\n")
