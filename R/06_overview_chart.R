# One chart that compares attrition rates across the four objectives

library(tidyverse)

df <- read.csv("data/employee_attrition_cleaned.csv", stringsAsFactors = FALSE)
overall <- mean(df$Attrition == "Yes") * 100

rate_by <- function(group, title) {
  data.frame(group = group, left = df$Attrition == "Yes") %>%
    group_by(group) %>%
    summarise(rate = mean(left) * 100, n = n(), .groups = "drop") %>%
    mutate(title = title, group = as.character(group))
}

income_quarter <- cut(df$MonthlyIncome, quantile(df$MonthlyIncome, 0:4 / 4),
                      labels = c("Lowest", "2nd", "3rd", "Highest"), include.lowest = TRUE)
low_count <- rowSums(df[, c("JobSatisfaction", "EnvironmentSatisfaction",
                            "RelationshipSatisfaction", "WorkLifeBalance")] == "Low")

rates <- bind_rows(
  rate_by(pmin(low_count, 3) %>% recode(`3` = "3+", .default = as.character(pmin(low_count, 3))),
          "Satisfaction areas rated low"),
  rate_by(income_quarter, "Monthly income (quarters)"),
  rate_by(df$JobLevel, "Job level"),
  rate_by(df$OverTime, "Works overtime")
) %>%
  mutate(title = factor(title, levels = unique(title)),
         group = factor(group, levels = c("0", "1", "2", "3+", "3", "4", "5",
                                          "Lowest", "2nd", "3rd", "Highest", "No", "Yes")))

chart <- ggplot(rates, aes(group, rate)) +
  geom_col(fill = "#E0729A", width = 0.7) +
  geom_hline(yintercept = overall, linetype = "dashed", colour = "grey40") +
  geom_label(aes(label = sprintf("%.0f%%", rate)), vjust = -0.1, size = 3.6,
             label.size = 0, label.padding = unit(0.12, "lines")) +
  geom_text(aes(y = 0, label = paste0("n=", n)), vjust = -0.6, size = 2.8, colour = "white") +
  facet_wrap(~title, scales = "free_x") +
  scale_y_continuous(limits = c(0, 45), expand = c(0, 0)) +
  labs(title = "Share of employees who left, by group",
       subtitle = sprintf("Dashed line: overall rate of %.1f%%", overall),
       x = NULL, y = "Left (%)") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))

ggsave("outputs/figures/overview.png", chart, width = 10, height = 7, dpi = 150, bg = "white")
